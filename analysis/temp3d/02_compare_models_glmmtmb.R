library(glmmTMB)
library(dplyr)
library(sf)
library(here)
library(MuMIn)
library(future)
library(future.apply)

source(here::here("R", "00_functions.R"))

# Filter out erroneous temperatures; all of these should now be corrected, but retaining anyway
min_temp <- -1.8

# Setup
if (all(survey_definition_id == 47)) {
  utmcrs <- "EPSG:32605"
  region <- "GOA"
  min_year <- 1996
  subarea_levels <- c("Western Gulf of Alaska", "Eastern Gulf of Alaska")
}

if (all(survey_definition_id == 52)) {
  utmcrs <- "EPSG:32660"
  region <- "AI"
  min_year <- 1994
  subarea_levels <- c("Western Aleutians", "Central Aleutians", "Eastern Aleutians")
  min_temp <- 0 # Work around erroneous AI data
}

haul_data <- readRDS(here::here("data", region, paste0(region, "_akfin_haul.rds"))) |>
  dplyr::filter(GEAR_TEMPERATURE_C > min_temp)

# LOOCV function
fast_loocv_glmmTMB <- 
  function(mod_fit, dat, response_var) {
    n <- nrow(dat)
    preds <- rep(NA_real_, n)
    
    env <- mod_fit$obj$env
    par_list <- env$parList(par = mod_fit$fit$parfull)
    
    map_list <- list(
      theta = factor(rep(NA, length(par_list$theta))),
      betadisp = factor(rep(NA, length(par_list$betadisp)))
    )
    
    start_list <- list(
      beta = par_list$beta,
      betadisp = par_list$betadisp,
      theta = par_list$theta
    )
    
    for(i in seq_len(n)) {
      fit_i <- tryCatch(
        glmmTMB::glmmTMB(
          formula = formula(mod_fit),
          dispformula = mod_fit$modelInfo$allForm$dispformula,
          data = dat[-i, ],
          start = start_list,
          map = map_list,
          REML = mod_fit$modelInfo$REML,
          control = glmmTMB::glmmTMBControl(parallel = 1)
        ),
        error = function(e) {
          if(i == 1) message("LOOCV fold 1 error: ", e$message)
          NULL
        }
      )
      
      if(!is.null(fit_i)) {
        preds[i] <- predict(fit_i, newdata = dat[i, ], type = "response", allow.new.levels = TRUE)
      }
    }
    
    obs <- dat[[response_var]]
    valid <- complete.cases(obs, preds)
    
    if(sum(valid) < 2) {
      return(list(
        cv_predict = preds,
        stats = c(bias = NA_real_, mspe = NA_real_, rmspe = NA_real_, cor2 = NA_real_)
      ))
    }
    
    err <- preds[valid] - obs[valid]
    
    stats <- c(
      bias = mean(err),
      mspe = mean(err^2),
      rmspe = sqrt(mean(err^2)),
      cor2 = cor(obs[valid], preds[valid])^2
    )
    
    list(cv_predict = preds, stats = stats)
  }

# Fit models
fit_glmmtmb_sp <- function(
    data,
    spcov_type,
    model_formula,
    disp_formula = list(~1),
    REML = FALSE
) {
  
  coords <- sf::st_coordinates(data) / 1000
  base_df <- sf::st_drop_geometry(data)
  base_df$pos <- glmmTMB::numFactor(coords[, 1], coords[, 2])
  base_df$group <- factor(1)
  
  model_structure <- expand.grid(
    spcov_type = spcov_type,
    formula = model_formula,
    disp_formula = disp_formula,
    stringsAsFactors = FALSE
  )
  
  model_structure$convergence <- as.numeric(NA)
  model_structure$AICc <- as.numeric(NA)
  model_structure$bias <- as.numeric(NA)
  model_structure$mspe <- as.numeric(NA)
  model_structure$rmspe <- as.numeric(NA)
  model_structure$cor2 <- as.numeric(NA)
  model_structure$npar <- as.numeric(NA)
  
  loocv_fits <- vector(mode = "list", length = nrow(model_structure))
  
  for(kk in seq_len(nrow(model_structure))) {
    
    resp_var <- all.vars(model_structure$formula[[kk]])[1]
    
    needed_vars <- unique(c(
      all.vars(model_structure$formula[[kk]]),
      all.vars(model_structure$disp_formula[[kk]]),
      "pos", "group"
    ))
    sub_df <- base_df[complete.cases(base_df[, needed_vars, drop = FALSE]), ]
    
    sp_term <- paste0(model_structure$spcov_type[kk], "(pos + 0 | group)")
    full_formula <- update(model_structure$formula[[kk]], paste(". ~ . +", sp_term))
    
    mod_fit <- tryCatch(
      glmmTMB::glmmTMB(
        formula = full_formula,
        dispformula = model_structure$disp_formula[[kk]],
        data = sub_df,
        REML = REML,
        control = glmmTMB::glmmTMBControl(parallel = 1)
      ),
      error = function(e) NULL
    )
    
    if(is.null(mod_fit)) next
    
    model_structure$AICc[kk] <- MuMIn::AICc(mod_fit)
    model_structure$convergence[kk] <- mod_fit$fit$convergence
    model_structure$npar[kk] <- length(mod_fit$fit$par)
    
    loocv_results <- fast_loocv_glmmTMB(mod_fit, dat = sub_df, response_var = resp_var)
    model_structure[kk, c("bias", "mspe", "rmspe", "cor2")] <- loocv_results$stats
    
    loocv_predict <- sub_df |>
      dplyr::select(-dplyr::any_of(c("LONGITUDE_DD_END", "LATITUDE_DD_END", "pos", "group")))
    
    loocv_predict[[paste0("fit_", resp_var)]] <- loocv_results$cv_predict
    loocv_predict$spcov_type <- model_structure$spcov_type[kk]
    loocv_predict$formula <- model_structure$formula[kk]
    loocv_predict$disp_formula <- model_structure$disp_formula[kk]
    loocv_fits[[kk]] <- loocv_predict
  }
  
  model_structure$id <- seq_len(nrow(model_structure))
  min_aicc <- min(model_structure$AICc, na.rm = TRUE)
  model_structure$delta_aicc <- model_structure$AICc - min_aicc
  candidate_models <- model_structure[!is.na(model_structure$delta_aicc) & model_structure$delta_aicc <= 2, ]
  parsimonious_model <- candidate_models[which.min(candidate_models$npar), ]
  model_structure$best <- model_structure$id %in% parsimonious_model$id
  model_structure$id <- NULL
  
  return(list(model_structure = model_structure, loocv_fits = loocv_fits))
}

# Set latitude and longitude as the midpoint for each haul
haul_data$LATITUDE_DD_END[is.na(haul_data$LATITUDE_DD_END)] <- haul_data$LATITUDE_DD_START[is.na(haul_data$LATITUDE_DD_END)]
haul_data$LONGITUDE_DD_END[is.na(haul_data$LONGITUDE_DD_END)] <- haul_data$LONGITUDE_DD_START[is.na(haul_data$LONGITUDE_DD_END)]

towpath <- vector(mode = "list", length = nrow(haul_data))

for(ii in seq_len(nrow(haul_data))) {
  towpath[[ii]] <- c(
    sf::st_point(c(
      haul_data$LONGITUDE_DD_START[ii],
      haul_data$LATITUDE_DD_START[ii]
    )),
    sf::st_point(c(
      haul_data$LONGITUDE_DD_END[ii],
      haul_data$LATITUDE_DD_END[ii]
    ))
  ) |>
    sf::st_linestring()
}

towpath <- towpath |>
  sf::st_as_sfc(crs = "WGS84")

haul_data <- sf::st_sf(haul_data, geometry = towpath) |>
  st_line_midpoints() |>
  sf::st_transform(crs = utmcrs)

# Pre-split data by year so each worker only receives its own year's subset
unique_years <- sort(unique(haul_data$YEAR))
year_data_list <- lapply(unique_years, function(yr) dplyr::filter(haul_data, YEAR == yr))

# Configure 4-core parallel backend
future::plan(future::multisession, workers = 4)

year_results <- future.apply::future_lapply(
  X = seq_along(unique_years),
  future.seed = TRUE,
  FUN = function(jj) {
    yr <- unique_years[jj]
    year_dat <- year_data_list[[jj]]
    
    message(Sys.time(), " - Region: ", region, ", Year: ", yr)
    
    gt_fits <- fit_glmmtmb_sp(
      data = year_dat,
      spcov_type = c("exp", "mat", "gau"),
      model_formula = list(
        GEAR_TEMPERATURE_C ~ 1,
        GEAR_TEMPERATURE_C ~ poly(DEPTH_M, 1),
        GEAR_TEMPERATURE_C ~ poly(DEPTH_M, 2),
        GEAR_TEMPERATURE_C ~ poly(I(log(DEPTH_M)), 1),
        GEAR_TEMPERATURE_C ~ poly(I(log(DEPTH_M)), 2)
      ),
      disp_formula = list(
        ~ 1,
        ~ I(poly(log(DEPTH_M)))
      ),
      REML = FALSE
    )
    
    sst_fits <- fit_glmmtmb_sp(
      data = year_dat,
      spcov_type = c("exp", "mat", "gau"),
      model_formula = list(
        SURFACE_TEMPERATURE_C ~ 1,
        SURFACE_TEMPERATURE_C ~ poly(DEPTH_M, 1),
        SURFACE_TEMPERATURE_C ~ poly(DEPTH_M, 2),
        SURFACE_TEMPERATURE_C ~ poly(I(log(DEPTH_M)), 1),
        SURFACE_TEMPERATURE_C ~ poly(I(log(DEPTH_M)), 2)
      ),
      disp_formula = list(
        ~ 1,
        ~ I(poly(log(DEPTH_M)))
      ),
      REML = FALSE
    )
    
    perf_yr <- dplyr::bind_rows(
      dplyr::mutate(gt_fits$model_structure, YEAR = yr, layer = "bottom"),
      dplyr::mutate(sst_fits$model_structure, YEAR = yr, layer = "surface")
    )
    
    list(
      performance = perf_yr,
      loocv_bt = dplyr::bind_rows(gt_fits$loocv_fits),
      loocv_sst = dplyr::bind_rows(sst_fits$loocv_fits)
    )
  }
)

# Shut down background workers
future::plan(future::sequential)

# Reassemble outputs to match your exact original structure
model_performance_table <- dplyr::bind_rows(lapply(year_results, `[[`, "performance"))
model_performance_table$region <- region

loocv_bt  <- lapply(year_results, `[[`, "loocv_bt")
loocv_sst <- lapply(year_results, `[[`, "loocv_sst")

saveRDS(
  object = model_performance_table,
  file = here::here("output", region, paste0(region, "_glmmtmb_interp_performance.rds"))
)

saveRDS(
  object = loocv_sst,
  file = here::here("output", region, paste0(region, "_glmmtmb_sst_loocv.rds"))
)

saveRDS(
  object = loocv_bt,
  file = here::here("output", region, paste0(region, "_glmmtmb_bt_loocv.rds"))
)