# Setup

source(here::here("R", "00_functions.R"))

if(all(survey_definition_id == 47)) {
  utmcrs <- "EPSG:32605"
  region <- "GOA"
  min_year <- 1996
  subarea_levels <- c("Western Gulf of Alaska", "Eastern Gulf of Alaska") # Panel/timeseries order
}

if(all(survey_definition_id == 52)) {
  utmcrs <- "EPSG:32660"
  region <- "AI"
  min_year <- 1994
  subarea_levels <- c("Western Aleutians", "Central Aleutians", "Eastern Aleutians") # Panel/timeseries order
  min_temp <- 0 # Work around erroneous AI data
}

# Filter out erroneous temperatures; all of these should now be corrected, but retaining anyway
min_temp <- -1.8

haul_data <- readRDS(here::here("data", region, paste0(region, "_akfin_haul.rds"))) |>
  dplyr::filter(GEAR_TEMPERATURE_C > min_temp)

# Fit models
fit_spmod <- function(data,
                      spcov_type,
                      model_formula,
                      anisotropy,
                      ...) {
  
  model_structure <- 
    expand.grid(
      spcov_type = spcov_type,
      formula = model_formula,
      anisotropy = anisotropy
    )
  
  model_structure$spcov_type <- as.character(model_structure$spcov_type)
  model_structure$convergence <- as.numeric(NA)
  model_structure$AICc <- as.numeric(NA)
  model_structure$bias <- as.numeric(NA)
  model_structure$mspe <- as.numeric(NA)
  model_structure$rmspe <- as.numeric(NA)
  model_structure$cor2 <- as.numeric(NA)
  model_structure$anis_rotate <- 0
  model_structure$anis_scale <- 1
  model_structure$npar <- as.numeric(NA)
  
  loocv_fits <- vector(mode = "list", length = nrow(model_structure))
  
  for(kk in 1:nrow(model_structure)) {
    
    mod_fit <- spmodel::splm(
      formula = model_structure$formula[[kk]],
      data = data,
      spcov_type = model_structure$spcov_type[kk],
      anisotropy = model_structure$anisotropy[kk],
      ...
    )
    
    model_structure$anis_rotate[kk] <- mod_fit$coefficients$spcov[['rotate']]
    model_structure$anis_scale[kk] <- mod_fit$coefficients$spcov[['scale']]
    
    # Make model performance table
    model_structure$AICc[kk] <- spmodel::AICc(mod_fit)
    model_structure$convergence[kk] <- mod_fit$optim$convergence
    model_structure$npar[kk] <- mod_fit$npar
    
    # Leave-one-out cross validation
    loocv_results <- spmodel::loocv(mod_fit, type = "response", cv_predict = TRUE)
    model_structure[kk, c("bias", "mspe", "rmspe", "cor2")] <- loocv_results$stats
    
    # Save leave-one-out cross validation fits
    loocv_predict <- sf::st_drop_geometry(data) |>
      dplyr::select(-LONGITUDE_DD_END, -LATITUDE_DD_END)
    
    loocv_predict <- loocv_predict[!is.na(loocv_predict[[all.vars(model_structure$formula[[kk]])[1]]]), ]
    
    loocv_predict[paste0("fit_", all.vars(model_structure$formula[[kk]][1]))] <- loocv_results$cv_predict
    loocv_predict$spcov_type <- model_structure$spcov_type[kk]
    loocv_predict$formula <- model_structure$formula[kk]
    loocv_predict$anisotropy <- model_structure$anisotropy[kk]
    loocv_fits[[kk]] <- loocv_predict
      
  }
  
  # Identify the most parsimonious model
  model_structure$id <- 1:nrow(model_structure)
  
  min_aicc <- min(model_structure$AICc, na.rm = TRUE)
  
  model_structure$delta_aicc <- model_structure$AICc - min_aicc
  
  candidate_models <- model_structure[model_structure$delta_aicc <= 2, ]
  
  parsimonious_model <- candidate_models[which.min(candidate_models$npar), ]
  
  model_structure$best <- model_structure$id %in% parsimonious_model$id
  
  model_structure$id <- NULL
  
  return(list(model_structure = model_structure, loocv_fits = loocv_fits))
  
}

# Set latitude and longitude as the midpoint for each haul

haul_data$LATITUDE_DD_END[is.na(haul_data$LATITUDE_DD_END)] <- haul_data$LATITUDE_DD_START[is.na(haul_data$LATITUDE_DD_END)]
haul_data$LONGITUDE_DD_END[is.na(haul_data$LONGITUDE_DD_END)] <- haul_data$LONGITUDE_DD_START[is.na(haul_data$LONGITUDE_DD_END)]

towpath <- vector(mode = "list", length = length(haul_data))

for(ii in 1:nrow(haul_data)) {
  
  towpath[[ii]] <- c(
    sf::st_point(c(
      haul_data$LONGITUDE_DD_START[ii], 
      haul_data$LATITUDE_DD_START[ii])),
    sf::st_point(c(
      haul_data$LONGITUDE_DD_END[ii], 
      haul_data$LATITUDE_DD_END[ii]))
  ) |>
    sf::st_linestring()
  
}

towpath <- towpath |>
  sf::st_as_sfc(crs = "WGS84")

haul_data <- sf::st_sf(haul_data, geometry = towpath) |>
  navmaps::st_line_midpoints() |>
  sf::st_transform(crs = utmcrs)

# Fit candidate models

unique_years <- sort(unique(haul_data$YEAR))

model_performance_table <- data.frame()

loocv_bt <- vector(mode = "list", length = length(unique_years))
loocv_sst <- vector(mode = "list", length = length(unique_years))

for(jj in 1:length(unique_years)) {
  
  message(Sys.time(), " - Region: ", region, ", Year: ", unique_years[jj])
  
  gt_fits <-
    fit_spmod(
      data = dplyr::filter(haul_data, YEAR == unique_years[jj]),
      spcov_type = c("exponential", "circular", "spherical", "matern"),
      model_formula = c(
        GEAR_TEMPERATURE_C ~ 1,
        GEAR_TEMPERATURE_C ~ DEPTH_M,
        GEAR_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2),
        GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)),
        GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)
      ),
      anisotropy = c(TRUE, FALSE),
      estmethod = "ml"
    )
  
  loocv_bt[[jj]] <- do.call(what = dplyr::bind_rows, args = gt_fits$loocv_fits)
  
  # Fit gear temperature models in UTM
  model_performance_table <- 
    gt_fits$model_structure |>
    dplyr::mutate(YEAR = unique_years[jj], layer = "bottom") |>
    dplyr::bind_rows(model_performance_table)
  
  sst_fits <- 
    fit_spmod(
      data = dplyr::filter(haul_data, YEAR == unique_years[jj]),
      spcov_type = c("exponential", "circular", "spherical", "matern"),
      model_formula = c(
        SURFACE_TEMPERATURE_C ~ 1, 
        SURFACE_TEMPERATURE_C ~ DEPTH_M, 
        SURFACE_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2), 
        SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M)),
        SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)
      ),
      anisotropy = c(TRUE, FALSE), 
      estmethod = "ml"
    )
  
  loocv_sst[[jj]] <- do.call(what = dplyr::bind_rows, args = sst_fits$loocv_fits)
  
  # Fit surface temperature models in UTM
  model_performance_table <- 
    sst_fits$model_structure |>
    dplyr::mutate(YEAR = unique_years[jj], layer = "surface") |>
    dplyr::bind_rows(model_performance_table)
  
}

model_performance_table$region <- region

saveRDS(object = model_performance_table,  
        file = here::here("output", region, paste0(region, "_splm_interp_performance.rds")))

saveRDS(object = loocv_sst,  
        file = here::here("output", region, paste0(region, "_splm_sst_loocv.rds")))

saveRDS(object = loocv_bt,  
        file = here::here("output", region, paste0(region, "_splm_bt_loocv.rds")))
