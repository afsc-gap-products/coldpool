library(coldpool)
library(patchwork)

# Best models based on RMSPE
# GOA bottom: Circular bottom depth model with anisotropy and log(DEPTH_M)
# GOA surface: Circular model with anisotropy and quadratic effect of depth
# AI bottom: Matern model with anisotropy and log(DEPTH_M)
# AI surface: Several models are more or less tied based on RMSPE; circular model with anisotropy and quadratic effect of depth

# Set best model
if(all(survey_definition_id == 47)) {
  bt_formula <- formula("GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)")
  bt_spcov_type <- "circular"
  bt_anisotropy <- TRUE
  
  sst_formula <- formula("SURFACE_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2)")
  sst_spcov_type <- "matern"
  sst_anisotropy <- TRUE
}

if(all(survey_definition_id == 52)) {
  bt_formula <- formula("GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))")
  bt_spcov_type <- "circular"
  bt_anisotropy <- FALSE
  
  sst_formula <- formula("SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))")
  sst_spcov_type <- "matern"
  sst_anisotropy <- TRUE
}

# Load spatial data that are needed to format and predict temperature within BTS areas

map_layers <- 
  akgfmaps::get_base_layers(
    select.region = region, 
    set.crs = coldpool::ebs_proj_crs
  )

esr_subareas <-
  akgfmaps::get_esr_regions(select.region = "esr_subarea", set.crs = "EPSG:3338") |>
  dplyr::filter(AREA_NAME %in% subarea_levels)

bathy <- 
  system.file("extdata", "bathymetry.gpkg", package = "akgfmaps") |>
  terra::rast() |>
  terra::mask(map_layers$survey.area) |>
  terra::trim() 

# Create a UTM prediction grid
bathy_utm <- bathy |>
  terra::as.points(na.rm = TRUE) |>
  sf::st_as_sf() |>
  dplyr::rename(DEPTH_M = Height) |>
  sf::st_transform(crs = utmcrs)

# Load performance table (only relevant if different models are used for each year)
model_performance_table <- 
  readRDS(
    here::here("output", region, paste0(region, "_splm_interp_performance.rds"))
  )

# Predict temperatures in UTM CRS, convert back to AEA CRS -----------------------------------------
haul_data <- readRDS(here::here("data", region, paste0(region, "_akfin_haul.rds"))) |>
  dplyr::filter(GEAR_TEMPERATURE_C > min_temp)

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

start_time <- Sys.time()

unique_years <- sort(unique(haul_data$YEAR))

for(jj in 1:length(unique_years)) {
  
  message(Sys.time(), " Starting ", unique_years[jj])
  
  sel_dat <- dplyr::filter(haul_data, YEAR == unique_years[jj])
  
  # best_bt_model <-
  #   dplyr::filter(
  #     model_performance_table,
  #     YEAR == unique_years[jj],
  #     layer == "bottom",
  #     best == TRUE
  #   )
  # 
  # best_sst_model <-
  #   dplyr::filter(
  #     model_performance_table,
  #     YEAR == unique_years[jj],
  #     layer == "surface",
  #     best == TRUE
  #   )
  # 
  # bt_mod <- 
  #   spmodel::splm(
  #     formula = best_bt_model$formula, 
  #     data = sel_dat, 
  #     spcov_type = best_bt_model$spcov_type,
  #     anisotropy = best_bt_model$anisotropy,
  #     estmethod = "reml"
  #   )
  # 
  # sst_mod <- 
  #   spmodel::splm(
  #     formula = best_sst_model$formula, 
  #     data = sel_dat, 
  #     spcov_type = best_sst_model$spcov_type,
  #     anisotropy = best_sst_model$anisotropy,
  #     estmethod = "reml"
  #   )
  
  
  bt_mod <- 
    spmodel::splm(
      formula = bt_formula, 
      data = sel_dat, 
      spcov_type = bt_spcov_type,
      anisotropy = bt_anisotropy,
      estmethod = "reml"
    )
  
  sst_mod <- 
    spmodel::splm(
      formula = sst_formula, 
      data = sel_dat, 
      spcov_type = sst_spcov_type,
      anisotropy = sst_anisotropy,
      estmethod = "reml"
    )
  
  bathy_utm[["BT"]] <- predict(bt_mod, newdata = bathy_utm)
  bathy_utm[["SST"]] <- predict(sst_mod, newdata = bathy_utm)
  
  end_time <- Sys.time()
  message(difftime(end_time, start_time))
  
  bt_rast <- 
    dplyr::select(bathy_utm, BT) |>
    sf::st_transform(crs = "EPSG:3338") |>
    terra::rasterize(y = bathy, field = "BT")
  
  varnames(bt_rast) <- "gear_temperature"
  
  names(bt_rast) <- unique_years[jj]
  
  sst_rast <- 
    dplyr::select(bathy_utm, SST) |>
    sf::st_transform(crs = "EPSG:3338") |>
    terra::rasterize(y = bathy, field = "SST")
  
  varnames(sst_rast) <- "surface_temperature"
  
  names(sst_rast) <- unique_years[jj]
  
  if(jj == 1) {
    bt_layers <- bt_rast
    sst_layers <- sst_rast
  } else {
    bt_layers <- c(bt_layers, bt_rast)
    sst_layers <- c(sst_layers, sst_rast)
  }
  
}

# Region-specific data wrangling

if(region == "GOA") {
  
  # Eastern GOA wasn't sampled in 2001; mask to ESR subarea
  bt_layers[["2001"]] <- 
    terra::mask(
      bt_layers["2001"],
      esr_subareas[esr_subareas$AREA_NAME == "Eastern Gulf of Alaska", ],
      inverse = TRUE
    )
  
}

saveRDS(bt_layers, here::here("output", paste0(region, "_bt.rds")))
saveRDS(sst_layers, here::here("output", paste0(region, "_sst.rds")))

