library(coldpool)
library(akgfmaps)
library(patchwork)
library(ragg)

best_models <- 
  data.frame(
    region = c("GOA", "GOA", "AI", "AI"),
    layer = c("BT", "SST", "BT", "SST"),
    spcov_type  = c("circular", "circular", "exponential", "matern"),
    anisotropy = c(TRUE, TRUE, TRUE, TRUE),
    formula = 
      c(
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "SURFACE_TEMPERATURE_C ~ DEPTH_M",
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M))^2",
        "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))"
      )
  )

for(ii in 1:nrow(best_models)) {
  # for(ii in 1:2) {

  sel_region <- best_models$region[ii]
  sel_layer <- best_models$layer[ii]
  sel_formula <- best_models$formula[ii]
  sel_anisotropy <- best_models$anisotropy[ii]
  sel_spcov_type <- best_models$spcov_type[ii]
  
  # Extract the response variable name
  temp_var <- all.vars(as.formula(sel_formula))[1]
  temp_sym <- rlang::sym(temp_var)
  
  # Load map layers
  map_layers <- akgfmaps::get_base_layers(select.region = sel_region, set.crs = "EPSG:3338")
  
  # Load LOOCV results
  loocv_results <- 
    readRDS(file = here::here("output", sel_region, paste0(sel_region, "_splm_", sel_layer, "_loocv.rds"))) |>
    do.call(what = dplyr::bind_rows) |>
    dplyr::mutate(region = sel_region, layer = sel_layer)
  
  loocv_best <- 
    loocv_results |>
    dplyr::filter(
      spcov_type == sel_spcov_type, 
      anisotropy == sel_anisotropy, 
      as.character(formula) == sel_formula
    ) |>
    dplyr::mutate(
      prederr = fit_ - !!temp_sym,
      SQPE = (fit_ - !!temp_sym)^2
    ) |>
    sf::st_as_sf(coords = c("LONGITUDE_DD_START", "LATITUDE_DD_START"), crs = "WGS84") |>
    sf::st_transform(crs = 3338) |>
    dplyr::mutate(abs_prederr = abs(prederr)) |>
    dplyr::arrange(abs_prederr)
  
  # Calculate distance to land
  dist_matrix <- sf::st_distance(loocv_best, map_layers$akland)
  
  loocv_best$dist_to_land_km <- apply(dist_matrix, 1, min)/1000
  
  p_prederr_boxplot <- 
    ggplot() +
    geom_boxplot(
      data = loocv_best,
      mapping = aes(x = plyr::round_any(!!temp_sym, 0.25), y = prederr, group = plyr::round_any(!!temp_sym, 0.25)),
      size = 0.2
    ) +
    geom_hline(yintercept = 0, linetype = 2, linewidth = 0.2, color = "red") +
    geom_smooth(
      data = loocv_best,
      mapping = aes(x = plyr::round_any(!!temp_sym, 0.25), y = prederr),
      linewidth = 0.4,
      method = 'gam'
      ) +
    scale_x_continuous(name = paste0("Observed ", sel_layer, " (\u00B0C)")) +
    scale_y_continuous(name = "Error (\u00B0C)") +
    theme_bw() +
    theme(
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9)
    )
  
  p_depth_prederr_boxplot <- ggplot() +
    geom_boxplot(
      data = loocv_best,
      mapping = aes(x = DEPTH_M, y = prederr, group = plyr::round_any(DEPTH_M, 25)),
      size = 0.2
    ) +
    geom_hline(yintercept = 0, linetype = 2, linewidth = 0.2, color = "red") +
    geom_smooth(
      data = loocv_best,
      mapping = aes(x = DEPTH_M, y = prederr),
      linewidth = 0.4,
      method = 'gam'
      ) +
    scale_x_continuous(name = "Depth (m)") +
    scale_y_continuous(name = "Error (\u00B0C)") +
    theme_bw() +
    theme(
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9)
    )
  
  p_dist_prederr_boxplot <- ggplot() +
    geom_boxplot(
      data = loocv_best,
      mapping = aes(x = dist_to_land_km, y = prederr, group = plyr::round_any(dist_to_land_km, 10)),
      size = 0.2
    ) +
    geom_hline(yintercept = 0, linetype = 2, linewidth = 0.2, color = "red") +
    geom_smooth(
      data = loocv_best,
      mapping = aes(x = dist_to_land_km, y = prederr),
      linewidth = 0.4,
      method = 'gam'
    ) +
    scale_x_continuous(name = "Distance to land (km)") +
    scale_y_continuous(name = "Error (\u00B0C)") +
    theme_bw() +
    theme(
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9)
    )
  
  p_year_prederr_boxplot <- ggplot() +
    geom_hline(yintercept = 0, linetype = 2, linewidth = 0.2, color = "red") +
    geom_boxplot(
      data = loocv_best,
      mapping = aes(x = YEAR, y = prederr, group = YEAR),
      width = 1,
      size = 0.2
    ) +
    geom_smooth(
      data = loocv_best,
      mapping = aes(x = YEAR, y = prederr),
      linewidth = 0.4,
      method = 'gam'
      ) +
    scale_x_continuous(name = "Year") +
    scale_y_continuous(name = "Error (\u00B0C)") +
    theme_bw() +
    theme(
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9)
    )
  
  rmspe_by_year <- loocv_best |>
    dplyr::group_by(
      YEAR,
      region, 
      layer
    ) |>
    dplyr::summarise(
      n_stn = dplyr::n(),
      MSE = mean(SQPE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      RMSPE = sqrt(MSE)
    )
  
  p_stations_vs_rmspe <- 
    ggplot(
      data = rmspe_by_year,
           mapping = aes(
             x = n_stn,
             y = RMSPE)
      ) +
    geom_point(size = 0.2) +
    geom_smooth(
      linewidth = 0.4,
                method = 'gam'
      ) +
    scale_x_continuous(name = "Stations/year (#)") +
    scale_y_continuous(name = "RMSPE (\u00B0C)") +
    theme_bw() +
    theme(
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9)
    )
  
  max_abs_prederr <- max(abs(loocv_best$prederr), na.rm = TRUE)
  
  p_prederr_map <- 
    ggplot() +
    geom_sf(
      data = map_layers$akland,
      fill = "grey50",
      color = "black"
            ) +
    geom_sf(
      data = loocv_best,
      mapping = aes(color = prederr),
      size = 0.15
    ) +
    facet_wrap(~YEAR, ncol = 3) +
    scale_color_distiller(
      name = "Error (\u00B0C)",
      palette = "RdBu",
      limits = c(-max_abs_prederr, max_abs_prederr)
    ) +
    scale_x_continuous(limits = map_layers$plot.boundary$x) +
    scale_y_continuous(limits = map_layers$plot.boundary$y) +
    theme_dark() +
    theme(
      axis.text = element_text(size = 6),
      axis.title = element_text(size = 9),
      panel.grid = element_line(linewidth = 0.1)
    )
  
  p_fit_plot <- 
    p_prederr_boxplot / p_depth_prederr_boxplot / p_dist_prederr_boxplot / p_year_prederr_boxplot / p_stations_vs_rmspe +
    patchwork::plot_annotation(tag_levels = 'A')
  
  ragg::agg_png(
    filename = here::here("plots", sel_region, paste0("fit_multipanel_", sel_region, "_", sel_layer, ".png")),
    width = 169,
    height = 180,
    units = "mm",
    res = 600
  )
  print(p_fit_plot)
  dev.off()
  
  
  
  if(sel_region == "GOA") {
    set_height <- 120
  } else {
    set_height <- 140
  }
  
  ragg::agg_png(
    filename = here::here("plots", sel_region, paste0("fit_map_", sel_region, "_", sel_layer, ".png")),
    width = 169,
    height = set_height,
    units = "mm",
    res = 600
  )
  print(p_prederr_map)
  dev.off()
  
}
  
