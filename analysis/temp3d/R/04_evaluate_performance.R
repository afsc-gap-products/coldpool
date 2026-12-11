library(coldpool)
library(akgfmaps)
library(patchwork)
library(ragg)
library(flextable)
library(officer)

best_models <- 
  data.frame(
    region = c("GOA", "GOA", "AI", "AI"),
    layer = c("BT", "SST", "BT", "SST"),
    spcov_type  = c("circular", "matern", "exponential", "matern"),
    anisotropy = c(TRUE, TRUE, FALSE, TRUE),
    formula = 
      c(
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "SURFACE_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2)",
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))"
      ),
    label = c("ln(depth)", "depth+depth^2", "ln(depth)", "ln(depth)")
  )

depth_fit <- 
  dist_fit <-  
  year_fit <-
  stn_fit <- 
  loocv_fits <- 
  vector(mode = "list", length = nrow(best_models))

for(ii in 1:nrow(best_models)) {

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
    dplyr::mutate(region = sel_region, layer = sel_layer) |>
    dplyr::mutate(
      bias = !!temp_sym-fit_,
      abserr = abs(!!temp_sym - fit_),
      sqerr = (fit_ - !!temp_sym)^2
    )
  
  loocv_fits[[ii]] <- 
    loocv_results |>
    dplyr::mutate(formula = as.character(formula)) |>
    dplyr::group_by(
      YEAR, region, layer, anisotropy, spcov_type, formula
    ) |>
    dplyr::summarise(
      BIAS = mean(bias, na.rm = TRUE),
      MAE = mean(abserr, na.rm = TRUE),
      RMSPE = sqrt(mean(sqerr, na.rm = TRUE))
    )
  
  loocv_best <- 
    loocv_results |>
    dplyr::filter(
      spcov_type == sel_spcov_type, 
      anisotropy == sel_anisotropy, 
      as.character(formula) == sel_formula
    ) |>
    sf::st_as_sf(coords = c("LONGITUDE_DD_START", "LATITUDE_DD_START"), crs = "WGS84") |>
    sf::st_transform(crs = 3338)
  
  loocv_center <-
    loocv_best |>
    dplyr::select(-STATION, -STRATUM) |>
    sf::st_intersection(
      map_layers$survey.grid
    )
  
  # Calculate distance to land
  dist_matrix <- sf::st_distance(loocv_best, map_layers$akland)
  
  loocv_best$dist_to_land_km <- apply(dist_matrix, 1, min)/1000
  
  depth_fit[[ii]] <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      DEPTH_BIN = plyr::round_any(DEPTH_M, 25),
      LAYER = sel_layer,
      REGION = sel_region
      ) |>
    dplyr::group_by(DEPTH_BIN, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = mean(sqerr, na.rm = TRUE),
      .groups = "drop"
    )
  
  dist_fit[[ii]] <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      DIST_BIN = plyr::round_any(dist_to_land_km, 10),
      LAYER = sel_layer,
      REGION = sel_region
    ) |>
    dplyr::group_by(DIST_BIN, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = mean(sqerr, na.rm = TRUE)
    )
  
  year_fit[[ii]] <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      LAYER = sel_layer,
      REGION = sel_region
    ) |>
    dplyr::group_by(YEAR, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = mean(sqerr, na.rm = TRUE)
    )
  
  year_fit[[ii]] <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      LAYER = sel_layer,
      REGION = sel_region
    ) |>
    dplyr::group_by(YEAR, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = mean(sqerr, na.rm = TRUE)
    )
  
  stn_fit[[ii]] <- 
    loocv_best |>
    dplyr::select(-STATION, -STRATUM, -SURVEY_DEFINITION_ID) |>
    sf::st_intersection(
      map_layers$survey.grid
    ) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      LAYER = sel_layer,
      REGION = sel_region
    ) |>
    dplyr::group_by(STATION, STRATUM, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = mean(sqerr, na.rm = TRUE),
      .groups = "drop"
    )
  
  stn_fit[[ii]] <- 
    dplyr::inner_join(
      map_layers$survey.grid,
      stn_fit[[ii]],
      by = c("STATION", "STRATUM")
    )
  
  p_pred_vs_obs <- 
    ggplot() +
    geom_point(
      data = loocv_best,
      mapping = aes(y = !!temp_sym, x = fit_),
      color = "cyan3",
      alpha = 0.5,
      size = 0.3
    ) +
    geom_smooth(
      data = loocv_best,
      mapping = aes(y = !!temp_sym, x = fit_, group = YEAR),
      method = "gam",
      linewidth = 0.8,
      alpha = 0.2
    ) +
    geom_abline(slope = 1, intercept = 0, linetype = 2, color = "red") +
    scale_x_continuous(name = "Predicted (\u00B0C)") +
    scale_y_continuous(name = "Observed (\u00B0C)") +
    theme_bw() +
    facet_wrap(~YEAR)
  
  p_depth_vs_bias <- 
    ggplot() +
    geom_point(
      data = depth_fit[[ii]],
      mapping = aes(x = DEPTH_BIN, y = BIAS)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "red") +
    scale_x_continuous(name = "Depth (m)") +
    scale_y_continuous(name = "Bias (\u00B0C)") +
    theme_bw()
  
  p_depth_vs_mae <- 
  ggplot() +
    geom_point(
      data = depth_fit[[ii]],
      mapping = aes(x = DEPTH_BIN, y = MAE)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "red") +
    scale_x_continuous(name = "Depth (m)") +
    scale_y_continuous(name = "MAE (\u00B0C)") +
    theme_bw()
  
  p_dist_vs_bias <- 
  ggplot() +
    geom_point(
      data = dist_fit[[ii]],
      mapping = aes(x = DIST_BIN, y = BIAS)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "red") +
    scale_x_continuous(name = "Distance to land (km)") +
    scale_y_continuous(name = "Bias (\u00B0C)") +
    theme_bw()
  
  p_dist_vs_mae <- 
  ggplot() +
    geom_point(
      data = dist_fit[[ii]],
      mapping = aes(x = DIST_BIN, y = MAE)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "red") +
    scale_x_continuous(name = "Distance to land (km)") +
    scale_y_continuous(name = "MAE (\u00B0C)") +
    theme_bw()
  
  bias_max <- max(abs(stn_fit[[ii]]$BIAS), na.rm = TRUE)
  bias_min <- -1 * bias_max 
  
  p_bias_map <- 
    ggplot() +
    geom_sf(data = stn_fit[[ii]],
            mapping = aes(fill = BIAS), color = NA) +
    scale_fill_distiller(name = "Bias  (\u00B0C)", palette = "RdBu", limits = c(bias_min, bias_max)) +
    scale_x_continuous(limits = map_layers$plot.boundary$x, breaks = map_layers$lon.breaks) +
    scale_y_continuous(limits = map_layers$plot.boundary$y, breaks = map_layers$lat.breaks) +
    theme_dark() +
    theme(legend.key = element_rect(color = "grey20", linewidth = 0.2))
  
  p_fit_plot <- 
    (p_depth_vs_mae + p_depth_vs_bias) / (p_dist_vs_mae + p_dist_vs_bias)  +
    patchwork::plot_annotation(tag_levels = 'A')
  
  ragg::agg_png(
    filename = here::here("plots", sel_region, paste0("fit_multipanel_", sel_region, "_", sel_layer, ".png")),
    width = 169,
    height = 169,
    units = "mm",
    res = 600
  )
  print(p_fit_plot)
  dev.off()
  
  ragg::agg_png(
    filename = here::here("plots", sel_region, paste0("fit_by_year_", sel_region, "_", sel_layer, ".png")),
    width = 169,
    height = 169,
    units = "mm",
    res = 600
  )
  print(p_pred_vs_obs)
  dev.off()

  
  if(sel_region == "GOA") {
    set_height <- 60
  } else {
    set_height <- 80
  }
  
  ragg::agg_png(
    filename = here::here("plots", sel_region, paste0("fit_map_", sel_region, "_", sel_layer, ".png")),
    width = 169,
    height = set_height,
    units = "mm",
    res = 600
  )
  print(p_bias_map)
  dev.off()
  
}



loocv_summary_table <- 
  do.call(what = dplyr::bind_rows, arg = loocv_fits) |>
  dplyr::group_by(region, layer, anisotropy, spcov_type, formula) |>
  dplyr::summarise(
    GRAND_BIAS = mean(BIAS),
    GRAND_MAE = mean(MAE),
    GRAND_RMSPE = mean(RMSPE),
    .groups = "drop"
  ) |>
  dplyr::arrange(region, layer, GRAND_RMSPE) |>
  dplyr::mutate(
    `Region/layer` = paste0(region, " ", layer),
    `Anis.` = ifelse(anisotropy == TRUE, "Yes", "No"),
    
    GRAND_BIAS = sprintf("%.3f", GRAND_BIAS),
    GRAND_MAE = sprintf("%.3f", GRAND_MAE),
    GRAND_RMSPE = sprintf("%.3f", GRAND_RMSPE),
  )


# Best-fit model table
best_model_table <-
  dplyr::inner_join(
    loocv_summary_table, 
    best_models
  ) |>
  dplyr::select(
    `Region/layer`,
    `Spatial covariance` = spcov_type,
    `Anis.`,
    `Depth effect` = label,
    Bias = GRAND_BIAS,
    MAE = GRAND_MAE,
    RMSPE = GRAND_RMSPE
  )

write.csv(best_model_table, file = here::here("plots", "best_model_table.csv"), row.names = FALSE)


# Full model table for supplement
supp_model_table <- 
  loocv_summary_table |>
  dplyr::mutate(
    rhs = stringr::str_trim(stringr::str_remove(formula, "^.*~")),
    
    # Format fixed effects + spatial random effects + error
    form = dplyr::case_when(
      rhs == "1" ~ "T = β₀ + τ + ε",
      rhs == "DEPTH_M" ~ "T = β₀ + β₁Z + τ + ε",
      rhs == "DEPTH_M + I(DEPTH_M^2)" ~ "T = β₀ + β₁Z + β₂Z² + τ + ε",
      rhs == "I(log(DEPTH_M))" ~ "T = β₀ + β₁ln(Z) + τ + ε",
      rhs %in% c("I(log(DEPTH_M)) + I(log(DEPTH_M)^2)", 
                 "I(log(DEPTH_M)) + I(log(DEPTH_M))^2") ~ "T = β₀ + β₁ln(Z) + β₂[ln(Z)]² + τ + ε",
      TRUE ~ formula
    )
  ) |>
  select(-rhs) |>
  dplyr::select(
    `Region/layer`,
    `Spatial covariance` = spcov_type,
    `Anis.`,
    `Formula` = form,
    Bias = GRAND_BIAS,
    MAE = GRAND_MAE,
    RMSPE = GRAND_RMSPE
  )

# Build supplemental table
ft <- supp_model_table |>
  flextable() |>
  theme_booktabs() |>
  merge_v(j = "Region/layer") |>
  valign(j = "Region/layer", valign = "top", part = "body") |>
  align(j = c("Region/layer", "Spatial covariance", "Formula"), align = "left", part = "all") |>
  align(j = "Anis.", align = "center", part = "all") |>
  align(j = c("Bias", "MAE", "RMSPE"), align = "right", part = "all") |>
  bold(part = "header") |>
  paginate(init = TRUE, hdr_ftr = TRUE) |>
  font(fontname = "Cambria", part = "all") |>
  fontsize(size = 9.5, part = "body") |>
  fontsize(size = 10, part = "header") |>
  hline(
    i = ~ !duplicated(`Region/layer`, fromLast = TRUE),
    border = fp_border(color = "gray80", width = 0.5)
  ) |>
  add_footer_lines(
    "Note: T = temperature (°C); Z = depth (m); τ = spatial random effect; ε = independent error; Anis. = geometric anisotropy."
  ) |>
  fontsize(size = 8.5, part = "footer") |>
  italic(part = "footer") |>
  autofit() |>
  set_table_properties(layout = "autofit", width = 1)

# Export to Word with keepnext = FALSE so Word allows the table to start right under your manual caption
doc <- read_docx() |>
  body_set_default_section(
    prop_section(
      page_size = page_size(orient = "portrait"),
      page_margins = page_mar(top = 1, bottom = 1, left = 1, right = 1)
    )
  ) |>
  body_add_flextable(ft, keepnext = FALSE)

print(doc, target = here::here("plots", "supp_model_table.docx"))
