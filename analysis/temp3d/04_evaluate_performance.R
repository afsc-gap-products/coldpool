library(coldpool)
library(akgfmaps)
library(patchwork)
library(ragg)
library(flextable)
library(officer)

make_diagnostic_plots <- function(region, layer, formula, anisotropy, spcov_type, save_png = TRUE) {
  
  # Extract the response variable name
  temp_var <- all.vars(as.formula(formula))[1]
  temp_sym <- rlang::sym(temp_var)
  
  # Load map layers
  map_layers <- akgfmaps::get_base_layers(select.region = region, set.crs = "EPSG:3338")
  
  # Load LOOCV results
  loocv_results <- 
    readRDS(file = here::here("output", region, paste0(region, "_splm_", layer, "_loocv.rds"))) |>
    do.call(what = dplyr::bind_rows) |>
    dplyr::mutate(
      region = .env$region, 
      layer = .env$layer
      ) |>
    dplyr::mutate(
      bias = !!temp_sym-fit_,
      abserr = abs(!!temp_sym - fit_),
      sqerr = (fit_ - !!temp_sym)^2
    )
  
  loocv_fit <- 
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
      spcov_type == .env$spcov_type, 
      anisotropy == .env$anisotropy, 
      as.character(formula) == as.character(.env$formula)
    ) |>
    sf::st_as_sf(coords = c("LONGITUDE_DD_START", "LATITUDE_DD_START"), crs = "WGS84") |>
    sf::st_transform(crs = 3338)
  
  # Calculate distance to land
  dist_matrix <- sf::st_distance(loocv_best, map_layers$akland)
  
  loocv_best$dist_to_land_km <- apply(dist_matrix, 1, min)/1000
  
  depth_fit <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      DEPTH_BIN = plyr::round_any(DEPTH_M, 25),
      LAYER = layer,
      REGION = region
    ) |>
    dplyr::group_by(DEPTH_BIN, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = sqrt(mean(sqerr, na.rm = TRUE)),
      .groups = "drop"
    )
  
  dist_fit <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      DIST_BIN = plyr::round_any(dist_to_land_km, 10),
      LAYER = layer,
      REGION = region
    ) |>
    dplyr::group_by(DIST_BIN, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = sqrt(mean(sqerr, na.rm = TRUE)),
      .groups = "drop"
    )
  
  year_fit <- 
    loocv_best |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      LAYER = layer,
      REGION = region
    ) |>
    dplyr::group_by(YEAR, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = sqrt(mean(sqerr, na.rm = TRUE)),
      .groups = "drop"
    )
  
  stn_fit <- 
    loocv_best |>
    dplyr::select(-STATION, -STRATUM, -SURVEY_DEFINITION_ID) |>
    sf::st_intersection(
      map_layers$survey.grid
    ) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      LAYER = layer,
      REGION = region
    ) |>
    dplyr::group_by(STATION, STRATUM, LAYER, REGION) |>
    dplyr::summarise(
      N = dplyr::n(),
      MEAN = mean(!!temp_sym),
      MAE = mean(abserr, na.rm = TRUE),
      BIAS = mean(bias, na.rm = TRUE),
      RMSPE = sqrt(mean(sqerr, na.rm = TRUE)),
      .groups = "drop"
    )
  
  stn_fit <- 
    dplyr::inner_join(
      map_layers$survey.grid,
      stn_fit,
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
    geom_abline(slope = 1, intercept = 0, linetype = 2, color = "firebrick") +
    scale_x_continuous(name = "Predicted (\u00B0C)") +
    scale_y_continuous(name = "Observed (\u00B0C)") +
    theme_bw() +
    facet_wrap(~YEAR)
  
  p_depth_vs_bias <- 
    ggplot() +
    geom_point(
      data = depth_fit,
      mapping = aes(x = DEPTH_BIN, y = BIAS)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "firebrick") +
    scale_x_continuous(name = "Depth (m)") +
    scale_y_continuous(name = "Bias (\u00B0C)") +
    theme_bw()
  
  p_depth_vs_mae <- 
    ggplot() +
    geom_point(
      data = depth_fit,
      mapping = aes(x = DEPTH_BIN, y = MAE)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "firebrick") +
    scale_x_continuous(name = "Depth (m)") +
    scale_y_continuous(name = "MAE (\u00B0C)") +
    theme_bw()
  
  p_dist_vs_bias <- 
    ggplot() +
    geom_point(
      data = dist_fit,
      mapping = aes(x = DIST_BIN, y = BIAS)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "firebrick") +
    scale_x_continuous(name = "Distance to land (km)") +
    scale_y_continuous(name = "Bias (\u00B0C)") +
    theme_bw()
  
  p_dist_vs_mae <- 
    ggplot() +
    geom_point(
      data = dist_fit,
      mapping = aes(x = DIST_BIN, y = MAE)
    ) +
    geom_hline(yintercept = 0, linetype = 2, color = "firebrick") +
    scale_x_continuous(name = "Distance to land (km)") +
    scale_y_continuous(name = "MAE (\u00B0C)") +
    theme_bw()
  
  bias_max <- max(abs(stn_fit$BIAS), na.rm = TRUE)
  bias_min <- -1 * bias_max 
  
  p_bias_map <- 
    ggplot() +
    geom_sf(data = stn_fit,
            mapping = aes(fill = BIAS), color = NA) +
    scale_fill_distiller(name = "Bias  (\u00B0C)", palette = "RdBu", limits = c(bias_min, bias_max)) +
    scale_x_continuous(limits = map_layers$plot.boundary$x, breaks = map_layers$lon.breaks) +
    scale_y_continuous(limits = map_layers$plot.boundary$y, breaks = map_layers$lat.breaks) +
    theme_dark() +
    theme(legend.key = element_rect(color = "grey20", linewidth = 0.2))
  
  p_fit_plot <- 
    (p_depth_vs_mae + p_depth_vs_bias) / (p_dist_vs_mae + p_dist_vs_bias)  +
    patchwork::plot_annotation(tag_levels = 'A')
  
  if(save_png == TRUE) {
    ragg::agg_png(
      filename = here::here("plots", region, paste0("fit_multipanel_", region, "_", layer, ".png")),
      width = 169,
      height = 169,
      units = "mm",
      res = 600
    )
    print(p_fit_plot)
    dev.off()
    
    ragg::agg_png(
      filename = here::here("plots", region, paste0("fit_by_year_", region, "_", layer, ".png")),
      width = 169,
      height = 169,
      units = "mm",
      res = 600
    )
    print(p_pred_vs_obs)
    dev.off()
    
    
    if(region == "GOA") {
      set_height <- 60
    } else {
      set_height <- 80
    }
    
    ragg::agg_png(
      filename = here::here("plots", region, paste0("fit_map_", region, "_", layer, ".png")),
      width = 169,
      height = set_height,
      units = "mm",
      res = 600
    )
    print(p_bias_map)
    dev.off()
    
  }
  
  
  output <- list(
    loocv_fit = loocv_fit,
    depth_fit = depth_fit,
    year_fit = year_fit,
    stn_fit = stn_fit,
    dist_fit = dist_fit,
    loocv_best = loocv_best,
    p_bias_map = p_bias_map,
    p_fit_plot = p_fit_plot,
    p_pred_vs_obs = p_pred_vs_obs
    
  )
  
  return(output)
  
}

#---------------------------------------------------------------------------------------------------
# Sandbox for model comparison ----
#---------------------------------------------------------------------------------------------------

# AI BT

ai_bt_0 <- make_diagnostic_plots(
  region     = "AI",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = TRUE,
  spcov_type = "circular",
  save_png   = FALSE
)

ai_bt_1 <- make_diagnostic_plots(
  region     = "AI",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
  anisotropy = FALSE,
  spcov_type = "exponential",
  save_png   = FALSE
)

ai_bt_2 <- make_diagnostic_plots(
  region     = "AI",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = TRUE,
  spcov_type = "exponential",
  save_png   = FALSE
)

ai_bt_0$p_fit_plot
ai_bt_1$p_fit_plot
ai_bt_2$p_fit_plot

ai_bt_0$p_pred_vs_obs
ai_bt_1$p_pred_vs_obs #best: similar performance at the center, better performance at extremes, best model in 
ai_bt_2$p_pred_vs_obs


goa_bt_0 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = TRUE,
  spcov_type = "circular",
  save_png   = FALSE
)

# GOA BT

goa_bt_1 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
  anisotropy = TRUE,
  spcov_type = "circular",
  save_png   = FALSE
)

goa_bt_2 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

goa_bt_3 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = FALSE,
  spcov_type = "matern",
  save_png   = FALSE
)

goa_bt_4 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
  anisotropy = FALSE,
  spcov_type = "matern",
  save_png   = FALSE
)

goa_bt_5 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "BT",
  formula    = "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
  anisotropy = TRUE,
  spcov_type = "spherical",
  save_png   = FALSE
)

# Second-order log-depth models have a depth bias, first-order models are better (max bias ~-0.1)
goa_bt_0$p_fit_plot # Depth-dependent bias
goa_bt_1$p_fit_plot # Minor depth bias
goa_bt_2$p_fit_plot # Depth-dependent bias
goa_bt_3$p_fit_plot # Depth-dependent bias
goa_bt_4$p_fit_plot # Minor depth bias
goa_bt_5$p_fit_plot # Minor depth bias

goa_bt_0$p_pred_vs_obs
goa_bt_1$p_pred_vs_obs
goa_bt_2$p_pred_vs_obs
goa_bt_3$p_pred_vs_obs
goa_bt_4$p_pred_vs_obs
goa_bt_5$p_pred_vs_obs

# AI SST
ai_sst_0 <- make_diagnostic_plots(
  region     = "AI",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

ai_sst_1 <- make_diagnostic_plots(
  region     = "AI",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

ai_sst_2 <- make_diagnostic_plots(
  region     = "AI",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ DEPTH_M",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

# Differences between models are pretty minor
ai_sst_0$p_fit_plot
ai_sst_1$p_fit_plot
ai_sst_2$p_fit_plot # Minor depth-dependent pattern in bias

ai_sst_0$p_pred_vs_obs
ai_sst_1$p_pred_vs_obs
ai_sst_2$p_pred_vs_obs

# GOA SST
goa_sst_0 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

goa_sst_1 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2)",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

goa_sst_2 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ DEPTH_M",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)

goa_sst_3 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2)",
  anisotropy = FALSE,
  spcov_type = "exponential",
  save_png   = FALSE
)

goa_sst_4 <- make_diagnostic_plots(
  region     = "GOA",
  layer      = "SST",
  formula    = "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
  anisotropy = TRUE,
  spcov_type = "matern",
  save_png   = FALSE
)


goa_sst_0$p_fit_plot
goa_sst_1$p_fit_plot # Depth bias
goa_sst_2$p_fit_plot # Depth bias
goa_sst_3$p_fit_plot # Depth bias
goa_sst_4$p_fit_plot 

goa_sst_0$p_pred_vs_obs
goa_sst_1$p_pred_vs_obs
goa_sst_2$p_pred_vs_obs
goa_sst_3$p_pred_vs_obs
goa_sst_4$p_pred_vs_obs

#---------------------------------------------------------------------------------------------------
# Settings for best models ----
#---------------------------------------------------------------------------------------------------

# AI BT: Selected model performs better at the extremes than models performing slightly better based on RMSPE 
# GOA BT: Selected model with first-order log(depth) has lower depth bias than second-order models; similar fit as Matern (w/o aniso) and spherical (with aniso)
# AI SST: Multiple models performed similarly, chose the model with the lowest RMSPE.
# GOA SST: Models without log transformed depth had depth bias; chose the model with second lowest RMSPE


best_models <- 
  data.frame(
    region = c("GOA", "GOA", "AI", "AI"),
    layer = c("BT", "SST", "BT", "SST"),
    spcov_type  = c("circular", "matern", "exponential", "matern"),
    anisotropy = c(TRUE, TRUE, FALSE, TRUE),
    formula = 
      c(
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))"
      ),
    label = c("ln(depth)", "ln(depth)", "ln(depth)", "ln(depth)")
  )


depth_out <- 
  dist_out <-  
  year_out <-
  stn_out <- 
  loocv_out <- 
  vector(mode = "list", length = nrow(best_models))

for(ii in 1:nrow(best_models)) {
  
  fit_results <- 
    make_diagnostic_plots(
      region     = best_models$region[ii],
      layer      = best_models$layer[ii],
      formula    = best_models$formula[ii],
      anisotropy = best_models$anisotropy[ii],
      spcov_type = best_models$spcov_type[ii],
      save_png   = TRUE
    )
  
  depth_out[[ii]] <- fit_results$depth_fit
  dist_out[[ii]]  <- fit_results$dist_fit
  year_out[[ii]]  <- fit_results$year_fit
  stn_out[[ii]]   <- fit_results$stn_fit
  loocv_out[[ii]] <- fit_results$loocv_fit
  
}


loocv_summary_table <- 
  do.call(what = dplyr::bind_rows, arg = loocv_out) |>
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

# Stations versus bias plots

rmspe_by_year <- do.call(what = dplyr::bind_rows, args = year_out) |>
  dplyr::mutate(LAYER = factor(LAYER, levels = c("SST", "BT")))

rmspe_by_year |>
  dplyr::group_by(REGION) |>
  dplyr::summarise(MEAN_N = mean(N))

305/383
302/383

p_rmspe_year <-
  ggplot(data = rmspe_by_year,
         mapping = aes(x = N, y = RMSPE)) +
  geom_smooth(method = 'gam', linewidth = 0.8) +
  geom_point() +
  geom_text_repel(mapping = aes(label = YEAR),
                  size = 2.2) +
  facet_grid(LAYER~REGION, scales = "free") +
  scale_x_continuous(name = "Stations (#)") +
  scale_y_continuous(name = "RMSPE (\u00B0C)") +
  theme_bw()# +
  # theme(axis.title.x = element_blank(),
  #       axis.text.x = element_blank())

p_mae_year <-
  ggplot(data = rmspe_by_year,
         mapping = aes(x = N, y = MAE)) +
  geom_smooth(method = 'gam', linewidth = 0.8) +
  geom_point() +
  geom_text_repel(mapping = aes(label = YEAR),
                  size = 2.2) +
  facet_grid(LAYER~REGION, scales = "free") +
  scale_x_continuous(name = "Stations (#)") +
  scale_y_continuous(name = "MAE (\u00B0C)") +
  theme_bw() #+
  # theme(axis.title.x = element_blank(),
  #       axis.text.x = element_blank())

p_bias_year <-
  ggplot(data = rmspe_by_year,
         mapping = aes(x = N, y = BIAS)) +
  geom_smooth(method = 'gam', linewidth = 0.8) +
  geom_point() +
  geom_text_repel(mapping = aes(label = YEAR),
                  size = 2.2) +
  facet_grid(LAYER~REGION, scales = "free") +
  scale_x_continuous(name = "Stations (#)") +
  scale_y_continuous(name = "Bias (\u00B0C)") +
  theme_bw() +
  theme()

p_stns_vs_error <- p_rmspe_year / p_mae_year / p_bias_year+ 
  plot_layout(axes = "collect_x")

png(filename = here::here("plots", "n_stations_vs_error.png"), width = 169, height = 180, units = "mm", res = 300)
print(p_stns_vs_error)
dev.off()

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
      rhs == "I(log(DEPTH_M)) + I(log(DEPTH_M)^2)" ~ "T = β₀ + β₁ln(Z) + β₂[ln(Z)]² + τ + ε",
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
