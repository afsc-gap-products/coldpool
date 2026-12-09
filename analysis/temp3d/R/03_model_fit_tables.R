
model_performance_table <- 
  readRDS(
    here::here("output", region, paste0(region, "_splm_interp_performance.rds"))
  )

# Model selection ----
# Compare models based on RMSPE
model_performance_table |>
  dplyr::group_by(region, layer, spcov_type, anisotropy, formula) |>
  dplyr::summarise(mean_bias = mean(bias),
                   mean_mspe = mean(mspe),
                   mean_rmspe = mean(rmspe),
                   mean_cor2 = mean(cor2),
                   n_best = sum(best)) |>
  dplyr::mutate(form_char = as.character(formula)) |>
  dplyr::filter(n_best > 0) |>
  dplyr::arrange(layer, mean_rmspe)

# Make model performance table ---------------------------------------------------------------------

model_summary <- 
  dplyr::bind_rows(
    readRDS(here::here("output", "ai", paste0("ai_splm_interp_performance.rds"))),
    readRDS(here::here("output", "goa", paste0("goa_splm_interp_performance.rds")))
  ) |>
  dplyr::mutate(form_char = as.character(formula)) |>
  dplyr::inner_join(
    data.frame(
      form_char = c(
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "GEAR_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
        "GEAR_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2)",
        "GEAR_TEMPERATURE_C ~ DEPTH_M",
        "GEAR_TEMPERATURE_C ~ 1",
        "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M))",
        "SURFACE_TEMPERATURE_C ~ I(log(DEPTH_M)) + I(log(DEPTH_M)^2)",
        "SURFACE_TEMPERATURE_C ~ DEPTH_M + I(DEPTH_M^2)",
        "SURFACE_TEMPERATURE_C ~ DEPTH_M",
        "SURFACE_TEMPERATURE_C ~ 1"
      ),
      form_lab = c("log(depth)", "log(depth) + log(depth)^2", "depth + depth^2", "depth", "none")
    )
  ) |>
  dplyr::mutate(
    form_lab = factor(form_lab, levels = c("none", "depth", "depth + depth^2", "log(depth)", "log(depth) + log(depth)^2"))
  )


best_model_tally <- 
  model_summary |>
  dplyr::group_by(region, layer, spcov_type, anisotropy, form_lab, form_char) |>
  dplyr::summarise(mean_bias = mean(bias),
                   mean_mspe = mean(mspe),
                   mean_rmspe = mean(rmspe),
                   mean_cor2 = mean(cor2),
                   n_best = sum(best)) |>
  # dplyr::filter(n_best > 0) |>
  dplyr::arrange(layer, region, mean_rmspe)

# Create best model table
best_model_tally |>
  dplyr::mutate(anisotropy = dplyr::if_else(anisotropy == TRUE, "Yes", "No"),
                layer = paste0(region, " _", layer),
                mean_rmspe = format(round(mean_rmspe, 3), nsmall = 3)) |>
  dplyr::ungroup() |>
  dplyr::select(Layer = layer, `Spatial covariance` = spcov_type, anisotropy, Years = n_best, `Depth effect` = form_lab, RMSPE = mean_rmspe, bias = mean_bias, cor2 = mean_cor2) |>
  write.csv(file = here::here("plots", "best_model_table.csv"), row.names = FALSE)

ggplot() +
  geom_boxplot(data = 
                 best_model_tally |>
                 dplyr::inner_join(model_summary),
               mapping = aes(x = paste0(spcov_type, dplyr::if_else(anisotropy, "-anis.", "")),
                             y = rmspe)) +
  scale_x_discrete(name = "Model") +
  scale_y_continuous(name = "Annual MSPE") +
  theme_bw()

p_rmspe_bt <-
  ggplot() +
  geom_point(data = 
               dplyr::filter(model_summary, layer == "bottom") |>
               dplyr::arrange(rmspe),
             mapping = aes(x = YEAR,
                           y = rmspe,
                           color = spcov_type,
                           shape = anisotropy)) +
  scale_x_continuous(name = "Year") +
  scale_y_continuous(name = "RMSPE (bottom)") +
  scale_shape(name = "Anisotropy", solid = FALSE) +
  scale_color_colorblind(name = "Sp. cov.") +
  facet_grid(region~form_lab, scales = "free_y") +
  theme_bw()

p_rmspe_st <- 
  ggplot() +
  geom_point(data = 
               dplyr::filter(model_summary, layer == "surface") |>
               dplyr::arrange(rmspe),
             mapping = aes(x = YEAR,
                           y = rmspe,
                           color = spcov_type,
                           shape = anisotropy)) +
  scale_x_continuous(name = "Year") +
  scale_y_continuous(name = "RMSPE (surface)") +
  scale_shape(name = "Anisotropy", solid = FALSE) +
  scale_color_colorblind(name = "Sp. cov.") +
  facet_grid(region~form_lab, scales = "free_y") +
  theme_bw()

p_annual_rmspe_grid <- 
  (p_rmspe_st + theme(axis.title.x = element_blank())) / 
  p_rmspe_bt + 
  plot_layout(guides = "collect")

# p_legend <- cowplot::get_legend(p_rmspe_bt, return_all = TRUE)
# 
# p_annual_rmspe_grid <- 
#   cowplot::plot_grid(
#     cowplot::plot_grid(
#       p_rmspe_st + 
#         theme(legend.position = "none", axis.title.x = element_blank()),
#       p_rmspe_bt + theme(legend.position = "none"),
#       nrow = 2,
#       align = "v"
#     ),
#     p_legend,
#     ncol = 2,
#     rel_widths = c(0.85, 0.15)
#   )

png(
  here::here("plots", "rmspe_annual_grid.png"), 
  width = 169, 
  height = 140, 
  units = "mm",
  res = 300)
print(p_annual_rmspe_grid)
dev.off()