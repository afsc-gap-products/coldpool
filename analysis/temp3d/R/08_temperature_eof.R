# Empirical orthogonal functions on temperature grids

# Temperature EOF
library(coldpool)
library(cowplot)
library(akgfmaps)
library(ggplot2)
library(dplyr)
library(tidyr)

run_eof_cellwise <- function(x, selected_eof = NULL) {
  
  n_years <- dim(x)[3]
  
  dat_wide <- t(as.matrix(x))
  
  eof_coords <- terra::crds(x, na.rm = FALSE)
  
  # Remove NA
  dat_cols <- which(!is.na(dat_wide[1, ]))
  dat_wide <- dat_wide[, dat_cols]
  eof_coords <- eof_coords[dat_cols, 1:2]
  
  # Spatial cell-wise trend
  spat_mean <- apply(dat_wide, 2, mean, na.rm = TRUE) # Spatial mean for each pixel
  Zspat_detrend <- dat_wide - outer(rep(1, n_years), spat_mean)
  Zt <- 1 / sqrt(n_years - 1) * Zspat_detrend
  
  # Singular value decomposition
  E <- svd(Zt)
  
  # V matrix: EOFs in space-wide format
  V <- E$v
  colnames(E$v) <- paste0("EOF", 1:nrow(dat_wide))
  
  # Normalized EOFs over space
  EOFs <- cbind(eof_coords, E$v) 
  
  # U matrix: Principal components time series
  TS <- data.frame(E$u) |>
    dplyr::mutate(t = 1:nrow(E$u)) |>
    tidyr::gather(EOF, PC, -t)
  
  # Normalized time series
  TS$nPC <- TS$PC * sqrt(n_years - 1)
  
  # Variance explained by EOF
  var_expl <- E$d^2 / sum(E$d^2)
  
  # Build scree plot
  scree_df <- data.frame(
    EOF = seq_along(var_expl),
    var_expl = var_expl * 100
  ) |>
    dplyr::filter(EOF <= 15)
  
  scree_plot <- ggplot(scree_df, aes(x = EOF, y = var_expl)) +
    {
      if (!is.null(selected_eof)) {
        geom_vline(
          xintercept = selected_eof,
          linetype = "dashed",
          color = "firebrick3",
          linewidth = 0.6
        )
      }
    } +
    geom_line(linewidth = 0.5, color = "grey20") +
    geom_point(size = 2, color = "grey20") +
    {
      if (!is.null(selected_eof)) {
        geom_point(
          data = dplyr::filter(scree_df, EOF == selected_eof),
          size = 3.5,
          color = "firebrick3"
        )
      }
    } +
    scale_x_continuous(name = "EOF", breaks = seq(1, max(scree_df$EOF), by = 1)) +
    scale_y_continuous(name = "Variance explained (%)") +
    theme(
      panel.border = element_rect(color = "black", fill = NA),
      panel.background = element_rect(fill = NA, color = "black"),
      axis.title = element_text(size = 9),
      axis.text = element_text(size = 8),
      plot.title = element_text(size = 10, hjust = 0.5),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  print(scree_plot)
  
  return(list(
    time_series = TS, 
    EOFs = EOFs, 
    EOF_var_expl = var_expl, 
    svd = E, 
    dat = dat_wide,
    scree_plot = scree_plot
  ))
}


#' Function to plot empirical orthogonal function maps and time series -----------------------------
plot_eof <- function(eof_obj, which_eof = 1, normalize_eof = TRUE, region, years, alpha = 0.05) {
  
  akgfmaps_list <- akgfmaps::get_base_layers(select.region = region, set.crs = "EPSG:3338")
  
  timeseries_df <- eof_obj$time_series
  eof_mat <- eof_obj$dat
  pc_vec <- timeseries_df$PC[timeseries_df$EOF == paste0("X", which_eof)]
  
  eof_cor <- numeric(ncol(eof_mat))
  eof_pval <- numeric(ncol(eof_mat))
  
  for (i in seq_len(ncol(eof_mat))) {
    ct <- cor.test(pc_vec, eof_mat[, i], method = "pearson")
    eof_cor[i] <- ct$estimate
    eof_pval[i] <- ct$p.value
  }
  
  # Select spatial values to plot
  if (normalize_eof) {
    sel_spatial <- data.frame(
      x = eof_obj$EOFs[, "x"], 
      y = eof_obj$EOFs[, "y"], 
      value = eof_cor,
      sig_pos = eof_pval < alpha
    )
  } else {
    sel_spatial <- reshape2::melt(eof_obj$EOFs, id.vars = c("x", "y")) %>% 
      dplyr::filter(variable %in% c(paste0("EOF", which_eof)))
    sel_spatial$sig_pos <- eof_pval < alpha
  }
  
  # Convert significant positive cells into dissolved sf polygons for outlining
  sig_poly_layer <- NULL
  if (any(sel_spatial$sig_pos, na.rm = TRUE)) {
    sig_rast <- terra::rast(
      sel_spatial[, c("x", "y", "sig_pos")], 
      type = "xyz", 
      crs = "EPSG:3338"
    )
    # Set FALSE cells to NA so as.polygons() only traces TRUE regions
    sig_rast[sig_rast == 0] <- NA
    sig_poly <- sf::st_as_sf(terra::as.polygons(sig_rast, dissolve = TRUE))
    
    sig_poly_layer <- geom_sf(
      data = sig_poly, 
      fill = NA, 
      color = "red", 
      linewidth = 0.2
    )
  }
  
  # Position EOF label inside map: top-left for GOA, top-right for AI
  is_ai <- tolower(region) == "ai"
  eof_label_layer <- annotate(
    "text",
    x = if (is_ai) Inf else -Inf,
    y = Inf,
    label = paste0("EOF", which_eof),
    hjust = if (is_ai) 1.15 else -0.15,
    vjust = 1.4,
    size = 3,
    fontface = "bold"
  )
  
  eof_map <- 
    ggplot() + 
    geom_tile(data = sel_spatial, aes(x = x, y = y, fill = cut(value, seq(-1, 1, 0.2)))) +
    sig_poly_layer +
    geom_sf(data = akgfmaps_list$akland, fill = "grey50", color = NA) +
    geom_sf(data = sf::st_graticule(lat = seq(50, 64, 2), lon = seq(-180, -140, 5), margin = 1e-5), color = alpha("grey70", 0.3), linewidth = rel(0.3)) +
    eof_label_layer +
    scale_fill_manual(values = scales::brewer_pal(pal = "BrBG")(10), drop = FALSE) +
    scale_x_continuous(limits = akgfmaps_list$plot.boundary$x, breaks = akgfmaps_list$lon.breaks) +
    scale_y_continuous(limits = akgfmaps_list$plot.boundary$y, breaks = akgfmaps_list$lat.breaks) +    
    theme(panel.border = element_rect(color = "black", fill = NA),
          panel.background = element_rect(fill = NA, color = "black"),
          legend.key = element_rect(fill = NA, color = "NA", linewidth = 0.5),
          legend.position = "right",
          legend.key.width = unit(2, units = "mm"),
          legend.key.height = unit(1, units = "mm"),
          axis.title = element_blank(),
          axis.text = element_text(size = 7),
          legend.text = element_text(size = 8),
          legend.title = element_blank(),
          plot.background = element_rect(fill = NA, color = NA))
  
  time_series <- subset(timeseries_df, EOF %in% c(paste0("X", which_eof)))
  time_series$year <- years
  
  eof_timeseries <- ggplot(data = time_series, 
                           aes(x = year, y = nPC)) + 
    geom_point() + 
    geom_hline(yintercept = 0, linetype = 2) +
    scale_x_continuous(name = "Year", breaks = seq(min(time_series$year), max(time_series$year), 4)) +
    scale_y_continuous(name = paste0("PC", which_eof, " (", format(100 * round(eof_obj$EOF_var_expl[which_eof], 3), nsmall = 1), "%)"),
                       labels = scales::number_format(accuracy = 0.1)) +
    theme(panel.border = element_rect(color = "black", fill = NA),
          panel.background = element_rect(fill = NA, color = "black"),
          legend.key = element_rect(fill = NA, color = "grey70"),
          legend.position = "none",
          axis.title = element_text(size = 8),
          axis.text = element_text(size = 8),
          plot.background = element_rect(fill = NA, color = NA))
  
  print(cowplot::plot_grid(eof_map, eof_timeseries, nrow = 1, rel_widths = c(6, 4)))
  
  # Make continuous bar legend
  cbar.legend <-
    coldpool::legend_discrete_cbar(
      breaks = seq(-1, 1, 0.2),
      colors = scales::brewer_pal(pal = "BrBG")(10),
      legend_direction = "vertical",
      font_size = 2,
      width = 1,
      expand_size.x = 0.3,
      expand_size.y = 0.1,
      expand.x = 0.1,
      expand.y = 0.8,
      spacing_scaling = 1.5,
      text.hjust = 0,
      font.family = "sans",
      neat.labels = TRUE
    )
  
  cbar.legend.horizontal <- 
    coldpool::legend_discrete_cbar(
      breaks = seq(-1, 1, 0.2),
      colors = scales::brewer_pal(pal = "BrBG")(10),
      legend_direction = "horizontal",
      font_size = 2,
      width = 0.5,
      expand_size.x = 0.3,
      expand_size.y = 0.2,
      expand.x = 0.1,
      expand.y = 1,
      spacing_scaling = 2,
      text.hjust = 0.5,
      font.family = "sans",
      neat.labels = TRUE
    ) + 
    annotate(
      "text", 
      x = 1.8, 
      y = 0, 
      label =  "r", 
      size = 4,
      fontface = "bold"
    ) + 
    theme(plot.margin = unit(c(0,0, 0, 5), units = "mm"))
  
  return(list(
    eof_map = eof_map, 
    eof_timeseries = eof_timeseries, 
    cbar.legend = cbar.legend, 
    cbar.legend.horizontal = cbar.legend.horizontal
  ))
}


#' Helper to build a titled multi-EOF section for a single temperature layer -----------------
build_layer_eof_panel <- function(eof_plot_list, layer_title) {
  
  n_rows <- length(eof_plot_list)
  
  row_panels <- lapply(eof_plot_list, function(p) {
    cowplot::plot_grid(
      p$eof_map + theme(legend.position = "none"),
      p$eof_timeseries,
      ncol = 2
    )
  })
  
  body_panel <- cowplot::plot_grid(
    plotlist = row_panels,
    nrow = n_rows,
    align = "h"
  )
  
  title_grob <- cowplot::ggdraw() +
    cowplot::draw_label(
      layer_title,
      fontface = "bold",
      size = 10,
      x = 0.5,
      hjust = 0.5
    )
  
  cowplot::plot_grid(
    title_grob,
    body_panel,
    ncol = 1,
    rel_heights = c(0.45, 5 * n_rows)
  )
}


# ==============================================================================
# 1. GOA Bottom Temperature (BT) & Surface Temperature (SST)
# ==============================================================================
goa_bt <- terra::unwrap(readRDS(file = here::here("output", "GOA_bt.rds")))
goa_bt <- goa_bt[[!(names(goa_bt) == "2001")]]

goa_bt_eof <- run_eof_cellwise(
  x = goa_bt,
  selected_eof = 2
)

goa_bt_eof1_plot <- plot_eof(
  eof_obj = goa_bt_eof,  
  region = "goa",
  which_eof = 1,
  years = as.numeric(names(goa_bt)),
  normalize_eof = TRUE
)

goa_bt_eof2_plot <- plot_eof(
  eof_obj = goa_bt_eof,  
  region = "goa",
  which_eof = 2,
  years = as.numeric(names(goa_bt)),
  normalize_eof = TRUE
)

goa_sst <- terra::unwrap(readRDS(file = here::here("output", "GOA_sst.rds")))
goa_sst <- goa_sst[[!(names(goa_sst) == "2001")]]

goa_sst_eof <- run_eof_cellwise(
  x = goa_sst,
  selected_eof = 2
)

goa_sst_eof1_plot <- plot_eof(
  eof_obj = goa_sst_eof,  
  region = "goa",
  which_eof = 1,
  years = as.numeric(names(goa_sst)),
  normalize_eof = TRUE
)

goa_sst_eof2_plot <- plot_eof(
  eof_obj = goa_sst_eof,  
  region = "goa",
  which_eof = 2,
  years = as.numeric(names(goa_sst)),
  normalize_eof = TRUE
)

# Stack GOA BT (2 EOFs) and SST (2 EOFs) vertically at 169 mm width
p_goa_bt_panel <- build_layer_eof_panel(
  eof_plot_list = list(goa_bt_eof1_plot, goa_bt_eof2_plot),
  layer_title = "Bottom Temperature"
)

p_goa_sst_panel <- build_layer_eof_panel(
  eof_plot_list = list(goa_sst_eof1_plot, goa_sst_eof2_plot),
  layer_title = "Sea Surface Temperature"
)

p_goa_eof_combined <- cowplot::plot_grid(
  p_goa_bt_panel,
  p_goa_sst_panel,
  cowplot::plot_grid(goa_bt_eof1_plot$cbar.legend.horizontal, NULL, ncol = 2, rel_widths = c(2.2, 2)),
  ncol = 1,
  rel_heights = c(10.45, 10.45, 2)
)

png(here::here("plots", "GOA", "EOF_BT_SST_GOA.png"), width = 169, height = 135, res = 300, units = "mm")
print(p_goa_eof_combined)
dev.off()

p_goa_eof_scree <- cowplot::plot_grid(
  goa_bt_eof$scree_plot,
  goa_sst_eof$scree_plot,
  nrow = 2,
  labels = c("A", "B")
)

png(here::here("plots", "GOA", "GOA_EOF_screeplots.png"), width = 120, height = 120, res = 600, units = "mm")
print(p_goa_eof_scree)
dev.off()


# ==============================================================================
# 2. AI Bottom Temperature (BT) & Surface Temperature (SST)
# ==============================================================================
ai_bt <- terra::unwrap(readRDS(file = here::here("output", "AI_bt.rds")))

ai_bt_eof <- run_eof_cellwise(
  x = ai_bt,
  selected_eof = 2
)

ai_bt_eof1_plot <- plot_eof(
  eof_obj = ai_bt_eof,  
  region = "ai",
  which_eof = 1,
  years = as.numeric(names(ai_bt)),
  normalize_eof = TRUE
)

ai_bt_eof2_plot <- plot_eof(
  eof_obj = ai_bt_eof,  
  region = "ai",
  which_eof = 2,
  years = as.numeric(names(ai_bt)),
  normalize_eof = TRUE
)

ai_sst <- terra::unwrap(readRDS(file = here::here("output", "AI_sst.rds")))

ai_sst_eof <- run_eof_cellwise(
  x = ai_sst,
  selected_eof = 2
)

ai_sst_eof1_plot <- plot_eof(
  eof_obj = ai_sst_eof,  
  region = "ai",
  which_eof = 1,
  years = as.numeric(names(ai_sst)),
  normalize_eof = TRUE
)

ai_sst_eof2_plot <- plot_eof(
  eof_obj = ai_sst_eof,  
  region = "ai",
  which_eof = 2,
  years = as.numeric(names(ai_sst)),
  normalize_eof = TRUE
)

# ai_sst_eof3_plot <- plot_eof(
#   eof_obj = ai_sst_eof,
#   region = "ai",
#   which_eof = 3,
#   years = as.numeric(names(ai_sst)),
#   normalize_eof = TRUE
# )

# Stack EOF plots
p_ai_bt_panel <- build_layer_eof_panel(
  eof_plot_list = list(ai_bt_eof1_plot, ai_bt_eof2_plot),
  layer_title = "Bottom Temperature"
)

p_ai_sst_panel <- build_layer_eof_panel(
  eof_plot_list = list(ai_sst_eof1_plot, ai_sst_eof2_plot),
  layer_title = "Surface Temperature"
)

p_ai_eof_combined <- cowplot::plot_grid(
  p_ai_bt_panel,
  p_ai_sst_panel,
  cowplot::plot_grid(ai_bt_eof1_plot$cbar.legend.horizontal, NULL, ncol = 2, rel_widths = c(2.2, 2)),
  ncol = 1,
  rel_heights = c(10.45, 10.45, 2)
)

png(here::here("plots", "AI", "EOF_BT_SST_AI.png"), width = 169, height = 169, res = 300, units = "mm")
print(p_ai_eof_combined)
dev.off()

p_ai_eof_scree <- cowplot::plot_grid(
  ai_bt_eof$scree_plot,
  ai_sst_eof$scree_plot,
  nrow = 2,
  labels = c("A", "B")
)

png(here::here("plots", "AI", "AI_EOF_screeplots.png"), width = 120, height = 120, res = 600, units = "mm")
print(p_ai_eof_scree)
dev.off()
