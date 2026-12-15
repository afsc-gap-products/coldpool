# Empirical orthogonal functions on temperature grids

# Temperature EOF
library(coldpool)
library(cowplot)
library(akgfmaps)
library(ggplot2)
library(dplyr)
library(tidyr)

run_eof_cellwise <- function(x, selected_eof = NULL, n_eff = NULL, method = c("zscore", "mean_detrend")) {
  
  method <- match.arg(method)
  n_years <- dim(x)[3]
  
  dat_wide <- t(as.matrix(x))
  
  eof_coords <- terra::crds(x, na.rm = FALSE)
  
  # Remove NA
  dat_cols <- which(!is.na(dat_wide[1, ]))
  dat_wide <- dat_wide[, dat_cols]
  eof_coords <- eof_coords[dat_cols, 1:2]
  
  # Spatial cell-wise anomalies
  spat_mean <- apply(dat_wide, 2, mean, na.rm = TRUE) # mean for each pixel
  Zspat_detrend <- sweep(dat_wide, 2, spat_mean, "-") # subtract mean from observed
  
  if (method == "zscore") {
    spat_sd   <- apply(dat_wide, 2, sd, na.rm = TRUE) # sd for each pixel
    Zspat_std <- sweep(Zspat_detrend, 2, spat_sd, "/") # divide by SD to obtain Z-score
    # Z-score anomalies
    Zt <- Zspat_std * (1 / sqrt(n_years - 1)) # scale by degrees of freedom
  } else if (method == "mean_detrend") {
    # Raw anomalies
    Zt <- Zspat_detrend * (1 / sqrt(n_years - 1)) # scale by degrees of freedom
  }
  
  # Singular value decomposition
  E <- svd(Zt)
  
  # V matrix: EOFs in space-wide format
  colnames(E$v) <- paste0("EOF", 1:nrow(dat_wide))
  
  # Normalized EOFs over space
  EOFs <- cbind(eof_coords, E$v) 
  
  # U matrix: Principal components time series
  TS <- data.frame(E$u) |>
    dplyr::mutate(t = 1:nrow(E$u)) |>
    tidyr::gather(EOF, PC, -t)
  
  # Normalize PC time series
  TS$nPC <- TS$PC * sqrt(n_years - 1)
  
  # Eigenvalues and variance explained by EOF
  # Note: Zt is already scaled by 1 / sqrt(n_years - 1), so eigenvalues = d^2
  eigenvalues <- E$d^2
  var_expl <- eigenvalues / sum(eigenvalues)
  
  # North et al. (1982) rule of thumb: sampling error and adjacent-mode overlap
  n_dof <- if (is.null(n_eff)) n_years else n_eff
  n_modes <- length(eigenvalues)
  sampling_error <- eigenvalues * sqrt(2 / n_dof)
  ci_lower <- eigenvalues - sampling_error
  ci_upper <- eigenvalues + sampling_error
  
  # Adjacent modes k and k+1 overlap when (lambda_k - d_lambda_k) <= (lambda_{k+1} + d_lambda_{k+1})
  pair_overlap <- if (n_modes > 1) {
    ci_lower[-n_modes] <= ci_upper[-1]
  } else {
    logical(0)
  }
  
  overlap_next <- c(pair_overlap, NA)
  overlap_prev <- c(NA, pair_overlap)
  
  north_test <- data.frame(
    EOF = seq_len(n_modes),
    eigenvalue = eigenvalues,
    sampling_error = sampling_error,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    var_expl_pct = var_expl * 100,
    var_expl_err_pct = var_expl * 100 * sqrt(2 / n_dof),
    overlap_prev = overlap_prev,
    overlap_next = overlap_next,
    distinct_from_next = !overlap_next,
    is_distinct = !(dplyr::coalesce(overlap_prev, FALSE) | dplyr::coalesce(overlap_next, FALSE))
  )
  
  # Build scree plot with North et al. (1982) error bars
  scree_df <- north_test |>
    dplyr::filter(EOF <= 15) |>
    dplyr::mutate(
      ymin = pmax(0, var_expl_pct - var_expl_err_pct),
      ymax = var_expl_pct + var_expl_err_pct
    )
  
  scree_plot <- ggplot(scree_df, aes(x = EOF, y = var_expl_pct)) +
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
    geom_errorbar(
      aes(ymin = ymin, ymax = ymax),
      width = 0.25,
      linewidth = 0.4,
      color = "grey40"
    ) +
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
  
  return(list(
    method = method,
    time_series = TS, 
    EOFs = EOFs, 
    EOF_var_expl = var_expl,
    eigenvalues = eigenvalues,
    north_test = north_test,
    svd = E, 
    dat = dat_wide,
    scree_plot = scree_plot
  ))
}

# Version-safe legend extractor (works with ggplot2 < 3.5 and >= 3.5)
extract_legend <- function(p, position = c("bottom", "right")) {
  position <- match.arg(position)
  g <- ggplot2::ggplotGrob(p)
  idx <- which(g$layout$name == paste0("guide-box-", position))
  if (length(idx) == 0) {
    idx <- which(g$layout$name == "guide-box")
  }
  if (length(idx) == 0) return(NULL)
  g$grobs[[idx[1]]]
}


#' Function to plot empirical orthogonal function maps and time series -----------------------------
plot_eof <- function(
    eof_obj,
    which_eof = 1,
    map_type = c("correlation", "norm_anomaly", "anomaly"),
    region,
    years,
    alpha = 0.05,
    breaks = seq(-1, 1, 0.2),
    cont_limit = NULL,
    show_sig = TRUE,
    palette = "BrBG"
) {
  
  map_type <- match.arg(map_type)
  is_continuous <- map_type != "correlation"
  akgfmaps_list <- akgfmaps::get_base_layers(select.region = region, set.crs = "EPSG:3338")
  
  timeseries_df <- eof_obj$time_series
  eof_mat <- eof_obj$dat
  pc_vec <- timeseries_df$PC[timeseries_df$EOF == paste0("X", which_eof)]
  
  eof_cor <- numeric(ncol(eof_mat))
  eof_pval <- numeric(ncol(eof_mat))
  
  for (ii in seq_len(ncol(eof_mat))) {
    ct <- cor.test(pc_vec, eof_mat[, ii], method = "pearson")
    eof_cor[ii] <- ct$estimate
    eof_pval[ii] <- ct$p.value
  }
  
  # Spatial loading per +1 SD of normalized PC: d_k * v_k
  # (°C for method = "mean_detrend"; Z-score / SD for method = "zscore")
  eof_anom <- eof_obj$svd$v[, which_eof] * eof_obj$svd$d[which_eof]
  eof_norm_anom <- eof_anom / max(abs(eof_anom), na.rm = TRUE)
  
  spatial_val <- switch(
    map_type,
    correlation = eof_cor,
    norm_anomaly = eof_norm_anom,
    anomaly = eof_anom
  )
  
  anom_label <- if (!is.null(eof_obj$method) && eof_obj$method == "mean_detrend") {
    "Anomaly\n(°C)"
  } else {
    "Anomaly\n(SD)"
  }
  
  legend_label <- switch(
    map_type,
    correlation = "r",
    norm_anomaly = "Norm.\nanomaly",
    anomaly = anom_label
  )
  
  sel_spatial <- data.frame(
    x = eof_obj$EOFs[, "x"], 
    y = eof_obj$EOFs[, "y"], 
    value = spatial_val,
    sig_pos = eof_pval < alpha
  )
  
  # Convert significant cells into dissolved sf polygons for outlining
  sig_poly_layer <- NULL
  if (show_sig && any(sel_spatial$sig_pos, na.rm = TRUE)) {
    sig_rast <- terra::rast(
      sel_spatial[, c("x", "y", "sig_pos")], 
      type = "xyz", 
      crs = "EPSG:3338"
    )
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
  
  # Build fill layer and scale
  if (is_continuous) {
    max_abs <- if (!is.null(cont_limit)) {
      cont_limit
    } else if (map_type == "norm_anomaly") {
      1
    } else {
      max(abs(spatial_val), na.rm = TRUE)
    }
    cont_limits <- c(-max_abs, max_abs)
    
    tile_layer <- geom_tile(
      data = sel_spatial,
      aes(x = x, y = y, fill = value)
    )
    fill_scale <- scale_fill_distiller(
      palette = palette,
      direction = 1,
      limits = cont_limits,
      name = legend_label
    )
  } else {
    n_colors <- length(breaks) - 1
    pal_colors <- scales::brewer_pal(pal = palette)(n_colors)
    
    tile_layer <- geom_tile(
      data = sel_spatial,
      aes(x = x, y = y, fill = cut(value, breaks = breaks, include.lowest = TRUE))
    )
    fill_scale <- scale_fill_manual(values = pal_colors, drop = FALSE)
  }
  
  eof_map <- 
    ggplot() + 
    tile_layer +
    sig_poly_layer +
    geom_sf(data = akgfmaps_list$akland, fill = "grey50", color = NA) +
    geom_sf(
      data = sf::st_graticule(lat = seq(50, 64, 2), lon = seq(-180, -140, 5), margin = 1e-5),
      color = alpha("grey70", 0.3),
      linewidth = rel(0.3)
    ) +
    eof_label_layer +
    fill_scale +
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
  
  # Make legends
  if (is_continuous) {
    p_leg_vert <- eof_map +
      guides(
        fill = guide_colorbar(
          direction = "vertical",
          title.position = "top",
          barwidth = unit(3, "mm"),
          barheight = unit(30, "mm"),
          frame.colour = "black",
          ticks.colour = "black"
        )
      ) +
      theme(
        legend.position = "right",
        legend.title = element_text(size = 8, face = "bold", hjust = 0.5),
        legend.text = element_text(size = 7)
      )
    
    p_leg_horiz <- eof_map +
      guides(
        fill = guide_colorbar(
          direction = "horizontal",
          title.position = "right",
          title.vjust = 0.5,
          barwidth = unit(50, "mm"),
          barheight = unit(3, "mm"),
          frame.colour = "black",
          ticks.colour = "black"
        )
      ) +
      theme(
        legend.position = "bottom",
        legend.title = element_text(size = 7.5, face = "bold", lineheight = 0.85),
        legend.text = element_text(size = 7),
        legend.box.margin = margin(0, 0, 0, 0),
        legend.margin = margin(0, 0, 0, 5, unit = "mm")
      )
    
    cbar.legend <- extract_legend(p_leg_vert, position = "right")
    cbar.legend.horizontal <- extract_legend(p_leg_horiz, position = "bottom")
  } else {
    cbar.legend <-
      coldpool::legend_discrete_cbar(
        breaks = breaks,
        colors = pal_colors,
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
        breaks = breaks,
        colors = pal_colors,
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
        label = legend_label, 
        size = 4,
        fontface = "bold"
      ) + 
      theme(plot.margin = unit(c(0, 0, 0, 5), units = "mm"))
  }
  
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


#' Run EOF analysis and save all figure types for a region and method -----------------------
run_region_eof_plots <- function(
    bt_rast,
    sst_rast,
    region,
    bt_eofs = 1,
    sst_eofs = 1,
    method = c("zscore", "mean_detrend"),
    height_mm = 90,
    rel_heights = c(10.45, 10.45, 2),
    palette = "BrBG"
) {
  method <- match.arg(method)
  method_tag <- if (method == "zscore") "zscore" else "cov"
  reg_upper <- toupper(region)
  out_dir <- here::here("plots", reg_upper)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  bt_eof  <- run_eof_cellwise(x = bt_rast,  selected_eof = max(bt_eofs),  method = method)
  sst_eof <- run_eof_cellwise(x = sst_rast, selected_eof = max(sst_eofs), method = method)
  
  bt_years  <- as.numeric(names(bt_rast))
  sst_years <- as.numeric(names(sst_rast))
  
  # Shared symmetric limit across all BT and SST panels for raw anomaly maps
  shared_anom_limit <- max(
    sapply(bt_eofs,  function(k) max(abs(bt_eof$svd$v[, k]  * bt_eof$svd$d[k]),  na.rm = TRUE)),
    sapply(sst_eofs, function(k) max(abs(sst_eof$svd$v[, k] * sst_eof$svd$d[k]), na.rm = TRUE))
  )
  
  map_configs <- list(
    correlation  = list(suffix = "",           show_sig = FALSE, cont_limit = NULL),
    norm_anomaly = list(suffix = "_norm_anom", show_sig = FALSE, cont_limit = 1),
    anomaly      = list(suffix = "_raw_anom",  show_sig = FALSE, cont_limit = shared_anom_limit)
  )
  
  for (mtype in names(map_configs)) {
    cfg <- map_configs[[mtype]]
    
    bt_plots <- lapply(bt_eofs, function(k) {
      plot_eof(
        eof_obj = bt_eof, 
        region = tolower(region), 
        which_eof = k,
        years = bt_years, 
        map_type = mtype,
        cont_limit = cfg$cont_limit, 
        show_sig = cfg$show_sig,
        palette = palette
      )
    })
    
    sst_plots <- lapply(sst_eofs, function(k) {
      plot_eof(
        eof_obj = sst_eof, 
        region = tolower(region), 
        which_eof = k,
        years = sst_years, 
        map_type = mtype,
        cont_limit = cfg$cont_limit, show_sig = cfg$show_sig,
        palette = palette
      )
    })
    
    p_bt_panel  <- build_layer_eof_panel(bt_plots,  "Bottom Temperature")
    p_sst_panel <- build_layer_eof_panel(sst_plots, "Sea Surface Temperature")
    
    p_combined <- cowplot::plot_grid(
      p_bt_panel,
      p_sst_panel,
      cowplot::plot_grid(bt_plots[[1]]$cbar.legend.horizontal, NULL, ncol = 2, rel_widths = c(2.2, 2)),
      ncol = 1,
      rel_heights = rel_heights
    )
    
    out_file <- file.path(out_dir, paste0("EOF_BT_SST_", reg_upper, "_", method_tag, cfg$suffix, ".png"))
    png(out_file, width = 169, height = height_mm, res = 300, units = "mm")
    print(p_combined)
    dev.off()
  }
  
  # Save scree plots
  p_scree <- cowplot::plot_grid(
    bt_eof$scree_plot,
    sst_eof$scree_plot,
    nrow = 2,
    labels = c("A", "B")
  )
  
  png(file.path(out_dir, paste0(reg_upper, "_EOF_screeplots_", method_tag, ".png")),
      width = 120, height = 120, res = 600, units = "mm")
  print(p_scree)
  dev.off()
  
  return(list(bt_eof = bt_eof, sst_eof = sst_eof))
}


# ==============================================================================
# Load Rasters & Run Both Z-Score (Correlation) and Mean-Detrended (Covariance) EOFs
# ==============================================================================

# GOA ----
goa_bt  <- terra::unwrap(readRDS(here::here("output", "GOA_bt.rds")))
goa_bt  <- goa_bt[[!(names(goa_bt) == "2001")]]
goa_sst <- terra::unwrap(readRDS(here::here("output", "GOA_sst.rds")))
goa_sst <- goa_sst[[!(names(goa_sst) == "2001")]]

goa_zscore <- run_region_eof_plots(
  bt_rast = goa_bt, 
  sst_rast = goa_sst, 
  region = "GOA",
  bt_eofs = 1, 
  sst_eofs = 1, 
  method = "zscore",
  height_mm = 90, 
  rel_heights = c(10.45, 10.45, 2)
)

goa_cov <- run_region_eof_plots(
  bt_rast = goa_bt, 
  sst_rast = goa_sst, 
  region = "GOA",
  bt_eofs = 1, 
  sst_eofs = 1, 
  method = "mean_detrend",
  height_mm = 90, 
  rel_heights = c(10.45, 10.45, 2)
)

# AI ----
ai_bt  <- terra::unwrap(readRDS(here::here("output", "AI_bt.rds")))
ai_sst <- terra::unwrap(readRDS(here::here("output", "AI_sst.rds")))

ai_zscore <- run_region_eof_plots(
  bt_rast = ai_bt, 
  sst_rast = ai_sst, 
  region = "AI",
  bt_eofs = c(1, 2),
  sst_eofs = 1,
  method = "zscore",
  height_mm = 120, 
  rel_heights = c(10, 5.25, 2)
)

ai_cov <- run_region_eof_plots(
  bt_rast = ai_bt, 
  sst_rast = ai_sst, 
  region = "AI",
  bt_eofs = c(1, 2), 
  sst_eofs = 1,
  method = "mean_detrend",
  height_mm = 120, 
  rel_heights = c(10, 5.25, 2)
)

# ==============================================================================
# Quick Diagnostic: Compare North's Rule & PC Correlations (Z-Score vs. Covariance)
# ==============================================================================
compare_pc <- function(eof_z, eof_c, k = 1) {
  pc_z <- eof_z$time_series$nPC[eof_z$time_series$EOF == paste0("X", k)]
  pc_c <- eof_c$time_series$nPC[eof_c$time_series$EOF == paste0("X", k)]
  abs(cor(pc_z, pc_c)) # abs() accounts for arbitrary EOF sign flips
}

cat("GOA BT  PC1 |r| (zscore vs cov):", round(compare_pc(goa_zscore$bt_eof,  goa_cov$bt_eof,  1), 3), "\n")
cat("GOA SST PC1 |r| (zscore vs cov):", round(compare_pc(goa_zscore$sst_eof, goa_cov$sst_eof, 1), 3), "\n")
cat("AI  BT  PC1 |r| (zscore vs cov):", round(compare_pc(ai_zscore$bt_eof,   ai_cov$bt_eof,   1), 3), "\n")
cat("AI  BT  PC2 |r| (zscore vs cov):", round(compare_pc(ai_zscore$bt_eof,   ai_cov$bt_eof,   2), 3), "\n")
cat("AI  SST PC1 |r| (zscore vs cov):", round(compare_pc(ai_zscore$sst_eof,  ai_cov$sst_eof,  1), 3), "\n")

# Inspect North et al. (1982) separability tables for covariance-matrix EOFs
print(head(goa_cov$bt_eof$north_test, 5))
print(head(goa_cov$sst_eof$north_test, 5))
print(head(ai_cov$bt_eof$north_test, 5))
print(head(ai_cov$sst_eof$north_test, 5))