library(coldpool)
library(akgfmaps)
library(ggdendro)
library(ggplot2)
library(cowplot)
library(terra)
library(tidyterra)
library(dplyr)
library(tidyr)
library(sf)
library(stars)
library(viridis)
library(ragg)

# ==============================================================================
# Helper functions: cluster ordering, palettes, labels, and raster -> sf polygons
# ==============================================================================
order_clusters_by_temp <- function(rast_stack, clust_groups) {
  yr_means <- terra::global(rast_stack, "mean", na.rm = TRUE)$mean
  names(yr_means) <- names(rast_stack)
  
  clust_means <- tapply(yr_means[names(clust_groups)], clust_groups, mean, na.rm = TRUE)
  
  # Sort descending by mean temperature
  ordered_old_ids <- names(sort(clust_means, decreasing = TRUE))
  
  new_groups <- match(as.character(clust_groups), ordered_old_ids)
  names(new_groups) <- names(clust_groups)
  
  return(new_groups)
}

get_cluster_temp_palette <- function(rast_stack, clust_groups) {
  yr_means <- terra::global(rast_stack, "mean", na.rm = TRUE)$mean
  names(yr_means) <- names(rast_stack)
  
  clust_means <- tapply(yr_means[names(clust_groups)], clust_groups, mean, na.rm = TRUE)
  
  ordered_clusters <- names(sort(clust_means))
  n <- length(ordered_clusters)
  
  if (n == 1) {
    pal <- "grey"
  } else if (n == 2) {
    pal <- c("blue", "red")
  } else if (n == 3) {
    pal <- c("blue", "grey", "red")
  } else {
    pal <- grDevices::colorRampPalette(c("blue", "grey", "red"))(n)
  }
  
  names(pal) <- ordered_clusters
  return(pal[as.character(sort(unique(clust_groups)))])
}

format_break_labels <- function(breaks) {
  lows <- breaks[-length(breaks)]
  highs <- breaks[-1]
  
  mapply(function(lo, hi) {
    if (is.infinite(lo) && lo < 0) {
      paste0("\u2264", hi)
    } else if (is.infinite(hi) && hi > 0) {
      paste0(">", lo)
    } else {
      paste0(lo, "-", hi)
    }
  }, lows, highs, USE.NAMES = FALSE)
}

rast_to_binned_sf <- function(rast_stack, breaks, labels, target_crs = 3338) {
  rcl <- cbind(
    from = breaks[-length(breaks)],
    to = breaks[-1],
    becomes = seq_along(labels)
  )
  
  yr_names <- names(rast_stack)
  
  poly_list <- lapply(yr_names, function(nm) {
    r_bin <- terra::classify(rast_stack[[nm]], rcl = rcl, right = TRUE)
    p <- terra::as.polygons(r_bin, dissolve = TRUE, values = TRUE, na.rm = TRUE) |>
      sf::st_as_sf()
    
    if (nrow(p) == 0) return(NULL)
    
    names(p)[1] <- "bin_id"
    p$val_bin <- factor(labels[p$bin_id], levels = labels)
    p$year <- nm
    p <- p[, c("year", "val_bin")]
    
    if (is.na(sf::st_crs(p))) {
      sf::st_crs(p) <- target_crs
    } else if (sf::st_crs(p) != sf::st_crs(target_crs)) {
      p <- sf::st_transform(p, target_crs)
    }
    
    p
  })
  
  poly_sf <- dplyr::bind_rows(poly_list)
  poly_sf$year <- factor(poly_sf$year, levels = yr_names)
  
  return(poly_sf)
}

# ==============================================================================
# Build scree plot from hierarchical clustering object
# ==============================================================================
make_scree_plot <- function(clust_obj, n_clust) {
  clust_heights <- data.frame(
    n_clust = seq_along(clust_obj$clust$height),
    height = sort(clust_obj$clust$height, decreasing = TRUE)
  )
  
  ggplot(clust_heights, aes(x = n_clust, y = height)) +
    geom_line(color = "grey30", linewidth = 0.5) +
    geom_point(color = "grey20", size = 1.8) +
    geom_vline(
      xintercept = n_clust,
      linetype = "dashed",
      color = "firebrick",
      linewidth = 0.45
    ) +
    geom_point(
      data = clust_heights[clust_heights$n_clust == n_clust, ],
      color = "firebrick",
      size = 2.6
    ) +
    scale_x_continuous(breaks = scales::pretty_breaks(n = 6)) +
    labs(
      x = "Number of Clusters (k)",
      y = "Merge Height"
    ) +
    theme_minimal() +
    theme(
      panel.grid.minor = element_blank(),
      axis.title = element_text(size = 9, face = "bold"),
      axis.text = element_text(size = 8),
      plot.margin = unit(c(14, 10, 6, 10), "pt")
    )
}

# ==============================================================================
# Build polygon thumbnail maps for dendrogram
# ==============================================================================
make_branch_thumbnail <- function(
    poly_sf,
    map_layers,
    palette_colors,
    clust_label,
    clust_color,
    badge_pos = c("topright", "topleft")
) {
  badge_pos <- match.arg(badge_pos)
  is_left <- badge_pos == "topleft"
  
  ggplot() +
    geom_sf(data = poly_sf, aes(fill = val_bin), color = NA) +
    geom_sf(data = map_layers$akland, color = NA, fill = "grey40") +
    scale_fill_manual(
      values = palette_colors,
      drop = FALSE,
      na.translate = FALSE
    ) +
    coord_sf(
      xlim = map_layers$plot.boundary$x,
      ylim = map_layers$plot.boundary$y,
      expand = FALSE
    ) +
    # Cluster badge in top-left (GOA) or top-right (AI) of thumbnail
    annotate(
      "label",
      x = if (is_left) -Inf else Inf,
      y = Inf,
      label = paste0("C", clust_label),
      hjust = if (is_left) -0.05 else 1.05,
      vjust = 1.15,
      size = 2.0,
      fontface = "bold",
      fill = alpha(clust_color, 0.90),
      color = "white",
      label.padding = unit(0.1, "lines"),
      label.size = 0
    ) +
    theme_void() +
    theme(
      legend.position = "none",
      panel.border = element_rect(color = clust_color, fill = NA, linewidth = 0.6),
      plot.margin = unit(c(0, 0, 0, 0), "pt")
    )
}

# ==============================================================================
# Horizontal dendrogram with polygon thumbnails
# ==============================================================================
make_dendro_with_maps <- function(
    x,
    map_layers,
    n_clust,
    is_anomaly = FALSE,
    raw_breaks,
    legend_title,
    dist_method = "euclidean",
    hclust_method = "ward.D2",
    map_width_ratio = 0.25, # Fraction of total horizontal span allocated to maps
    badge_pos = "topright"
) {
  # Run hierarchical clustering
  clust_obj <- coldpool::cluster_spatraster(x, hclust = hclust_method, dist_method = dist_method)
  
  p_scree <- make_scree_plot(clust_obj, n_clust = n_clust)
  
  clust_heights <- data.frame(
    n_clust = seq_along(clust_obj$clust$height),
    height = sort(clust_obj$clust$height, decreasing = TRUE)
  )
  
  clust_groups <- cutree(clust_obj$clust, k = n_clust)
  clust_groups <- order_clusters_by_temp(x, clust_groups)
  cut_height <- mean(clust_heights$height[(n_clust - 1):n_clust])
  
  ddata <- ggdendro::dendro_data(clust_obj$clust)
  ddata$labels$group <- factor(
    clust_groups[match(ddata$labels$label, names(clust_groups))],
    levels = seq_len(n_clust)
  )
  
  # Prepare raster stack to plot raw vs. z-score
  if (is_anomaly) {
    rast_plot <- (x - terra::mean(x, na.rm = TRUE)) / terra::stdev(x, na.rm = TRUE)
    breaks <- c(-Inf, -2, -1, 1, 2, Inf)
    pal_colors <- c("#2C7BB6", "#ABD9E9", "#FFFFBF", "#FDAE61", "#D7191C")
    cbar_labels <- c("\u2264-2", ">-2 to -1", ">-1 to 1", ">1 to 2", ">2")
  } else {
    rast_plot <- x
    breaks <- raw_breaks
    pal_colors <- viridis::viridis_pal(option = "H")(length(breaks) - 1)
    cbar_labels <- format_break_labels(breaks)
  }
  
  named_pal <- setNames(pal_colors, cbar_labels)
  
  # Convert entire raster stack to binned sf polygons once
  poly_all_sf <- rast_to_binned_sf(
    rast_stack = rast_plot,
    breaks = breaks,
    labels = cbar_labels,
    target_crs = 3338
  )
  
  # Cluster badge colors ranked by cluster mean temperature
  clust_pal <- get_cluster_temp_palette(x, clust_groups)
  
  # Calculate horizontal geometry
  max_h <- max(ggdendro::segment(ddata)$yend)
  total_span <- max_h / (1 - map_width_ratio)
  map_width <- total_span * map_width_ratio
  label_buffer <- max_h * 0.22
  x_left <- -(map_width + label_buffer)
  
  # Base dendrogram plot
  p_dendro <- ggplot() +
    geom_segment(
      data = ggdendro::segment(ddata),
      aes(x = y, y = x, xend = yend, yend = xend),
      linewidth = 0.45,
      color = "grey25"
    ) +
    geom_vline(
      xintercept = cut_height,
      linetype = "dashed",
      color = "firebrick",
      linewidth = 0.45
    ) +
    geom_text(
      data = ddata$labels,
      aes(
        x = -label_buffer * 0.08,
        y = x,
        label = paste0(label, " (C", group, ")"),
        color = group
      ),
      hjust = 1,
      size = 2.7,
      fontface = "bold"
    ) +
    scale_color_manual(values = clust_pal, guide = "none") +
    scale_x_continuous(
      limits = c(x_left, max_h * 1.05),
      breaks = scales::pretty_breaks(n = 5)(c(0, max_h)),
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      limits = c(0.4, nrow(ddata$labels) + 0.6),
      expand = c(0, 0)
    ) +
    labs(x = "Height") +
    theme_minimal() +
    theme(
      axis.title.y = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = unit(c(5, 8, 5, 5), "pt")
    )
  
  # Add polygon map thumbnail to terminal node
  for (i in seq_len(nrow(ddata$labels))) {
    yr_name <- as.character(ddata$labels$label[i])
    grp_id <- as.character(ddata$labels$group[i])
    y_pos <- ddata$labels$x[i]
    
    thumb <- make_branch_thumbnail(
      poly_sf = poly_all_sf[poly_all_sf$year == yr_name, ],
      map_layers = map_layers,
      palette_colors = named_pal,
      clust_label = grp_id,
      clust_color = clust_pal[grp_id],
      badge_pos = badge_pos
    )
    
    p_dendro <- p_dendro +
      annotation_custom(
        grob = ggplotGrob(thumb),
        xmin = x_left,
        xmax = -label_buffer,
        ymin = y_pos - 0.46,
        ymax = y_pos + 0.46
      )
  }
  
  # Build legend
  legend_df <- data.frame(
    bin = factor(cbar_labels, levels = cbar_labels),
    x = seq_along(cbar_labels),
    y = 1
  )
  
  p_leg <- cowplot::get_legend(
    ggplot(legend_df, aes(x = x, y = y, fill = bin)) +
      geom_tile() +
      scale_fill_manual(
        name = legend_title,
        values = named_pal
      ) +
      guides(
        fill = guide_legend(
          title.position = "top",
          title.hjust = 0.5,
          label.position = "bottom",
          nrow = 1
        )
      ) +
      theme_minimal() +
      theme(
        legend.direction = "horizontal",
        legend.box = "vertical",
        legend.title = element_text(size = 8.5, face = "bold", margin = margin(b = 2)),
        legend.text = element_text(size = 7),
        legend.key.width = unit(0.65, "cm"),
        legend.key.height = unit(0.32, "cm"),
        legend.spacing.x = unit(2, "pt"),
        legend.margin = margin(0, 2, 2, 2)
      )
  )
  
  p_combined <- cowplot::plot_grid(
    p_dendro,
    p_leg,
    ncol = 1,
    rel_heights = c(0.90, 0.10)
  )
  
  return(list(
    plot = p_combined,
    scree = p_scree
  ))
}

# ==============================================================================
# Faceted Annual Maps with Top-Left Year Labels & Top-Right Cluster Labels
# ==============================================================================
make_faceted_cluster_maps <- function(
    x,
    map_layers,
    n_clust,
    is_anomaly = FALSE,
    raw_breaks,
    legend_title,
    dist_method = "euclidean",
    hclust_method = "ward.D2",
    ncol_facets = 3,
    anom_outline_color = "grey10",
    anom_outline_lwd = 0.05, # ~0.11 pt (~0.038 mm); narrowest reliable hairline on PDF
    buffer_top_left_m = 0
) {
  # Cluster assignments
  clust_obj <- coldpool::cluster_spatraster(x, hclust = hclust_method, dist_method = dist_method)
  
  p_scree <- make_scree_plot(clust_obj, n_clust = n_clust)
  
  clust_groups <- cutree(clust_obj$clust, k = n_clust)
  clust_groups <- order_clusters_by_temp(x, clust_groups)
  
  label_df <- data.frame(
    year = names(clust_groups),
    cluster = factor(clust_groups, levels = seq_len(n_clust)),
    badge = paste0("C", clust_groups)
  )
  
  # Cluster colors ranked by cluster mean temperature
  clust_pal <- get_cluster_temp_palette(x, clust_groups)
  
  # Raw vs. Z-Score Anomaly
  if (is_anomaly) {
    rast_plot <- (x - terra::mean(x, na.rm = TRUE)) / terra::stdev(x, na.rm = TRUE)
    breaks <- c(-Inf, -2, -1, 1, 2, Inf)
    pal_colors <- c("#2C7BB6", "#ABD9E9", "#FFFFBF", "#FDAE61", "#D7191C")
    cbar_labels <- c("\u2264-2", ">-2 to -1", ">-1 to 1", ">1 to 2", ">2")
  } else {
    rast_plot <- x
    breaks <- raw_breaks
    pal_colors <- viridis::viridis_pal(option = "H")(length(breaks) - 1)
    cbar_labels <- format_break_labels(breaks)
  }
  
  # Convert raster stack to binned polygon sf
  poly_sf <- rast_to_binned_sf(
    rast_stack = rast_plot,
    breaks = breaks,
    labels = cbar_labels,
    target_crs = 3338
  )
  
  label_df$year <- factor(label_df$year, levels = names(rast_plot))
  
  # Apply hairline outline only to non-dendrogram anomaly maps
  poly_outline_color <- if (is_anomaly) anom_outline_color else NA
  poly_outline_lwd <- if (is_anomaly) anom_outline_lwd else 0
  
  # Build faceted map
  p_map <- ggplot() +
    geom_sf(
      data = poly_sf,
      aes(fill = val_bin),
      color = poly_outline_color,
      linewidth = poly_outline_lwd
    ) +
    geom_sf(data = map_layers$akland, color = NA, fill = "grey40", linewidth = rel(0.2)) +
    geom_sf(data = map_layers$graticule, alpha = 0.3, linewidth = rel(0.1)) +
    # Inside top-left year label
    geom_label(
      data = label_df,
      aes(x = -Inf, y = Inf, label = year),
      hjust = -0.12,
      vjust = 1.25,
      size = 2.7,
      fontface = "bold",
      color = "grey15",
      fill = alpha("white", 0.88),
      label.size = 0,
      label.padding = unit(0.18, "lines")
    ) +
    # Inside top-right cluster badge
    geom_label(
      data = label_df,
      aes(x = Inf, y = Inf, label = badge, color = cluster),
      hjust = 1.08,
      vjust = 1.25,
      size = 2.7,
      fontface = "bold",
      fill = alpha("white", 0.88),
      label.size = 0.4,
      label.padding = unit(0.18, "lines")
    ) +
    scale_fill_manual(
      name = legend_title,
      values = setNames(pal_colors, cbar_labels),
      drop = FALSE,
      na.translate = FALSE
    ) +
    guides(
      fill = guide_legend(
        title.position = "top",
        title.hjust = 0.5,
        label.position = "bottom",
        nrow = 1
      )
    ) +
    scale_color_manual(values = clust_pal, guide = "none") +
    scale_x_continuous(
      limits = map_layers$plot.boundary$x,
      breaks = map_layers$lon.breaks,
      guide = guide_axis(check.overlap = TRUE)
    ) +
    scale_y_continuous(
      limits = map_layers$plot.boundary$y + c(0, buffer_top_left_m),
      breaks = map_layers$lat.breaks
    ) +
    facet_wrap(~year, ncol = ncol_facets) +
    theme(
      strip.background = element_blank(),
      strip.text = element_blank(),
      panel.grid = element_blank(),
      panel.background = element_rect(color = "black", fill = NA, linewidth = 0.3),
      legend.position = "bottom",
      legend.title = element_text(size = 9, face = "bold"),
      legend.text = element_text(size = 7.5),
      legend.key.width = unit(0.75, "cm"),
      legend.key.height = unit(0.32, "cm"),
      axis.text = element_text(size = 6.5),
      axis.ticks = element_line(color = "black", linewidth = 0.3),
      axis.title = element_blank()
    )
  
  return(list(
    plot = p_map,
    scree = p_scree
  ))
}

# ==============================================================================
# Configurations for each region
# ==============================================================================


region_configs <- list(
  GOA = list(
    region = "GOA",
    bt_file = "GOA_bt.rds",
    sst_file = "GOA_sst.rds",
    drop_years = "2001",
    n_clust_bt = 4,
    n_clust_sst = 3,
    bt_breaks = c(-Inf, seq(3, 10, 1), Inf),
    sst_breaks = c(-Inf, seq(6, 14, 1.5), Inf),
    dendro_w = 110,
    dendro_h = 169,
    map_w = 150,
    map_h = 112, # Reduced from 169 to remove top/bottom whitespace
    scree_w = 160,
    scree_h = 80,
    buffer_top_left_m = 0
  ),
  AI = list(
    region = "AI",
    bt_file = "AI_bt.rds",
    sst_file = "AI_sst.rds",
    drop_years = character(0),
    n_clust_bt = 4,
    n_clust_sst = 4,
    bt_breaks = c(-Inf, seq(3.5, 6, 0.5), Inf),
    sst_breaks = c(-Inf, seq(4, 10, 1), Inf),
    dendro_w = 115,
    dendro_h = 169,
    map_w = 169,
    map_h = 140,
    scree_w = 160,
    scree_h = 80,
    buffer_top_left_m = 75000
  )
)

for (cfg in region_configs) {
  reg <- cfg$region
  out_dir <- here::here("plots", reg)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  map_layers <- akgfmaps::get_base_layers(
    select.region = reg,
    set.crs = 3338
  )
  
  # Load & filter rasters
  bt_rast <- terra::unwrap(readRDS(here::here("output", cfg$bt_file)))
  sst_rast <- terra::unwrap(readRDS(here::here("output", cfg$sst_file)))
  
  if (length(cfg$drop_years) > 0) {
    bt_rast <- bt_rast[[!(names(bt_rast) %in% cfg$drop_years)]]
    sst_rast <- sst_rast[[!(names(sst_rast) %in% cfg$drop_years)]]
  }
  
  layers <- list(
    bt = list(
      rast = bt_rast,
      n_clust = cfg$n_clust_bt,
      raw_breaks = cfg$bt_breaks,
      raw_title = "Bottom Temperature (°C)",
      anom_title = "BT Anomaly (Z-score)"
    ),
    sst = list(
      rast = sst_rast,
      n_clust = cfg$n_clust_sst,
      raw_breaks = cfg$sst_breaks,
      raw_title = "Sea Surface Temperature (°C)",
      anom_title = "SST Anomaly (Z-score)"
    )
  )
  
  scree_plots <- list()
  
  for (lyr_name in names(layers)) {
    lyr <- layers[[lyr_name]]
    
    badge_position <- if (reg == "GOA") "topleft" else "topright"
    
    # --- A. Dendrogram + maps with raw temperatures ---
    res_dendro_raw <- make_dendro_with_maps(
      x = lyr$rast,
      map_layers = map_layers,
      n_clust = lyr$n_clust,
      is_anomaly = FALSE,
      raw_breaks = lyr$raw_breaks,
      legend_title = lyr$raw_title,
      hclust_method = "ward.D2",
      dist_method = "euclidean",
      badge_pos = badge_position
    )
    
    scree_plots[[lyr_name]] <- res_dendro_raw$scree
    
    ragg::agg_png(
      filename = file.path(out_dir, paste0(reg, "_", lyr_name, "_dendro_maps_raw.png")),
      width = cfg$dendro_w, height = cfg$dendro_h, units = "mm", res = 300
    )
    print(res_dendro_raw$plot)
    dev.off()
    
    # --- B. Dendrogram + maps with Z-scores ---
    res_dendro_anom <- make_dendro_with_maps(
      x = lyr$rast,
      map_layers = map_layers,
      n_clust = lyr$n_clust,
      is_anomaly = TRUE,
      raw_breaks = lyr$raw_breaks,
      legend_title = lyr$anom_title,
      hclust_method = "ward.D2",
      dist_method = "euclidean",
      badge_pos = badge_position
    )
    
    ragg::agg_png(
      filename = file.path(out_dir, paste0(reg, "_", lyr_name, "_dendro_maps_zscore.png")),
      width = cfg$dendro_w, height = cfg$dendro_h, units = "mm", res = 300
    )
    print(res_dendro_anom$plot)
    dev.off()
    
    # --- C. Annual maps with cluster labels and raw temperatures ---
    res_maps_raw <- make_faceted_cluster_maps(
      x = lyr$rast,
      map_layers = map_layers,
      n_clust = lyr$n_clust,
      is_anomaly = FALSE,
      raw_breaks = lyr$raw_breaks,
      legend_title = lyr$raw_title,
      hclust_method = "ward.D2",
      dist_method = "euclidean",
      buffer_top_left_m = cfg$buffer_top_left_m
    )
    
    ragg::agg_png(
      filename = file.path(out_dir, paste0(reg, "_", lyr_name, "_cluster_maps_raw.png")),
      width = cfg$map_w, height = cfg$map_h, units = "mm", res = 300
    )
    print(res_maps_raw$plot)
    dev.off()
    
    # --- D. Annual maps with cluster labels and Z-score anomalies ---
    res_maps_anom <- make_faceted_cluster_maps(
      x = lyr$rast,
      map_layers = map_layers,
      n_clust = lyr$n_clust,
      is_anomaly = TRUE,
      raw_breaks = lyr$raw_breaks,
      legend_title = lyr$anom_title,
      hclust_method = "ward.D2",
      dist_method = "euclidean",
      buffer_top_left_m = cfg$buffer_top_left_m
    )
    
    ragg::agg_png(
      filename = file.path(out_dir, paste0(reg, "_", lyr_name, "_cluster_maps_zscore.png")),
      width = cfg$map_w, height = cfg$map_h, units = "mm", res = 300
    )
    print(res_maps_anom$plot)
    dev.off()
  }
  
  # --- E. Multipanel Scree Plot (A: Bottom Temp, B: Surface Temp) ---
  p_scree_combined <- cowplot::plot_grid(
    scree_plots[["bt"]],
    scree_plots[["sst"]],
    labels = c("A", "B"),
    label_size = 11,
    ncol = 2,
    align = "hv"
  )
  
  ragg::agg_png(
    filename = file.path(out_dir, paste0(reg, "_scree_plots.png")),
    width = cfg$scree_w, height = cfg$scree_h, units = "mm", res = 300
  )
  print(p_scree_combined)
  dev.off()
}