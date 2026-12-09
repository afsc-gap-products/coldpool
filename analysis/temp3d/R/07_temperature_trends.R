library(akgfmaps)
library(terra)
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)
library(patchwork)

# Load 1 km resolution bathymetry
bathy <- 
  system.file("extdata", "bathymetry.gpkg", package = "akgfmaps") |>
  terra::rast()

map_layers <- akgfmaps::get_base_layers(
  select.region = c("goa", "ai"), 
  set.crs = terra::crs(bathy)
)

land <- map_layers$akland

# Region-specific depth intervals (min inclusive, max exclusive)
depth_defs <- list(
  ai = data.frame(
    depth_bin = c("50-100", "100-200", "200-300", "300-500"),
    dmin      = c(50, 100, 200, 300),
    dmax      = c(100, 200, 300, 500)
  ),
  goa = data.frame(
    depth_bin = c("25-50", "50-100", "100-200", "200-300", "300-500", "500-700"),
    dmin      = c(25, 50, 100, 200, 300, 500),
    dmax      = c(50, 100, 200, 300, 500, 700)
  )
)

# Region-specific ecoregion ordering (matches AREA_NAME in akgfmaps)
subarea_defs <- list(
  ai  = c("Western Aleutians", "Central Aleutians", "Eastern Aleutians"),
  goa = c("Western Gulf of Alaska", "Eastern Gulf of Alaska")
)

# Lookup table with display names and abbreviations
ecoregion_lookup <- data.frame(
  AREA_NAME = c(
    "Western Aleutians", "Central Aleutians", "Eastern Aleutians",
    "Western Gulf of Alaska", "Eastern Gulf of Alaska"
  ),
  DISPLAY_NAME = c(
    "Western Aleutian Islands", "Central Aleutian Islands", "Eastern Aleutian Islands",
    "Western Gulf of Alaska", "Eastern Gulf of Alaska"
  ),
  AREA_ABBV = c("WAI", "CAI", "EAI", "WGOA", "EGOA")
) |>
  dplyr::mutate(
    AREA_LABEL = paste0(DISPLAY_NAME, " (", AREA_ABBV, ")")
  )

# Years to break lines (insert NA gaps) by region
break_years <- list(
  ai  = c(2008, 2020),
  goa = numeric(0)
)

# Z-score categories and distinct point shapes
z_levels <- c("<-2", "-2 to -1", "-1 to 1", "1 to 2", ">2")

z_shapes <- c(
  "<-2"      = 25,
  "-2 to -1" = 25,
  "-1 to 1"  = 21,
  "1 to 2"   = 24,
  ">2"       = 24
)

z_fills <- c(
  "<-2"      = "#2C7BB6",
  "-2 to -1" = "#ABD9E9",
  "-1 to 1"  = "#FFFFBF", 
  "1 to 2"   = "#FDAE61", 
  ">2"       = "#D7191C" 
)

z_sizes <- c(
  "<-2"      = 3.6,
  "-2 to -1" = 2.4,
  "-1 to 1"  = 1.5,
  "1 to 2"   = 2.4,
  ">2"       = 3.6
)

region_vec     <- c("ai", "goa")
results_list   <- list()
trend_plots    <- list()
map_plots      <- list()
combined_plots <- list()

for(ii in region_vec) {
  
  # Load bottom temperature raster
  bt <- readRDS(here::here("output", paste0(ii, "_bt.rds")))
  
  # Align bathymetry to match bt CRS, extent, and resolution
  bathy_aligned <- terra::project(bathy, bt, method = "bilinear")
  
  # Preserve desired factor order for AREA_LABEL
  label_levels <- ecoregion_lookup |>
    dplyr::filter(AREA_NAME %in% subarea_defs[[ii]]) |>
    dplyr::arrange(match(AREA_NAME, subarea_defs[[ii]])) |>
    dplyr::pull(AREA_LABEL)
  
  # Load and filter ESR ecoregions for the current region
  esr_ecoregions <- 
    akgfmaps::get_esr_regions(set.crs = terra::crs(bt)) |>
    dplyr::inner_join(ecoregion_lookup, by = "AREA_NAME") |>
    dplyr::filter(AREA_NAME %in% subarea_defs[[ii]]) |>
    dplyr::mutate(
      AREA_NAME  = factor(AREA_NAME, levels = subarea_defs[[ii]]),
      AREA_LABEL = factor(AREA_LABEL, levels = label_levels)
    )
  
  esr_vect  <- terra::vect(esr_ecoregions)
  depths_ii <- depth_defs[[ii]]
  
  # Extract annual mean temperature per ecoregion and depth range
  depth_list <- lapply(seq_len(nrow(depths_ii)), function(jj) {
    depth_bin <- depths_ii$depth_bin[jj]
    dmin      <- depths_ii$dmin[jj]
    dmax      <- depths_ii$dmax[jj]
    
    depth_mask <- bathy_aligned >= dmin & bathy_aligned < dmax
    bt_masked  <- terra::mask(bt, depth_mask, maskvalues = c(FALSE, NA))
    
    ext <- terra::extract(bt_masked, esr_vect, fun = mean, na.rm = TRUE)
    
    ext |>
      dplyr::mutate(
        AREA_NAME  = esr_ecoregions$AREA_NAME[ID],
        AREA_ABBV  = esr_ecoregions$AREA_ABBV[ID],
        AREA_LABEL = esr_ecoregions$AREA_LABEL[ID],
        depth_bin  = depth_bin
      ) |>
      dplyr::select(-ID) |>
      tidyr::pivot_longer(
        cols = -c(AREA_NAME, AREA_ABBV, AREA_LABEL, depth_bin),
        names_to = "year",
        values_to = "mean_temp"
      ) |>
      dplyr::mutate(year = as.numeric(year))
  })
  
  region_df <- dplyr::bind_rows(depth_list)
  
  # Insert NA rows for break years so geom_line() breaks cleanly
  if (length(break_years[[ii]]) > 0) {
    all_years <- sort(unique(c(region_df$year, break_years[[ii]])))
    
    region_df <- region_df |>
      tidyr::complete(
        tidyr::nesting(AREA_NAME, AREA_ABBV, AREA_LABEL),
        depth_bin,
        year = all_years
      ) |>
      dplyr::mutate(
        mean_temp = dplyr::if_else(year %in% break_years[[ii]], NA_real_, mean_temp)
      )
  }
  
  # Calculate grand mean, SD, and Z-score anomaly
  region_df <- region_df |>
    dplyr::mutate(
      depth_bin = factor(depth_bin, levels = depths_ii$depth_bin)
    ) |>
    dplyr::group_by(AREA_LABEL, depth_bin) |>
    dplyr::mutate(
      grand_mean = mean(mean_temp, na.rm = TRUE),
      grand_sd   = sd(mean_temp, na.rm = TRUE),
      z_score    = (mean_temp - grand_mean) / grand_sd,
      z_cat      = dplyr::case_when(
        z_score <= -2                  ~ "<-2",
        z_score > -2 & z_score <= -1   ~ "-2 to -1",
        z_score > -1 & z_score < 1     ~ "-1 to 1",
        z_score >= 1 & z_score < 2     ~ "1 to 2",
        z_score >= 2                   ~ ">2",
        TRUE                           ~ NA_character_
      ),
      z_cat = factor(z_cat, levels = z_levels)
    ) |>
    dplyr::ungroup()
  
  results_list[[ii]] <- region_df
  
  # 4. Temperature trend plot (clean facet strips + larger legend text)
  trend_plots[[ii]] <- ggplot(
    region_df,
    aes(x = year, y = mean_temp)
  ) +
    geom_line(aes(color = depth_bin), linewidth = 0.8, alpha = 0.85, na.rm = TRUE) +
    geom_point(
      aes(shape = z_cat, fill = z_cat, size = z_cat),
      color = "grey20",
      stroke = 0.5,
      na.rm = TRUE
    ) +
    facet_wrap(~ AREA_LABEL, ncol = 1, scales = "free_y") +
    scale_color_viridis_d(option = "mako", begin = 0.15, end = 0.85) +
    scale_shape_manual(values = z_shapes, drop = FALSE, na.translate = FALSE) +
    scale_fill_manual(values = z_fills, drop = FALSE, na.translate = FALSE) +
    scale_size_manual(values = z_sizes, drop = FALSE, na.translate = FALSE) +
    labs(
      x = "Year",
      y = "Mean BT (\u00B0C)",
      color = "Depth (m)",
      shape = "Anomaly (Z-score)",
      fill  = "Anomaly (Z-score)",
      size  = "Anomaly (Z-score)"
    ) +
    theme_bw() +
    theme(
      # Remove grey box and left-justify bold panel titles
      strip.background  = element_blank(),
      strip.text        = element_text(face = "bold", hjust = 0, size = 10),
      # Bigger legend text while keeping vertical spacing tight
      legend.key.size   = unit(0.38, "cm"),
      legend.text       = element_text(size = 9.5),
      legend.title      = element_text(size = 10.5, face = "bold"),
      legend.spacing.y  = unit(0.14, "cm"),
      legend.box.just   = "left",
      legend.margin     = margin(0, 0, 0, 0),
      plot.margin       = margin(4, 2, 4, 4)
    )
  
  # Extract the styled legend grob and strip it from the main trend plot
  leg_grob <- cowplot::get_legend(trend_plots[[ii]])
  p_trend_clean <- trend_plots[[ii]] + theme(legend.position = "none")
  
  # Left-align the legend grob inside a ggplot container so it hugs the plot edge
  p_leg <- ggplot() +
    annotation_custom(
      grob = leg_grob,
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
    ) +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
  
  # Extract the styled legend grob and strip it from the main trend plot
  leg_grob <- cowplot::get_legend(trend_plots[[ii]])
  p_trend_clean <- trend_plots[[ii]] + theme(legend.position = "none")
  
  # Left-align the legend grob inside p_leg and nudge it closer to the panels
  p_leg <- ggplot() +
    xlim(0, 1) +
    ylim(0, 1) +
    annotation_custom(
      grob = leg_grob,
      xmin = -0.20, xmax = 1, ymin = 0, ymax = 1
    ) +
    coord_cartesian(clip = "off") +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
  
  # 5. Small ecoregion polygon map with abbreviations + buffered land basemap
  land_proj <- sf::st_transform(land, sf::st_crs(esr_ecoregions))
  bbox <- sf::st_bbox(esr_ecoregions)
  x_pad <- (bbox["xmax"] - bbox["xmin"]) * 0.10
  y_pad <- (bbox["ymax"] - bbox["ymin"]) * 0.15
  
  map_plots[[ii]] <- ggplot() +
    geom_sf(
      data = land_proj,
      fill = "grey70",
      linewidth = 0.25
    ) +
    geom_sf(
      data = esr_ecoregions,
      fill = NA,
      color = "grey20",
      linewidth = 0.45
    ) +
    geom_sf_text(
      data = esr_ecoregions,
      aes(label = AREA_ABBV),
      size = 3,
      fontface = "bold"
    ) +
    coord_sf(
      xlim = c(bbox["xmin"] - x_pad, bbox["xmax"] + x_pad),
      ylim = c(bbox["ymin"] - y_pad, bbox["ymax"] + y_pad),
      expand = FALSE
    ) +
    theme_void() +
    theme(
      legend.position = "none",
      panel.border = element_rect(color = "grey75", fill = NA, linewidth = 0.4),
      plot.margin = margin(0, 4, 4, 0)
    )
  
  # 6. Combine trend plot with aligned map + legend sidebar
  right_sidebar <- map_plots[[ii]] / p_leg +
    plot_layout(heights = c(1, 2.7))
  
  combined_plots[[ii]] <- (p_trend_clean | right_sidebar) +
    plot_layout(widths = c(2.7, 1.3))
}

# View combined plots
# combined_plots[["ai"]]
# combined_plots[["goa"]]

png(filename = here::here("plots", "AI", "AI_temp_timeseries_by_depth.png"), width = 169, height = 120, units = "mm", res = 600)
print(combined_plots[["ai"]])
dev.off()

png(filename = here::here("plots", "GOA", "GOA_temp_timeseries_by_depth.png"), width = 169, height = 120, units = "mm", res = 600)
print(combined_plots[["goa"]])
dev.off()
