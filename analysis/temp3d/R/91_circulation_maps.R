library(akgfmaps)
library(ggplot2)
library(sf)
library(ggrepel)
library(tidyterra)
library(patchwork)

target_crs <- 3338

# Functions ----------------------------------------------------------------------------------------

# Splines for currents
make_path <- function(lon, lat, id, current_type, n = 90) {
  lon_360 <- ifelse(lon < 0, lon + 360, lon)
  if (length(lon_360) > 2) {
    t_in <- seq_along(lon_360)
    t_out <- seq(1, length(lon_360), length.out = n)
    lon_s <- spline(t_in, lon_360, xout = t_out)$y
    lat_s <- spline(t_in, lat, xout = t_out)$y
  } else {
    lon_s <- seq(lon_360[1], lon_360[2], length.out = n)
    lat_s <- seq(lat[1], lat[2], length.out = n)
  }
  lon_wrapped <- ifelse(lon_s > 180, lon_s - 360, lon_s)
  pts <- st_as_sf(data.frame(lon = lon_wrapped, lat = lat_s), coords = c("lon", "lat"), crs = 4326)
  xy <- st_coordinates(st_transform(pts, target_crs))
  data.frame(
    X = xy[, 1],
    Y = xy[, 2],
    id = id,
    current_type = current_type,
    stringsAsFactors = FALSE
  )
}

# Anticyclonic eddies
make_eddy <- function(lon0, lat0, r_lat, id, current_type = "Anticyclonic Mesoscale Eddies", n = 60) {
  theta <- seq(pi / 2, -1.35 * pi, length.out = n)
  r_lon <- r_lat / cos(lat0 * pi / 180)
  lon <- lon0 + r_lon * cos(theta)
  lat <- lat0 + r_lat * sin(theta)
  make_path(lon, lat, id = id, current_type = current_type, n = n)
}

# Bounding box for AEA
make_bbox_3338 <- function(lon1, lon2, lat1, lat2, n = 60) {
  l1 <- ifelse(lon1 < 0, lon1 + 360, lon1)
  l2 <- ifelse(lon2 < 0, lon2 + 360, lon2)
  lons <- c(seq(l1, l2, length.out = n), seq(l2, l1, length.out = n), l1)
  lats <- c(rep(lat2, n), rep(lat1, n), lat2)
  lons_w <- ifelse(lons > 180, lons - 360, lons)
  poly <- st_polygon(list(cbind(lons_w, lats))) |>
    st_sfc(crs = 4326) |>
    st_transform(target_crs)
  st_bbox(poly)
}

project_points <- function(df) {
  pts <- st_as_sf(df, coords = c("lon", "lat"), crs = 4326) |>
    st_transform(target_crs)
  cbind(df, st_coordinates(pts))
}

# Base layers --------------------------------------------------------------------------------------

map_layers <- akgfmaps::get_base_layers(
  select.region = c("goa", "ai", "ebs"),
  set.crs = target_crs,
  high.resolution.coast = TRUE
)

land_proj <- map_layers$akland

# Bathymetry reclassified into discrete shelf, slope, and basin depth intervals
bathy_raw <- terra::rast(
  system.file("extdata", "bathymetry.gpkg", package = "akgfmaps")
)

rcl_mat <- matrix(
  c(
    0,  100, 1,
    100,  200, 2,
    200,  300, 3,
    300,  500, 4,
    500, 1000, 5,
    1000, 3000, 6,
    3000, 5000, 7,
    5000,  Inf, 8
  ),
  ncol = 3,
  byrow = TRUE
)

depth_labels <- c(
  "0–100 m",
  "100–200 m",
  "200–300 m",
  "300–500 m",
  "500–1,000 m",
  "1,000–3,000 m",
  "3,000–5,000 m",
  "> 5,000 m"
)

bathy <- terra::classify(bathy_raw, rcl = rcl_mat, include.lowest = TRUE, right = TRUE)
levels(bathy) <- data.frame(id = 1:8, depth_bin = depth_labels)

# Bathymetry palette (cool cyan-blue ramp)
bathy_colors <- c(
  "0–100 m"       = "#BCE8F5",
  "100–200 m"     = "#82CEE9",
  "200–300 m"     = "#60B2DC",
  "300–500 m"     = "#4A98CA",
  "500–1,000 m"   = "#3F7FB4",
  "1,000–3,000 m" = "#366A9A",
  "3,000–5,000 m" = "#2D5580",
  "> 5,000 m"     = "#234166"
)

# High-contrast non-blue palette across both maps (distinct from blue-cyan bathymetry)
current_colors <- c(
  "Alaska Coastal Current (ACC)"         = "#86EFAC",
  "Alaska Current"                       = "#F97316",
  "Alaskan Stream"                       = "#F472B6",
  "Aleutian North Slope Current (ANSC)"  = "#FACC15",
  "Bering Slope Current (BSC)"           = "#4ADE80",
  "North Pacific Current"                = "#C084FC",
  "Alaska Gyre"                          = "#D90429",
  "Northward Pass Inflow"                = "#9F1239",
  "Eastward Flow (Near Strait / Buldir)" = "#FED7AA",
  "Bowers Ridge Eastern-Flank Flow"      = "#E9D5FF",
  "Canyon / Strait Shelf Exchange"       = "#111827",
  "Anticyclonic Mesoscale Eddies"        = "#FBBF24"
)

current_widths <- c(
  "Alaska Coastal Current (ACC)"         = 1.20,
  "Alaska Current"                       = 1.40,
  "Alaskan Stream"                       = 1.35,
  "Aleutian North Slope Current (ANSC)"  = 1.35,
  "Bering Slope Current (BSC)"           = 1.25,
  "North Pacific Current"                = 1.00,
  "Alaska Gyre"                          = 0.90,
  "Northward Pass Inflow"                = 1.00,
  "Eastward Flow (Near Strait / Buldir)" = 1.05,
  "Bowers Ridge Eastern-Flank Flow"      = 0.90,
  "Canyon / Strait Shelf Exchange"       = 0.75,
  "Anticyclonic Mesoscale Eddies"        = 0.85
)

# Shared map builder
build_circulation_map <- function(currents_df, locations_df, bathy_sf = NULL, bathy_rast = NULL,
                                  survey_area,
                                  bbox_3338, title = NULL, subtitle = NULL,
                                  caption = NULL, seed = 42,
                                  lat_breaks,
                                  lon_breaks) {
  loc_coords <- project_points(locations_df)
  if (!"nudge_x" %in% names(loc_coords)) loc_coords$nudge_x <- 0
  if (!"nudge_y" %in% names(loc_coords)) loc_coords$nudge_y <- 0
  
  feature_locs <- subset(loc_coords, type == "feature")
  bathy_crop <- if (!is.null(bathy_rast)) terra::crop(bathy_rast, terra::ext(bbox_3338)) else NULL
  current_levels <- names(current_colors)
  
  plot_currents <- currents_df
  plot_currents$current_type <- factor(plot_currents$current_type, levels = current_levels)
  
  ggplot() +
    {if (!is.null(bathy_crop)) {
      geom_spatraster(
        data = bathy_crop,
        maxcell = Inf,
        show.legend = c(fill = TRUE, colour = FALSE)
      )
    }} +
    {if (!is.null(bathy_sf)) {
      geom_sf(
        data = bathy_sf,
        aes(linetype = depth_m),
        color = "#5C80A1",
        linewidth = 0.36,
        alpha = 0.78
      )
    }} +
    geom_sf(data = land_proj, fill = "#E8E4D8", color = "#7D7668", linewidth = 0.18) +
    geom_sf(data = map_layers$graticule, alpha = 0.2, linewidth = 0.2, color = "black") +
    geom_sf(data = survey_area, fill = NA, color = "red", linewidth = 0.1, linetype = 1) +
    geom_path(
      data = plot_currents,
      aes(x = X, y = Y, group = id, color = current_type, linewidth = current_type),
      arrow = arrow(length = unit(0.19, "cm"), type = "closed", angle = 24),
      lineend = "round",
      show.legend = c(colour = TRUE, fill = FALSE, linewidth = FALSE)
    ) +
    geom_point(
      data = feature_locs,
      aes(x = X, y = Y),
      color = "white",
      size = 1.2
    ) +
    geom_text_repel(
      data = feature_locs,
      aes(x = X, y = Y, label = label),
      nudge_x = feature_locs$nudge_x,
      nudge_y = feature_locs$nudge_y,
      size = 2.1,
      lineheight = 0.85,
      fontface = "bold",
      color = "#1A202C",
      bg.color = "white",
      bg.r = 0.12,
      box.padding = 0.20,
      point.padding = 0.15,
      force = 0.8,
      max.overlaps = Inf,
      min.segment.length = 0,
      segment.color = "white",
      segment.size = 0.25,
      seed = seed
    ) +
    geom_text(
      data = subset(loc_coords, type == "basin"),
      aes(x = X, y = Y, label = label),
      size = 2.45,
      fontface = "bold",
      color = "#F8FAFC",
      alpha = 0.90
    ) +
    scale_color_manual(
      name = "Circulation Features",
      values = current_colors,
      breaks = current_levels,
      limits = current_levels,
      drop = FALSE,
      guide = guide_legend(override.aes = list(linewidth = unname(current_widths)))
    ) +
    scale_linewidth_manual(
      values = current_widths,
      breaks = current_levels,
      limits = current_levels,
      drop = FALSE,
      guide = "none"
    ) +
    scale_fill_manual(
      name = "Depth (m)",
      values = bathy_colors,
      breaks = depth_labels,
      limits = depth_labels,
      na.value = NA,
      na.translate = FALSE,
      drop = FALSE
    ) +
    scale_x_continuous(
      limits = c(bbox_3338["xmin"], bbox_3338["xmax"]),
      breaks = lon_breaks,
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      limits = c(bbox_3338["ymin"], bbox_3338["ymax"]),
      breaks = lat_breaks,
      expand = c(0, 0)
    ) +
    theme_minimal(base_size = 8) +
    theme(
      panel.background = element_rect(fill = "#E8E4D8", color = NA),
      axis.title = element_blank(),
      axis.text = element_text(size = 6.5, color = "#1A202C"),
      panel.grid = element_blank(),
      legend.position = "right",
      legend.title = element_text(size = 7.5, face = "bold"),
      legend.text = element_text(size = 6.5),
      legend.key = element_rect(fill = NA, color = NA),
      legend.key.width = unit(0.65, "cm"),
      legend.key.height = unit(0.30, "cm"),
      legend.spacing.y = unit(0.15, "cm"),
      legend.margin = margin(0, 0, 0, 2),
      plot.margin = margin(2, 2, 2, 2)
    )
}

# ACC lines ----------------------------------------------------------------------------------------

bbox_goa <- make_bbox_3338(-172.5, -130.5, 52.2, 61.8)
bbox_ai <- make_bbox_3338(168.0, -160.5, 49.7, 57.6)

# ACC branch through Shelikof Strait
acc_unimak_shared <- make_path(
  lon = c(-144.60, -147.60, -149.80, -152.35, -153.80, -155.60, -157.40, -159.70, -162.70, -164.65, -165.18, -165.15, -164.55, -163.70),
  lat = c(59.55, 59.45, 59.15, 58.75, 58.15, 57.20, 56.25, 54.42, 54.12, 54.26, 54.52, 54.82, 55.02, 55.12),
  id = "acc_shelikof_bering",
  current_type = "Alaska Coastal Current (ACC)",
  n = 120
)

# ACC continuation south of Unalaska & Umnak through Samalga Pass
acc_samalga_shared <- make_path(
  lon = c(-164.65, -165.20, -166.40, -167.60, -168.65, -169.34, -169.36, -168.90, -168.10),
  lat = c(54.26, 53.92, 53.45, 53.02, 52.73, 52.75, 53.05, 53.30, 53.62),
  id = "acc_samalga",
  current_type = "Alaska Coastal Current (ACC)",
  n = 90
)

# Subset the Shelikof/Unimak spline
acc_unimak_ai <- subset(
  acc_unimak_shared,
  X >= bbox_ai["xmin"] & X <= bbox_ai["xmax"] &
    Y >= bbox_ai["ymin"] & Y <= bbox_ai["ymax"]
)

# -------------------------------------------------------------------------
# GOA map
# -------------------------------------------------------------------------

goa_survey <- dplyr::filter(map_layers$survey.area, SURVEY_DEFINITION_ID == 47)

goa_currents <- rbind(
  make_path(c(-158.0, -150.0, -142.0, -137.0), c(50.3, 50.7, 51.2, 52.0),
            id = "npc_main", current_type = "North Pacific Current"),
  make_path(c(-137.0, -135.8, -136.5, -138.8, -142.2, -146.5), c(52.0, 54.3, 56.5, 58.0, 59.0, 59.3),
            id = "alaska_current", current_type = "Alaska Current"),
  make_path(c(-146.5, -150.5, -154.5, -159.0, -164.0, -170.5), c(59.3, 57.6, 55.8, 54.4, 53.2, 51.9),
            id = "alaskan_stream", current_type = "Alaskan Stream"),
  make_path(c(-172.20, -170.80, -169.40, -168.20, -167.10, -166.60), c(52.85, 53.15, 53.55, 53.95, 54.38, 54.78),
            id = "ansc_main", current_type = "Aleutian North Slope Current (ANSC)"),
  make_path(c(-166.6, -167.6, -170, -172.6, -174.8), c(54.75, 55.4, 56.0, 56.7, 57.5),
            id = "bsc_main", current_type = "Bering Slope Current (BSC)"),
  
  # ACC: Meandering SE GOA -> W/N GOA -> Shelikof/Unimak, Samalga & S. Kodiak segments
  make_path(
    c(-133.70, -134.60, -135.05, -136.10, -136.68, -137.15, -138.50, -140.40, -142.50, -144.60),
    c(54.70, 55.40, 56.15, 56.85, 57.55, 58.10, 58.80, 59.35, 59.70, 59.55),
    id = "acc_se", current_type = "Alaska Coastal Current (ACC)"
  ),
  acc_unimak_shared,
  acc_samalga_shared,
  make_path(
    c(-151.60, -151.30, -151.65, -153.00, -154.60, -156.40),
    c(58.65, 58.10, 57.45, 56.55, 56.15, 56.05),
    id = "acc_south_kodiak", current_type = "Alaska Coastal Current (ACC)"
  ),
  
  # Alaska Gyre, anticyclonic eddies & cross-shelf canyon/strait exchanges
  make_path(c(-143.0, -147.0, -152.0, -153.5, -149.0, -144.0), c(56.8, 57.5, 56.6, 54.3, 53.4, 54.6),
            id = "alaska_gyre", current_type = "Alaska Gyre"),
  make_eddy(lon0 = -138.5, lat0 = 56.6, r_lat = 0.65, id = "eddy_se_1"),
  make_eddy(lon0 = -142.5, lat0 = 57.5, r_lat = 0.75, id = "eddy_n_2"),
  make_eddy(lon0 = -147.5, lat0 = 56.8, r_lat = 0.80, id = "eddy_w_3"),
  make_path(c(-135.2, -134.45), c(55.85, 56.35), id = "ex_chatham", current_type = "Canyon / Strait Shelf Exchange"),
  make_path(c(-137.1, -136.3), c(57.8, 58.2), id = "ex_cross", current_type = "Canyon / Strait Shelf Exchange"),
  make_path(c(-150.2, -151.4), c(57.5, 58.2), id = "ex_gully1", current_type = "Canyon / Strait Shelf Exchange"),
  make_path(c(-154.0, -154.8), c(55.9, 56.7), id = "ex_gully2", current_type = "Canyon / Strait Shelf Exchange")
)

goa_locations <- data.frame(
  lon = c(-134.6, -136.5, -153.3, -154.6, -164.9, -169.4, -166.5, -147.8),
  lat = c(56.7, 58.1, 57.4, 58.0, 54.45, 52.8, 58.3, 55.5),
  label = c(
    "Chatham Strait",
    "Cross Sound",
    "Kodiak Island",
    "Shelikof Strait",
    "Unimak Pass\n(73 m)",
    "Samalga Pass",
    "Bering Sea",
    "Gulf of Alaska"
  ),
  type = c(rep("feature", 6), "basin", "basin")
)

p_goa <- build_circulation_map(
  currents_df = goa_currents,
  locations_df = goa_locations,
  bathy_sf = NULL,
  bathy_rast = bathy,
  bbox_3338 = bbox_goa,
  lat_breaks = map_layers$lat.breaks,
  lon_breaks = map_layers$lon.breaks,
  survey_area = goa_survey,
  seed = 42
)

# -------------------------------------------------------------------------
# Aleutian Islands map
# -------------------------------------------------------------------------
ai_survey <- dplyr::filter(map_layers$survey.area, SURVEY_DEFINITION_ID == 52)

ai_currents <- rbind(
  make_path(c(-160.5, -164.5, -169.0, -173.5, -178.5, 176.5, 171.5, 168.0), c(54.5, 53.6, 52.2, 51.5, 51.1, 51.4, 52.0, 52.4),
            id = "alaskan_stream", current_type = "Alaskan Stream"),
  
  # Exact GOA ACC Unimak & Samalga streamlines for consistent pass geometry & arrowheads
  acc_unimak_ai,
  acc_samalga_shared,
  
  # Shortened Near Strait inflow & Buldir Pass inflow + eastward branches
  make_path(c(171.2, 170.9, 170.5), c(52.2, 53.0, 53.8),
            id = "near_strait_basin", current_type = "Northward Pass Inflow"),
  make_path(c(171.1, 172.3, 173.7, 175.0), c(53.0, 53.35, 53.35, 53.15),
            id = "near_strait_east", current_type = "Eastward Flow (Near Strait / Buldir)"),
  make_path(c(174.8, 175.1, 175.4), c(51.6, 52.25, 52.85),
            id = "buldir_pass_inflow", current_type = "Northward Pass Inflow"),
  make_path(c(175.4, 176.6, 177.8, 178.8), c(52.85, 52.85, 52.6, 52.25),
            id = "buldir_eastward", current_type = "Eastward Flow (Near Strait / Buldir)"),
  make_path(c(178.8, 179.6, -179.5), c(52.25, 52.15, 52.15),
            id = "bowers_east_continuation", current_type = "Eastward Flow (Near Strait / Buldir)"),
  make_path(c(179.6, -179.9, -179.8), c(53.9, 53.1, 52.3),
            id = "bowers_ridge_east_flank", current_type = "Bowers Ridge Eastern-Flank Flow"),
  
  # Two-regime ANSC (separate segments, unified label) & Bering Slope Current
  make_path(c(-179.2, -177.8, -176.4, -174.9, -173.4, -172.1), c(52.15, 52.45, 52.15, 52.65, 52.45, 52.65),
            id = "ansc_west", current_type = "Aleutian North Slope Current (ANSC)"),
  make_path(c(-171.6, -170.0, -168.5, -167.2, -166.6), c(52.75, 53.15, 53.65, 54.25, 54.75),
            id = "ansc_east_core", current_type = "Aleutian North Slope Current (ANSC)"),
  make_path(c(-166.6, -167.6, -170, -172.6, -174.8), c(54.75, 55.4, 56.0, 56.7, 57.5),
            id = "bsc_main", current_type = "Bering Slope Current (BSC)"),
  make_path(c(-166.6, -165.8, -165.0), c(54.75, 55.2, 55.7),
            id = "bering_canyon_flux", current_type = "Canyon / Strait Shelf Exchange"),
  
  # Central northward pass inflows (Amchitka, Tanaga, Seguam, Amukta)
  make_path(c(-179.3, -179.3, -179.2), c(51.1, 51.6, 52.15), id = "in_amchitka", current_type = "Northward Pass Inflow"),
  make_path(c(-177.6, -177.6, -177.6), c(51.3, 51.75, 52.2), id = "in_tanaga", current_type = "Northward Pass Inflow"),
  make_path(c(-172.7, -172.7, -172.7), c(51.7, 52.15, 52.55), id = "in_seguam", current_type = "Northward Pass Inflow"),
  make_path(c(-171.5, -171.5, -171.6), c(51.8, 52.3, 52.75), id = "in_amukta", current_type = "Northward Pass Inflow"),
  
  # Anticyclonic mesoscale eddies
  make_eddy(lon0 = -175.5, lat0 = 50.8, r_lat = 0.45, id = "eddy_stream_1"),
  make_eddy(lon0 = 175.0,  lat0 = 50.8, r_lat = 0.48, id = "eddy_stream_2"),
  make_eddy(lon0 = -169.3, lat0 = 54.8, r_lat = 0.52, id = "eddy_bsc_1")
)

ai_locations <- data.frame(
  lon = c(170.92, 171.0, 173.71, 175.1, -179.5, -177.6, -172.7, -171.7, -169.2, -165.0, 179.1, 179, -174.0),
  lat = c(53.08, 52.6, 52.79, 52.2, 51.6, 51.75, 52.2, 52.45, 52.8, 54.35, 54.2, 56.4, 50.6),
  label = c(
    "Stalemate Bank",
    "Near Strait\n(~2,000 m)",
    "Semichi Pass\n(112 m)",
    "Buldir Pass\n(1,050 m)",
    "Amchitka Pass\n(1,268 m)",
    "Tanaga Pass\n(372 m)",
    "Seguam Pass\n(175 m)",
    "Amukta Pass\n(451 m)",
    "Samalga Pass\n(246 m)",
    "Unimak Pass (73 m)",
    "Bowers Ridge",
    "Aleutian Basin",
    "Aleutian Trench"
  ),
  type = c(rep("feature", 10), rep("basin", 3)),
  # Projected offsets (meters in EPSG:3338) placing labels into clear water outside current bands
  nudge_x = c(
    40000,   # Stalemate Bank -> N into open Bering Sea
    -110000, # Near Strait -> SW below Alaskan Stream
    80000,   # Semichi Pass -> NE into open Bering Sea
    -40000,  # Buldir Pass -> S below western eddy
    -70000,  # Amchitka Pass -> SSW below Alaskan Stream
    80000,   # Tanaga Pass -> NNE into open Bering Sea
    20000,   # Seguam Pass -> S below Alaskan Stream
    -40000,  # Amukta Pass -> NNW into open Bering Sea
    70000,   # Samalga Pass -> SSE below Alaskan Stream
    120000,  # Unimak Pass -> SSE below Alaskan Stream
    0,       # Bowers Ridge
    0,       # Bering Sea
    0        # Aleutian Trench
  ),
  nudge_y = c(
    210000,  # Stalemate Bank
    -240000, # Near Strait
    240000,  # Semichi Pass
    -290000, # Buldir Pass
    -260000, # Amchitka Pass
    220000,  # Tanaga Pass
    -260000, # Seguam Pass
    240000,  # Amukta Pass
    -250000, # Samalga Pass
    -250000, # Unimak Pass
    0,       # Bowers Ridge
    0,       # Bering Sea
    0        # Aleutian Trench
  )
)

p_ai <- build_circulation_map(
  currents_df = ai_currents,
  locations_df = ai_locations,
  bathy_rast = bathy,
  bbox_3338 = bbox_ai,
  lat_breaks = map_layers$lat.breaks,
  lon_breaks = map_layers$lon.breaks,
  survey_area = ai_survey,
  seed = 101
)

# Combine plots and merge shared legends
p_combined <- (p_goa / p_ai) + plot_layout(guides = "collect")

print(p_combined)

ggsave(
  p_combined,
  filename = here::here("plots", "circulation_map.png"),
  width = 169,
  height = 130,
  units = "mm",
  dpi = 300
)



