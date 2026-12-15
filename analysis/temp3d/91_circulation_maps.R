library(akgfmaps)
library(ggplot2)
library(sf)
library(ggrepel)
library(tidyterra)
library(patchwork)

target_crs <- 3338

# Functions ----------------------------------------------------------------------------------------

# Splines for currents
make_path <- function(lon, lat, id, current_type, linetype = "solid",
                      linewidth = NA_real_, has_arrow = TRUE, n = 90) {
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
    linetype = linetype,
    linewidth = linewidth,
    has_arrow = has_arrow,
    stringsAsFactors = FALSE
  )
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

# Bathymetry from akgfmaps
bathy_raw <- terra::rast(
  system.file("extdata", "bathymetry.gpkg", package = "akgfmaps")
)

bathy_ext <- ext(bathy_raw) + c(0, 0, 400000, 0)

bathy_raw <- terra::extend(bathy_raw, bathy_ext) 

# ARDEM bathymetry for areas outside of the akgfmaps bathymetry coverage in the AI

ardem <- terra::rast(here::here("data", "ARDEMv2.0.nc")) |> 
  terra::crop(ext(120, 200, 0, 61)) |> 
  terra::shift(dx = -360) |>
  terra::project(bathy_raw)

ardem <- terra::ifel(ardem < 0, ardem, NA)
values(ardem) <- values(ardem) *-1

bathy_raw <- terra::cover(bathy_raw, ardem, values = NA)

# Classify depth breaks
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

# Set colors (BSC restored; NPC and Canyon/Strait Shelf Exchange removed)
current_colors <- c(
  "Alaska Coastal Current (ACC)"         = "#F472B6",
  "Alaska Current"                       = "#F97316",
  "Alaskan Stream"                       = "#86EFAC",
  "Aleutian North Slope Current (ANSC)"  = "#FACC15",
  "Bering Slope Current (BSC)"           = "#C084FC",
  "Alaska Gyre"                          = "#D90429",
  "Northward Pass Inflow"                = "#9F1239",
  "Eastward Flow (Near Strait / Buldir)" = "#FED7AA",
  "Bowers Ridge Eastern-Flank Flow"      = "#E9D5FF"
)

# Set widths
current_widths <- c(
  "Alaska Coastal Current (ACC)"         = 0.55,
  "Alaska Current"                       = 0.65,
  "Alaskan Stream"                       = 0.60,
  "Aleutian North Slope Current (ANSC)"  = 0.60,
  "Bering Slope Current (BSC)"           = 0.55,
  "Alaska Gyre"                          = 0.40,
  "Northward Pass Inflow"                = 0.45,
  "Eastward Flow (Near Strait / Buldir)" = 0.50,
  "Bowers Ridge Eastern-Flank Flow"      = 0.40
)

# Map builder function
build_circulation_map <- function(
    currents_df, locations_df, bathy_sf = NULL, bathy_rast = NULL,
    survey_area,
    bbox_3338, title = NULL, subtitle = NULL,
    caption = NULL, seed = 42,
    lat_breaks,
    lon_breaks
) {
  loc_coords <- project_points(locations_df)
  if (!"nudge_x" %in% names(loc_coords)) loc_coords$nudge_x <- 0
  if (!"nudge_y" %in% names(loc_coords)) loc_coords$nudge_y <- 0
  if (!"fontface" %in% names(loc_coords)) loc_coords$fontface <- "bold"
  
  feature_locs <- subset(loc_coords, type == "feature")
  basin_locs   <- subset(loc_coords, type == "basin")
  bathy_crop   <- if (!is.null(bathy_rast)) terra::crop(bathy_rast, terra::ext(bbox_3338)) else NULL
  current_levels <- names(current_colors)
  
  plot_currents <- currents_df
  plot_currents$current_type <- factor(plot_currents$current_type, levels = current_levels)
  if (!"linetype" %in% names(plot_currents)) plot_currents$linetype <- "solid"
  if (!"linewidth" %in% names(plot_currents)) plot_currents$linewidth <- NA_real_
  if (!"has_arrow" %in% names(plot_currents)) plot_currents$has_arrow <- TRUE
  
  # Fill default linewidths from current_widths where not explicitly overridden
  na_lw <- is.na(plot_currents$linewidth)
  plot_currents$linewidth[na_lw] <- unname(current_widths[as.character(plot_currents$current_type[na_lw])])
  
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
      data = subset(plot_currents, !has_arrow),
      aes(x = X, y = Y, group = id, color = current_type, linewidth = I(linewidth), linetype = I(linetype)),
      lineend = "round",
      show.legend = FALSE
    ) +
    geom_path(
      data = subset(plot_currents, has_arrow),
      aes(x = X, y = Y, group = id, color = current_type, linewidth = I(linewidth), linetype = I(linetype)),
      arrow = arrow(length = unit(0.12, "cm"), type = "closed", angle = 22),
      lineend = "round",
      show.legend = c(colour = TRUE, fill = FALSE)
    ) +
    geom_point(
      data = feature_locs,
      aes(x = X, y = Y),
      fill = "white",
      color = "black",
      size = 0.9,
      shape = 21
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
      data = basin_locs,
      aes(x = X, y = Y, label = label, fontface = fontface),
      size = 2.45,
      color = "#F8FAFC",
      alpha = 0.90
    ) +
    scale_color_manual(
      name = "Circulation Features",
      values = current_colors,
      breaks = current_levels,
      limits = current_levels,
      drop = FALSE,
      guide = guide_legend(override.aes = list(linewidth = unname(current_widths), linetype = "solid"))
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
  make_path(c(-137.0, -135.8, -136.5, -138.8, -142.2, -146.5), c(52.0, 54.3, 56.5, 58.0, 59.0, 59.3),
            id = "alaska_current", current_type = "Alaska Current"),
  make_path(c(-146.5, -150.5, -154.5, -159.0, -164.0, -170.5), c(59.3, 57.6, 55.8, 54.4, 53.2, 51.9),
            id = "alaskan_stream", current_type = "Alaskan Stream"),
  make_path(c(-172.20, -170.80, -169.40, -168.20, -167.10, -166.60), c(52.85, 53.15, 53.55, 53.95, 54.38, 54.78),
            id = "ansc_main", current_type = "Aleutian North Slope Current (ANSC)"),
  make_path(c(-166.6, -167.6, -170, -172.6, -174.8), c(54.75, 55.4, 56.0, 56.7, 57.5),
            id = "bsc_main", current_type = "Bering Slope Current (BSC)"),
  
  # Alaska Coastal Current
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
    id = "acc_south_kodiak", current_type = "Alaska Coastal Current (ACC)",
    linetype = "dashed"
  ),
  
  # Alaska Gyre
  make_path(c(-141.5, -145.5, -150.5, -152.0, -147.5, -142.5), c(56.0, 56.7, 55.8, 53.5, 52.6, 53.8),
            id = "alaska_gyre", current_type = "Alaska Gyre")
)

goa_locations <- data.frame(
  lon = c(
    -134.9, -134.6, -136.5, -137.0, -146.3, -149.1, -150.8, -153.3, -154.6, -156.4, -164.9, -169.4,
    -166.5, -147.8
  ),
  lat = c(
    55.9, 56.7, 58.1, 57.85, 60.4, 59.0, 58.2, 57.4, 58.0, 55.7, 54.45, 52.8,
    58.3, 55.5
  ),
  label = c(
    "Chatham\nSea Valley",
    "Chatham Strait",
    "Cross Sound",
    "Yakobi\nSea Valley",
    "Hinchinbrook\nIsland",
    "Amatuli\nTrough",
    "Stevenson\nTrough",
    "Kodiak Island",
    "Shelikof Strait",
    "Shelikof\nTrough",
    "Unimak Pass\n(73 m)",
    "Samalga Pass",
    "Eastern\nBering Sea",
    "Gulf of Alaska"
  ),
  type = c(rep("feature", 12), "basin", "basin"),
  fontface = c(rep("bold", 12), "bold.italic", "bold.italic")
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

# Build full Alaskan Stream spline, then split at Amukta and Amchitka Pass bifurcations
# so linewidth steps down after each bifurcation while keeping a single smooth curve
as_full <- make_path(
  c(-160.5, -164.5, -169.0, -173.5, -178.5, 176.5, 171.5, 168.0),
  c(54.5, 53.6, 52.2, 51.5, 51.1, 51.4, 52.0, 52.4),
  id = "alaskan_stream",
  current_type = "Alaskan Stream",
  n = 150
)

bifurc_pts <- project_points(data.frame(
  lon = c(-170.8, -178.5),
  lat = c(51.9, 51.1)
))

idx_amukta   <- which.min((as_full$X - bifurc_pts$X[1])^2 + (as_full$Y - bifurc_pts$Y[1])^2)
idx_amchitka <- which.min((as_full$X - bifurc_pts$X[2])^2 + (as_full$Y - bifurc_pts$Y[2])^2)

as_seg1 <- as_full[1:idx_amukta, ]
as_seg1$id        <- "alaskan_stream_east"
as_seg1$linewidth <- 0.60
as_seg1$has_arrow <- FALSE

as_seg2 <- as_full[idx_amukta:idx_amchitka, ]
as_seg2$id        <- "alaskan_stream_mid"
as_seg2$linewidth <- 0.45
as_seg2$has_arrow <- FALSE

as_seg3 <- as_full[idx_amchitka:nrow(as_full), ]
as_seg3$id        <- "alaskan_stream_west"
as_seg3$linewidth <- 0.30
as_seg3$has_arrow <- TRUE

ai_currents <- rbind(
  as_seg1,
  as_seg2,
  as_seg3,
  
  # Branches of the Alaskan Stream flowing northward through Amchitka Pass & Amukta Pass (dashed = intermittent)
  make_path(c(-178.5, -179.15, -179.35, -179.20), c(51.1, 51.45, 51.85, 52.15),
            id = "alaskan_stream_amchitka", current_type = "Alaskan Stream", linetype = "dashed"),
  make_path(c(-170.8, -171.4, -171.55, -171.60), c(51.9, 52.15, 52.45, 52.75),
            id = "alaskan_stream_amukta", current_type = "Alaskan Stream", linetype = "dashed"),
  
  # Exact GOA ACC Unimak & Samalga streamlines for consistent pass geometry & arrowheads
  acc_unimak_ai,
  acc_samalga_shared,
  
  # Near Strait inflow & Buldir Pass inflow + eastward branches
  make_path(c(169.4, 169.6, 169.8), c(52.9, 53.7, 54.5),
            id = "near_strait_basin", current_type = "Northward Pass Inflow"),
  make_path(c(169.7, 171.5, 173.5, 175.0), c(53.9, 53.7, 53.5, 53.15),
            id = "near_strait_east", current_type = "Eastward Flow (Near Strait / Buldir)"),
  make_path(c(174.8, 175.1, 175.4), c(51.6, 52.25, 52.85),
            id = "buldir_pass_inflow", current_type = "Northward Pass Inflow"),
  make_path(c(175.4, 176.6, 177.8, 178.8), c(52.85, 52.85, 52.6, 52.25),
            id = "buldir_eastward", current_type = "Eastward Flow (Near Strait / Buldir)"),
  make_path(c(178.8, 179.6, -179.5), c(52.25, 52.15, 52.15),
            id = "bowers_east_continuation", current_type = "Eastward Flow (Near Strait / Buldir)"),
  make_path(c(179.6, -179.9, -179.8), c(53.9, 53.1, 52.3),
            id = "bowers_ridge_east_flank", current_type = "Bowers Ridge Eastern-Flank Flow"),
  
  # ANSC (separate segments, unified label) & Bering Slope Current
  make_path(c(-179.2, -177.8, -176.4, -174.9, -173.4, -172.1), c(52.15, 52.45, 52.15, 52.65, 52.45, 52.65),
            id = "ansc_west", current_type = "Aleutian North Slope Current (ANSC)"),
  make_path(c(-171.6, -170.0, -168.5, -167.2, -166.6), c(52.75, 53.15, 53.65, 54.25, 54.75),
            id = "ansc_east_core", current_type = "Aleutian North Slope Current (ANSC)"),
  make_path(c(-166.6, -167.6, -170, -172.6, -174.8), c(54.75, 55.4, 56.0, 56.7, 57.5),
            id = "bsc_main", current_type = "Bering Slope Current (BSC)")
)

ai_locations <- data.frame(
  lon = c(170.92, 169.5, 175.1, -179.5, -172.7, -171.7, -169.2, -165.0, 179.1, 179, -174.0),
  lat = c(53.08, 53.8, 52.2, 51.6, 52.2, 52.45, 52.8, 54.35, 54.2, 56.4, 50.6),
  label = c(
    "Stalemate Bank",
    "Near Strait\n(~2,000 m)",
    "Buldir Pass\n(1,050 m)",
    "Amchitka Pass\n(1,268 m)",
    "Seguam Pass\n(175 m)",
    "Amukta Pass\n(451 m)",
    "Samalga Pass\n(246 m)",
    "Unimak Pass (73 m)",
    "Bowers Ridge",
    "Aleutian Basin",
    "Aleutian Trench"
  ),
  type = c(rep("feature", 8), rep("basin", 3)),
  fontface = rep("bold", 11),
  # Projected offsets (meters in EPSG:3338) placing labels into clear water outside current bands
  nudge_x = c(
    40000,   # Stalemate Bank -> N into open Bering Sea
    -80000,  # Near Strait -> SW below Alaskan Stream
    -40000,  # Buldir Pass -> S below Alaskan Stream
    -70000,  # Amchitka Pass -> SSW below Alaskan Stream
    20000,   # Seguam Pass -> S below Alaskan Stream
    -40000,  # Amukta Pass -> NNW into open Bering Sea
    70000,   # Samalga Pass -> SSE below Alaskan Stream
    120000,  # Unimak Pass -> SSE below Alaskan Stream
    0,       # Bowers Ridge
    0,       # Aleutian Basin
    0        # Aleutian Trench
  ),
  nudge_y = c(
    210000,  # Stalemate Bank
    -240000, # Near Strait
    -250000, # Buldir Pass
    -260000, # Amchitka Pass
    -260000, # Seguam Pass
    240000,  # Amukta Pass
    -250000, # Samalga Pass
    -250000, # Unimak Pass
    0,       # Bowers Ridge
    0,       # Aleutian Basin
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