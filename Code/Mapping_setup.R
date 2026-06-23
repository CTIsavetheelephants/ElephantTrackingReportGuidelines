##===========================================================================##
## USER CONFIGURATION                                                         ##
## Edit the values in this block to match your project before running        ##
##===========================================================================##

movement_file     <- "C:/Users/angie/OneDrive/Documents/GitHub/STE/ElephantTrackingReportGuidelines_old/Data/Movementdata/Samburu_Feb2024.csv"               # GPS collar CSV
boundary_file     <- "C:/Users/angie/OneDrive/Documents/GitHub/STE/ElephantTrackingReportGuidelines_old/Data/Mapdata/Ewaso/property_boundary_gcs_wgs84.shp"  # study area boundary

local_timezone    <- "Africa/Nairobi"  # see OlsonNames() for valid strings
local_crs         <- 3857             # projected CRS (Web Mercator works globally)
utm_crs           <- 32637            # UTM zone EPSG for your area (used in animations)

# Months classified as dry season (remaining months are wet)
dry_months <- c(1, 2, 11, 12)

# Day/night thresholds as 24-hr numerics (e.g. 530 = 05:30, 2000 = 20:00)
day_start <- 530
day_end   <- 2000

# Tracks recorded before this date are labelled "Historical"; after = "Current"
historical_cutoff <- as.POSIXct("2025-01-01 23:59:59", tz = local_timezone)

# Buffer distances in meters
boundary_buffer   <- 30000  # around the study-area boundary (for population maps)
individual_buffer <- 10000  # around each individual's tracks (for individual maps)

# Raster template resolution; increase for finer detail (but slower processing)
raster_res <- 1000

# Basemap zoom level: 10 = regional, 11 = local, 12 = detailed (higher = slower)
zoom_level <- 11

##===========================================================================##
## LIBRARIES                                                                  ##
##===========================================================================##

library(move2)
library(sf)
library(terra)
library(raster)       # needed for kernelUD raster conversion
library(sp)           # needed for as(x, "Spatial") in KDE scripts
library(adehabitatHR) # kernelUD, getverticeshr
library(tidyverse)
library(magrittr)
library(units)
library(lubridate)
library(maptiles)     # get_tiles() for OSM basemaps
library(tidyterra)    # geom_spatraster, geom_spatraster_rgb
library(ggspatial)    # annotation_scale, annotation_north_arrow
library(ggpubr)       # ggarrange for mapbooks

sf_use_s2(FALSE) # avoids spherical geometry errors in some crop/buffer operations

# Create Outputs folder if it doesn't exist (ignored by git)
dir.create("Outputs", showWarnings = FALSE)

##===========================================================================##
## HELPER FUNCTIONS                                                           ##
##===========================================================================##

source("Code/mt_segments2.R")
source("Code/mcp.R")

##===========================================================================##
## SHARED MAP ELEMENTS                                                        ##
## These objects are added to every map for consistent styling               ##
##===========================================================================##

map_theme <- theme_classic() +
  theme(
    plot.title        = element_text(size = 9, face = "bold", margin = margin(0, 0, 4, 0)),
    axis.text.x       = element_text(angle = 45, hjust = 1, size = 6),
    axis.text.y       = element_text(size = 6),
    axis.title        = element_blank(),
    legend.key.size   = unit(0.45, "cm"),
    legend.title      = element_text(size = 8, face = "bold"),
    legend.text       = element_text(size = 7),
    legend.margin     = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 8, 0, -8)
  )

map_scalebar <- annotation_scale(
  location = "bl", pad_x = unit(2, "cm"), width_hint = 0.2
)

map_northarrow <- NULL

# Axis tick formatters: 2 decimal degrees, e.g. "36.85°"
map_axes <- list(
  scale_x_continuous(labels = function(x) sprintf("%.2f°", x)),
  scale_y_continuous(labels = function(x) sprintf("%.2f°", x))
)

##===========================================================================##
## LOAD AND PREPARE MOVEMENT DATA                                             ##
##===========================================================================##

ele_dataset <- read.csv(movement_file, header = TRUE)

# Convert to sf, correct timezone, and project.
# If your data uses x/y columns instead of WKT geometry, replace
# wkt = "geometry" with coords = c("x_column_name", "y_column_name").
ele_dataset <- ele_dataset %>%
  st_as_sf(wkt = "geometry", crs = 4326) %>%
  mutate(
    timestamp_gmt       = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "GMT"),
    timestamp_corrected = with_tz(timestamp_gmt, local_timezone),
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2]
  ) %>%
  st_transform(crs = local_crs) %>%
  arrange(name, timestamp_corrected)

n_ele     <- length(unique(ele_dataset$name))
ele_names <- sort(unique(ele_dataset$name))

# Build move2 object and calculate speed (m/s → km/hr).
# mt_speed() is track-aware and sets NA for the last fix of each track automatically.
m1 <- mt_as_move2(ele_dataset,
                  time_column     = "timestamp_corrected",
                  track_id_column = "name") %>%
  sf::st_set_crs(local_crs) %>%
  mutate(speed = mt_speed(.))

# Speed is NA for the last fix of each track (no subsequent point to calculate from).
# The count of NAs should equal the number of individuals.
if (sum(is.na(m1$speed)) != n_ele) warning("NA speed count does not match number of individuals — check data.")

m1$speed <- drop_units(set_units(m1$speed, km/hr))

# Add season, day/night, and historical/current period columns
m1 %<>% mutate(
  month     = month(timestamp_corrected),
  season    = ifelse(month %in% dry_months, "Dry", "Wet"),
  time_num  = as.numeric(format(timestamp_corrected, "%H%M")),
  day_night = ifelse(time_num < day_start | time_num > day_end, "Night", "Day"),
  Period    = ifelse(timestamp_corrected < historical_cutoff, "Historical", "Current")
)

##===========================================================================##
## SPATIAL TRAJECTORY OBJECTS                                                 ##
##===========================================================================##

# Single line spanning each individual's full trajectory
m1_lines <- mt_track_lines(m1)

# Line segment connecting each consecutive pair of GPS fixes
m1$segments <- mt_segments2(m1)

# Per-individual sf objects with segments as the active geometry
speed.list <- lapply(seq_along(ele_names), function(i) {
  m2 <- m1 %>% filter(name == ele_names[i])
  st_geometry(m2) <- "segments"
  mt_track_id(m2) <- NULL
  m2
})

##===========================================================================##
## BOUNDARY LAYER                                                             ##
##===========================================================================##

bd <- st_read(boundary_file) %>%
  st_transform(crs = local_crs)

##===========================================================================##
## BOUNDING BOXES                                                             ##
##===========================================================================##

# Around the full boundary (used for population-level maps and the raster template)
box_buf_fr <- st_bbox(bd) %>%
  st_as_sfc() %>%
  st_as_sf() %>%
  st_buffer(dist = boundary_buffer)

# Around all tracking data (used for multi-individual maps)
box_buf_move <- st_bbox(m1) %>%
  st_as_sfc() %>%
  st_as_sf()

# Per-individual bounding boxes with buffer (used for individual maps)
bbox.buf.list <- lapply(seq_along(ele_names), function(i) {
  m1 %>%
    filter(name == ele_names[i]) %>%
    st_bbox() %>%
    st_as_sfc() %>%
    st_as_sf() %>%
    st_buffer(dist = individual_buffer)
})

##===========================================================================##
## SEASONAL MCPs                                                              ##
##===========================================================================##

# 100th-percentile MCP for wet and dry season per individual
mcp.list <- lapply(seq_along(ele_names), function(i) {
  ind <- m1 %>% filter(name == ele_names[i])

  make_mcp <- function(data, season_label) {
    poly <- st_sf(mcp(data, percentile = 100))
    st_geometry(poly) <- "m2_geo"
    poly %>% mutate(Season = season_label)
  }

  rbind(
    make_mcp(ind %>% filter(season == "Wet"), "Wet"),
    make_mcp(ind %>% filter(season == "Dry"), "Dry")
  )
})

##===========================================================================##
## RASTER TEMPLATE                                                            ##
##===========================================================================##

# Empty raster over the study area used as the grid for rasterizing point data
template_raster <- rast(ext(box_buf_fr), nrows = raster_res, ncols = raster_res)
crs(template_raster) <- crs(m1)
values(template_raster) <- 0
names(template_raster) <- "layer"
