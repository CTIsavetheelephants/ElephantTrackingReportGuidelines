library(sp)
library(terra)
library(move)
library(move2)
library(tidyverse)
library(sf)
library(RColorBrewer)
library(classInt)
library(amt)
library(ggpubr)
library(gridExtra)
library(elevatr)
library(ggplot2)
library(raster)
library(ggnewscale)
library(tidyterra)
library(magrittr)
library(units)
library(lubridate)
library(ggmap)
library(viridis)
library(OpenStreetMap)
library(rnaturalearth)
library(osmdata)
library(tmap)
library(tmaptools)
library(basemaps)
library(ggspatial)
library(adehabitatHR)
library(gridExtra)
library(ggmap)

# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

# For generating MCPs
source("Code/mcp.R")

set_defaults(map_service = "osm", map_type = "streets")

##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
#**SET UP FOR MAPPING
##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Load movement dataset - **change dataset file path name to location on your computer
ele_dataset <- read.csv("Data/Movementdata/Samburu_Feb2024.csv", header = TRUE)

# This may need adjusting based on datasets loaded. To read in the coordinates from the above
# dataset, we use wkt, but your specific dataset may require a different way of loading these.
# A common way is to use coords = c("x", "y") in the place of wkt = "geometry", where you 
# will need to change the x and y labels to match the names of your coordinate columns.
# This code is also meant to convert to local time, and, in this example, 
# a Kenya-specific UTM projection. Change the second crs below to your specific location, 
# as well as the time_corrected.
ele_dataset <- ele_dataset %>% st_as_sf(wkt = "geometry", crs = 4326) %>%
  mutate(timestamp_gmt = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "GMT")) %>%
  mutate(timestamp_corrected = with_tz(timestamp_gmt, "Africa/Nairobi")) %>% 
  dplyr::arrange(name, fixtime)
head(ele_dataset)
range(ele_dataset$timestamp_corrected) # "2023-12-01 06:00:06 EAT" "2024-02-26 05:50:06 EAT"
#mapview(ele_dataset)

n_ele <- length(unique(ele_dataset$name))
ele_names <- sort(unique(ele_dataset$name))

# Convert movement data to move2 object for calculating speed and net displacement
m1 <- mt_as_move2(ele_dataset, 
                  time_column = "timestamp_corrected", 
                  track_id_column = "name" ) |>
  sf::st_set_crs(4326) # Change this crs to match your location

# Calculating movement speed and displacement distances
m1 %<>% mutate(speed = mt_speed(.), displacement = c(st_distance(
  !!!syms(attr(., "sf_column")),
  (!!!syms(attr(., "sf_column")))[row_number() == 1]))) %>%
  mutate(x = st_coordinates(m1)[,1], y = st_coordinates(m1)[,2])

# This is a gutcheck to make sure that the number of NAs equals number of individuals.
# NAs occur because speed cannot be calculated for the last datapoint
if (length(unique(ele_dataset$name)) == length(which(is.na(m1$speed)))) {
  print("TRUE") # number of NAs should equal number of individuals
} else {
  print("FALSE")
}

# Determining a unified scale for speed across individuals (may not end up using this)
m1$speed <- set_units(m1$speed, km/hr)
m1$speed <- drop_units(m1$speed)
m1 %<>% mutate(speed_quantile = ntile(speed, 20)) # Breaking speed into 20 classes
head(m1)

# Creating season and day/night columns. Kenya has multiple wet seasons. You will need to change
# the months associated with wet season in the code below to match the conditions in your area of interest
m1 %<>% mutate(month = month(timestamp_corrected)) %>% 
  mutate(season = ifelse(month %in% c(2,3,4,5,11,12), "wet", "dry"),# multiple wet seasons
         time_numeric = as.numeric(format(timestamp_corrected, "%H%M"))) %>%
  mutate(day_night = ifelse(time_numeric < 530 | time_numeric > 2000, "Night", "Day"))
head(m1)

# Convert each individual to a line
m1_lines <- m1
m1_lines <- mt_track_lines(m1_lines) 

# Create a segment for each pair of consecutive GPS locations
#m1.wgs84 <- st_transform(m1, crs = 4326) # segmenting function works better with wgs84 crs
m1$segments <- mt_segments2(m1) # load the function "mt_segments2" to use

# Create a list to hold each individual as an sf object
speed.list <- list()

for (i in 1:length(mt_track_data(m1)$name)){
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  st_geometry(m2) <- "segments" # Setting line segments as the active geometry
  mt_track_id(m2) <- NULL # makes this only an sf/dataframe object (i.e. removes move2)
  speed.list[[i]] <- m2
  
}

rm(m2)

##---------------------------------------------------------------------------
# Load boundary layer - **change file path name to the location of your boundary layer on your computer
bd <- st_read("Data/Mapdata/Ewaso/property_boundary_gcs_wgs84.shp")
names(bd)
head(bd)
unique(bd$LANDUSE)

# Projecting to UTMs
bd <- bd %>% st_transform(., crs = 4326) # Change this crs to match your location

# Create bounding box around spatial data
box_buf_fr <- st_bbox(bd) %>% 
  st_as_sfc() %>%
  st_as_sf() %>% st_buffer(., dist = 10000) # this buffer size can be adjusted based on the look of your maps
#plot(box_buf_fr)

# Create bounding box around movement data
box_buf_move <- st_bbox(m1) %>% 
  st_as_sfc() %>%
  st_as_sf() 
#plot(box_buf_fr)


##---------------------------------------------------------------------------
# Creating individual boundary boxes
# Create bounding box from movement data, used to select mapping area
bbox.buf.list <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  bbox.buf.list[[i]] <- st_bbox(m2) %>% 
    st_as_sfc() %>%
    st_as_sf() %>% st_buffer(., dist = 5000) # this buffer size can be adjusted based on the look of your maps
}

rm(m2)

##---------------------------------------------------------------------------
# Creating empty raster
template_raster <- rast(ext(box_buf_fr), nrows = 1000, ncol = 1000) # may need to adjust number of rows and columns
crs(template_raster) <- crs(m1)
values(template_raster) <- 0
names(template_raster) <- "layer"
#plot(template_raster)


# items needed for-------------------------------------------------------------- 
# STUDY AREA MAP-------------------------- 
#NA

# SPEED MAP-------------------------- 
#NA

# DAY-NIGHT TRACKS MAP-------------------------- 
#NA

# MCP MAPS-------------------------- 
mcp.list <- list()

# Create a separate MCP for wet and dry months
for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2.wet <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i]) %>%
    filter(season == "wet")
  m2.dry <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i]) %>% 
    filter(season == "dry")
  
  m2.wet <- st_sf(mcp(m2.wet, percentile = 100))
  st_geometry(m2.wet) <- "m2_geo"
  m2.wet <- m2.wet %>% mutate(Season = "Wet")
  m2.dry <- st_sf(mcp(m2.dry, percentile = 100)) 
  st_geometry(m2.dry) <- "m2_geo"
  m2.dry <- m2.dry %>% mutate(Season = "Dry")
  
  m2 <- rbind(m2.wet, m2.dry)
  
  mcp.list[[i]] <- m2
  
  # Extract x and y for plotting
  #m2.mcp.dat <- data.frame(st_geometry(m2.mcp)[[1]][[1]]) %>% mutate(mcp = 1)
}

rm(m2.wet);rm(m2.dry);rm(m2)


# HOME RANGE/UTILIZATION DISTRIBUTION MAPS-------------------------- 
#NA

# AVERAGE SPEED PER GRID CELL MAPS-------------------------- 
high_val <- max(m1$speed, na.rm = TRUE)

mid_val <- median(m1$speed, na.rm = TRUE)

low_val <- min(m1$speed, na.rm = TRUE)


# POINTS BY SEASON MAPS-------------------------- 
#NA