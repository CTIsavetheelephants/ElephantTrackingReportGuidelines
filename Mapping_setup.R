library(sp)
library(terra)
library(move)
library(move2)
library(tidyverse)
library(sf)
library(RColorBrewer)
library(classInt)
library(amt)
library(mapview)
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
library(adehabitatHR)
library(gridExtra)

# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

# For generating MCPs
source("Code/mcp.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
#**SET UP FOR MAPPING
##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Load movement dataset - **change dataset file path name to location on your computer
ele_dataset <- read.csv("Data/Samburu_Feb2024.csv", header = TRUE)

# This may need adjusting based on datasets loaded. Its meant to convert to local time,
# and, in this example, a Kenya-specific UTM projection
ele_dataset <- ele_dataset %>% st_as_sf(wkt = "geometry", crs = 4326) %>%
  mutate(timestamp_gmt = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "GMT")) %>%
  mutate(timestamp_eat = with_tz(timestamp_gmt, "Africa/Nairobi")) %>% 
  st_transform(., crs = 21037)
head(ele_dataset)
range(ele_dataset$timestamp_eat) # "2023-12-01 06:00:06 EAT" "2024-02-26 05:50:06 EAT"
#mapview(ele_dataset)

n_ele <- length(unique(ele_dataset$name))
ele_names <- sort(unique(ele_dataset$name))

# Convert movement data to move2 object for calculating speed and net displacement
m1 <- mt_as_move2(ele_dataset, 
                  time_column = "timestamp_eat", 
                  track_id_column = "name" ) |>
  sf::st_set_crs(21037)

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
m1 %<>% mutate(speed_quantile = ntile(speed, 20)) # Breaking speed into 20 classes
head(m1)

# Creating season and day/night columns
m1 %<>% mutate(month = month(timestamp_eat)) %>% 
  mutate(season = ifelse(month %in% c(2,3,4,5,11,12), "wet", "dry"),# multiple wet seasons
         time_numeric = as.numeric(format(timestamp_eat, "%H%M"))) %>%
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
bd <- st_read("Data/Ewaso/property_boundary_gcs_wgs84.shp")
names(bd)
head(bd)
unique(bd$LANDUSE)

# Projecting to UTMs
bd <- bd %>% st_transform(., crs = 21037)

# Can select from the following:
# [1] "Trust Land"             "Forest Reserves"        "Government Land"        "Ranches"               
# [5] "Rhino Sanctuary"        "National Reserves"      "Settlements"            "CCA"                   
# [9] "Mukogodo Group Ranches" "Urban Settlements"      "Swamp"                  "Large Scale Farms"     
# [13] "PWS"                    "National Park" 

# Create bounding box from forest reserve data
box_buf_fr <- st_bbox(bd) %>% 
  st_as_sfc() %>%
  st_as_sf() %>% st_buffer(., dist = 5000)
#plot(box_buf_fr)


##---------------------------------------------------------------------------
# Creating individual boundary boxes
# Create bounding box from movement data, used to select mapping area
bbox.buf.list <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  bbox.buf.list[[i]] <- st_bbox(m2) %>% 
    st_as_sfc() %>%
    st_as_sf() %>% st_buffer(., dist = 2500)
}

rm(m2)

##---------------------------------------------------------------------------
# Creating hillshade for full study area
# First get elevation layer - this does require internet access
mdt_large <- elevatr::get_elev_raster(box_buf_fr, z = 10)

# Calculate slope
sl_large <- rast(terrain(mdt_large, "slope", unit = "radians"))

# Calculate aspect
asp_large <- rast(terrain(mdt_large, "aspect", unit = "radians"))

# calculate the hillshade effect with 45º of elevation
hill_single_large <- shade(sl_large, asp_large, 
                           angle = 45, 
                           direction = 300,
                           normalize= TRUE)

rm(mdt_large);rm(sl_large);rm(asp_large)


# items needed for-------------------------------------------------------------- 
# STUDY AREA MAP-------------------------- 
#NA

# SPEED MAP-------------------------- 
# Creating some objects to reference in speed map
high_speed <- drop_units(range(m1$speed, na.rm = TRUE)[2])
mid_speed <- drop_units(median(m1$speed, na.rm = TRUE))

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
# Estimating home range using AKDE
ud.list <- list()

for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  m2 <- m2 %>% mutate(name = sort(mt_track_data(m1)$name)[i]) # have to add individual id back in
  
  # First: Kernel home range for each individual
  m2_spat <- as(m2, "Spatial") # first convert to spatialpointsdataframe to use kernelUD
  m2_spat <- m2_spat[,"name"] # including only unique id
  m2_spat_ud <- kernelUD(m2_spat, h = "href", extent = 0.5, grid = 300) # increase grid for finer resolution
  
  m2_spat_ud_rast <- raster(estUDm2spixdf(m2_spat_ud))
  m2_spat_ud_rast[m2_spat_ud_rast < 0.00000000005] <- NA
  
  ud.list[[i]] <- m2_spat_ud_rast
}

rm(m2_spat);rm(m2);rm(m2_spat_ud);rm(m2_spat_ud_rast)


# AVERAGE SPEED PER GRID CELL MAPS-------------------------- 
# Use the hillshade raster as the grid to summarize speed
template_raster <- hill_single_large
values(template_raster) <- 0
names(template_raster) <- "layer"
template_raster <- aggregate(template_raster, fact=15)

speed.raster.list <- list()

for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  m2$speed <- drop_units(m2$speed)
  
  speed.raster.list[[i]] <- terra::rasterize(vect(m2), template_raster, field = "speed",  
                                             fun = "mean", background = NA)
  
}

# Getting the max and median average speed across all individuals
high_val <- max(unlist(lapply(speed.raster.list, FUN = function (x) {
  range(values(x), na.rm = TRUE)[2]
})))

mid_val <- median(unlist(lapply(speed.raster.list, FUN = function (x) {
  median(values(x), na.rm = TRUE)
})))

rm(m2);rm(template_raster)


# POINTS BY SEASON MAPS-------------------------- 
#NA