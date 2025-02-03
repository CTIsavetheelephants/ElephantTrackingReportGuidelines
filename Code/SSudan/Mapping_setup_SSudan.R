library(sp)
library(terra)
library(move)
library(move2)
library(tidyverse)
library(sf)
library(amt)
library(ggpubr)
library(gridExtra)
library(elevatr)
library(ggplot2)
library(raster)
library(tidyterra)
library(maptiles)
library(magrittr)
library(units)
library(lubridate)
library(ggmap)
library(OpenStreetMap)
library(osmdata)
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
#ele_dataset <- read.csv("Data/Movementdata/SSudan_all_elephants.csv", header = TRUE)

ele_dataset <- read.csv("Data/Movementdata/Boma_tracks_May2024.csv", header = TRUE)
head(ele_dataset)

# South Sudan dataset
# This may need adjusting based on datasets loaded. Its meant to convert to local time,
# and, in this example, a Kenya-specific UTM projection
ele_dataset <- ele_dataset %>% st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  mutate(timestamp_corrected = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi")) %>%
  mutate(month = month(timestamp_corrected), day = day(timestamp_corrected)) %>%
  mutate(lon = st_coordinates(.)[,1], lat = st_coordinates(.)[,2]) %>%
  st_transform(., crs = 3857) %>% 
  dplyr::arrange(name, timestamp_corrected)
head(ele_dataset)
range(ele_dataset$timestamp_corrected) # "2023-12-01 06:00:06 EAT" "2024-02-26 05:50:06 EAT"
#mapview(ele_dataset)

n_ele <- length(unique(ele_dataset$name))
ele_names <- sort(unique(ele_dataset$name))

# Convert movement data to move2 object for calculating speed and net displacement
m1 <- mt_as_move2(ele_dataset, 
                  time_column = "timestamp_corrected", 
                  track_id_column = "name" ) |>
  sf::st_set_crs(3857)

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

season_defs <- as.POSIXct(c("2023-11-13 23:59:59","2023-12-19 00:00:00","2024-04-03 23:59:59"), format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi")

# Creating season and day/night columns
m1 %<>% mutate(season = ifelse(timestamp_corrected < season_defs[[1]] | timestamp_corrected > season_defs[[2]] & timestamp_corrected < season_defs[[3]], "dry", "wet"), # multiple wet seasons
         time_numeric = as.numeric(format(timestamp_corrected, "%H%M"))) %>%
  mutate(day_night = ifelse(time_numeric < 600 | time_numeric > 1800, "Night", "Day"))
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
# Load boundary layer - **change file path name to the location of your study area/boundary layer on your computer
# The input file geodatabase
egdb <- "C:/Users/angie/OneDrive/Desktop/AWA/STE/MyProject/MyProject.gdb"
ssd0 <- st_read(dsn=egdb, layer="SSD_protectedareas0")
ssd1 <- st_read(dsn=egdb, layer="SSD_protectedareas1")
ssd2 <- st_read(dsn=egdb, layer="SSD_protectedareas2")
ssd <- rbind(ssd0,ssd1,ssd2)

unique(ssd$NAME)

ssd <- ssd %>% mutate(NAME = ifelse(NAME == "Badingilo Extension", "Badingilo", NAME))

# Projecting to UTMs
bd <- ssd %>% st_transform(., crs = 3857)

# Create bounding box around the boundary layer
box_buf_fr <- st_bbox(bd) %>% # This creates a bounding box object, but this object is hard to work with
  st_as_sfc() %>% # have to first convert it to an sfc, which is simple spatial object
  st_as_sf() %>% st_buffer(., dist = 30000) # This finally converts to an sf object, and then buffers it by 30 km, but this can be changed
#plot(box_buf_fr) # Un-comment to take a look at it

# Create bounding box around all of the tracking data
box_buf_move <- st_bbox(m1) %>% 
  st_as_sfc() %>%
  st_as_sf() 


# Creating individual boundary boxes. First, creating a list to hold each bounding box. 
bbox.buf.list <- list()

for (i in 1:length(ele_names)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i]) 
  bbox.buf.list[[i]] <- st_bbox(m2) %>% 
    st_as_sfc() %>%
    st_as_sf() %>% st_buffer(., dist = 10000) # this buffer size can be adjusted based on the look of your maps
}

rm(m2)


##---------------------------------------------------------------------------
# Creating empty raster for use in maps like the average speed map
template_raster <- rast(ext(box_buf_fr), nrows = 1000, ncol = 1000) # may need to adjust number of rows and columns
crs(template_raster) <- crs(m1) # Setting the coordinate reference system to the same as our tracking data
values(template_raster) <- 0 # Setting raster values to zero
names(template_raster) <- "layer" # Renaming the raster's name to be able to refer to it later if needed (good practice)
#plot(template_raster) # Un-comment this to take a look
template_raster # to see the raster's parameters


# items needed for-------------------------------------------------------------- 
# STUDY AREA MAP-------------------------- 
#NA

# SPEED MAP-------------------------- 
#NA

# DAY-NIGHT TRACKS MAP-------------------------- 
#NA

# Seasonal MCP MAPS-------------------------- 
mcp.list <- list() # Create a list to hold seasonal mcp info for each individual

# Create a separate MCP for wet and dry months
for (i in 1:length(ele_names)) {
  m2.wet <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i]) %>%
    filter(season == "wet") # Filtering for wet season tracks
  m2.dry <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i]) %>% 
    filter(season == "dry") # Filtering for dry season tracks
  
  m2.wet <- st_sf(mcp(m2.wet, percentile = 100)) # Use the mcp function sourced at the top of this script, and convert it to an sf object
  st_geometry(m2.wet) <- "m2_geo" # Rename the geometry column so we can refer to it later if needed
  m2.wet <- m2.wet %>% mutate(Season = "Wet") # Creating a new column called Season, and entering "wet" as the values
  m2.dry <- st_sf(mcp(m2.dry, percentile = 100)) 
  st_geometry(m2.dry) <- "m2_geo" # Rename the geometry column so we can refer to it later if needed
  m2.dry <- m2.dry %>% mutate(Season = "Dry") # Creating a new column called Season, and entering "Dry" as the values
  
  m2 <- rbind(m2.wet, m2.dry) # Combining these two objects into one
  
  mcp.list[[i]] <- m2
  
  # Extract x and y for plotting
  #m2.mcp.dat <- data.frame(st_geometry(m2.mcp)[[1]][[1]]) %>% mutate(mcp = 1)
}

rm(m2.wet);rm(m2.dry);rm(m2) # Removing the objects we no longer need


# HOME RANGE/UTILIZATION DISTRIBUTION MAPS-------------------------- 
#NA

# AVERAGE SPEED PER GRID CELL MAPS-------------------------- 
# 
high_val <- max(m1$speed, na.rm = TRUE)

mid_val <- median(m1$speed, na.rm = TRUE)

low_val <- min(m1$speed, na.rm = TRUE)


# POINTS BY SEASON MAPS-------------------------- 
#NA


