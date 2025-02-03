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

# For initial coding and data setup
source("Code/Mapping_setup.R") # For specific projects (e.g., South Sudan) that the CTI has coded, please see your project folder and source that Mapping setup script instead

set_defaults(map_service = "osm", map_type = "streets")

##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Point density - population-level heatmap
template_raster_2 <- aggregate(template_raster, fact=5, fun = "mean") # Change the "fact" to increase or decrease grid cell size
sf_use_s2(FALSE)

# Creating the heatmap as a raster
point.dens <- terra::rasterize(vect(m1), template_raster_2, fun = "sum", background = NA)
  
# Layers and basemaps
bounds <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
bd_crop <- st_crop(bd, bounds)
  
population_heatMAP <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    geom_spatraster(data = point.dens) +
    coord_sf(crs = 3857) +
    scale_fill_gradientn(na.value = "transparent", 
                         colours = alpha(c("palegreen", "springgreen4", "gold", "red","#7F0000"), 0.8)) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Population Heatmap") +
    labs(fill = "Intensity") + 
  theme_classic() +
  theme(plot.title = element_text(size=10, margin=margin(0,0,-5,10))) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
        legend.key.height = unit(0.5, 'cm'), #change legend key height
        legend.key.width = unit(0.5, 'cm'), #change legend key width
        legend.title = element_text(size=8), #change legend title font size
        legend.text = element_text(size=6),
        legend.margin=margin(0,0,0,0),
        legend.box.margin=margin(0,10,0,-10))
  
population_heatMAP







