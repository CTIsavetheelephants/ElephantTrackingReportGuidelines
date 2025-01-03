# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

# For initial coding and data setup
source("Code/Mapping_setup.R") # For specific projects (e.g., South Sudan) that the CTI has coded, please see your project folder and source that Mapping setup script instead

##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# AVERAGE SPEED PER GRID CELL MAPS
template_raster_2 <- aggregate(template_raster, fact=5, fun = "mean") # Change the "fact" to increase or decrease grid cell size
sf_use_s2(FALSE)

# Subsetting data by individual and rasterizing
speed.raster.list <- list()

for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  #m2$speed <- drop_units(m2$speed)
  
  speed.raster.list[[i]] <- terra::rasterize(vect(m2), template_raster_2, field = "speed",  
                                             fun = "mean", background = NA)

}



# Creating list of maps of average speed for all individuals
average_speedMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  bounds <- st_bbox(bbox.buf.list[[i]])
  speed.raster.list_sub <- crop(speed.raster.list[[i]], bounds)
  srlist <- project(speed.raster.list_sub, "epsg:3857")
  me.rast <- basemap_terra(bounds)
  bd_crop <- st_crop(bd, bounds)
  
  average_speedMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    geom_spatraster(data = srlist) +
    scale_fill_gradientn(na.value = "transparent", 
                         colours = alpha(c("palegreen", "springgreen4", "gold", "red","#7F0000"), 0.8)) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Average Speed") +
    labs(fill = "Speed") + 
    theme(plot.title = element_text(size=10),
          plot.margin = unit(c(0,0,0,0), "lines")) + 
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
          legend.key.height = unit(0.5, 'cm'), #change legend key height
          legend.key.width = unit(0.5, 'cm'), #change legend key width
          legend.title = element_text(size=6), #change legend title font size
          legend.text = element_text(size=6)) #change legend text font size 
  
}
  
average_speedMAP[[1]]



