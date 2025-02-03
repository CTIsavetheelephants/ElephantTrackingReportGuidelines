# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# AVERAGE SPEED PER GRID CELL MAPS
template_raster_2 <- aggregate(template_raster, fact=2, fun = "mean") # Change the "fact" to increase or decrease grid cell size
sf_use_s2(FALSE)

# Subsetting data by individual and rasterizing
speed.raster.list <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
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
  me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
  bd_crop <- st_crop(bd, bounds)
  
  average_speedMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    #geom_sf(data = bd_crop, fill = NA) +
    geom_spatraster(data = srlist) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    coord_sf(crs = 3857) +
    scale_fill_gradientn(na.value = "transparent", 
                         colours = alpha(c("palegreen", "springgreen4", "gold", "red","#7F0000"), 0.8)) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Average Speed") +
    labs(fill = "Speed (km/hr)") + 
    theme_classic() +
    theme(plot.title = element_text(size=10, margin=margin(0,0,-5,10))) + 
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
          legend.key.height = unit(0.5, 'cm'), #change legend key height
          legend.key.width = unit(0.5, 'cm'), #change legend key width
          legend.title = element_text(size=8), #change legend title font size
          legend.text = element_text(size=6),
          legend.margin=margin(0,0,0,0),
          legend.box.margin=margin(0,10,0,-10)) #change legend text font size
  
}
  
average_speedMAP[[1]]



