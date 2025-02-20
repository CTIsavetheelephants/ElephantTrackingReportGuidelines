# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# POINTS BY SEASON MAPS
points_by_seasonMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  bounds <- st_bbox(bbox.buf.list[[i]])
  me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
  bd_crop <- st_crop(bd, bounds)
  
  points_by_seasonMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    #geom_sf(data = bd_crop, fill = NA) +
    geom_sf(data = m2, aes(color = season), alpha = 0.5, shape = 20, size = 0.8) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    coord_sf(crs = 3857) +
    labs(color="Season") + 
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Points by Season") + 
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
    
}

points_by_seasonMAP[[1]]
