##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# PROPORTION NIGHTTIME MOVEMENT PER GRID CELL MAPS
template_raster_2 <- aggregate(template_raster, fact=2, fun = "mean") # Change the "fact" to increase or decrease grid cell size
sf_use_s2(FALSE)

prop.night.list <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  # First create a raster counting all gps location per grid cell
  point.dens <- terra::rasterize(vect(m2), template_raster_2, fun = "sum", background = NA)
  #point.dens
  
  # Subset by night and day and creat a raster counting only night gps locations per grid cell
  m2_night <- m2 %>% filter(day_night == "Night")
  point.dens.night <- terra::rasterize(vect(m2_night), template_raster_2, fun = "sum", background = NA)
  #point.dens.night
  
  # Divide the two
  prop.night.list[[i]] <- point.dens.night/point.dens
  
}

# Create a list of maps
proportion_nighttime_movementMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  # Layers and basemaps
  bounds <- st_bbox(bbox.buf.list[[i]])
  prop.night.list_sub <- crop(prop.night.list[[i]], bounds)
  me.rast <- map.list[[i]]
  bd_crop <- st_crop(bd, me.rast)
  
  proportion_nighttime_movementMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA) +
    geom_spatraster(data = prop.night.list_sub) +
    geom_sf_text(data = bd_crop, aes(label = Name), size = 2) +
    coord_sf(crs = 3857) +
    scale_fill_viridis(discrete = FALSE, na.value = NA, direction = -1) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Proportion of Nighttime Movement") +
    labs(fill = "Proportion Night") + 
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

proportion_nighttime_movementMAP[[1]]
