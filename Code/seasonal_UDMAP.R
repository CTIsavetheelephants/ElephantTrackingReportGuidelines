#---------------------------------------------------------------------------
#---------------------------------------------------------------------------
# HOME RANGE/UTILIZATION DISTRIBUTION MAPS
# Estimating home range using KDE
hr.list <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  m2 <- m2 %>% mutate(name = sort(mt_track_data(m1)$name)[i]) # have to add individual id back in
  
  m2_wet <- m2 %>% filter(season == "wet")
  m2_dry <- m2 %>% filter(season == "dry")
  
  # First: Kernel home range for each individual
  m2_spat_wet <- as(m2_wet, "Spatial") # first convert to spatialpointsdataframe to use kernelUD
  m2_spat_wet <- m2_spat_wet[,"name"] # including only unique id
  m2_spat_wet <- kernelUD(m2_spat_wet, h = "href", extent = 0.8, grid = 100) # increase grid for finer resolution
  
  homerange_wet <- st_as_sf(getverticeshr(m2_spat_wet, percent = 90))
  
  m2_spat_dry <- as(m2_dry, "Spatial") # first convert to spatialpointsdataframe to use kernelUD
  m2_spat_dry <- m2_spat_dry[,"name"] # including only unique id
  m2_spat_dry <- kernelUD(m2_spat_dry, h = "href", extent = 0.5, grid = 100) # increase grid for finer resolution
  
  homerange_dry <- st_as_sf(getverticeshr(m2_spat_dry, percent = 90))
  
  hr <- rbind(homerange_dry, homerange_wet) %>%
    mutate(Season = c("Dry", "Wet"))
  
  hr.list[[i]] <- hr
}


# Creating list of maps of utilization distributions for all individuals
seasonal_UDMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  bounds <- bbox.buf.list[[i]]
  me.rast <- map.list[[i]]
  bd_crop <- st_crop(bd, me.rast)
  
  seasonal_UDMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA) +
    geom_sf(data = hr.list[[i]], aes(fill = Season), alpha = 0.5, show.legend = "polygon") +
    geom_sf_text(data = bd_crop, aes(label = Name), size = 2) +
    coord_sf(crs = 3857) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Seasonal Home Range") + 
    theme_classic() +
    theme(plot.title = element_text(size=10, margin=margin(0,0,-5,10))) + 
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 6),
          axis.text.y = element_text(size = 6)) +
    theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
          legend.key.height = unit(0.5, 'cm'), #change legend key height
          legend.key.width = unit(0.5, 'cm'), #change legend key width
          legend.title = element_text(size=8), #change legend title font size
          legend.text = element_text(size=6),
          legend.margin=margin(0,0,0,0),
          legend.box.margin=margin(0,10,0,-10))
  
}

seasonal_UDMAP[[10]]

