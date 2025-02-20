# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# DAY-NIGHT TRACKS MAP
# Creating list of maps of day/night tracks for all individuals
daynight_tracksMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  bounds <- st_bbox(bbox.buf.list[[i]])
  speed.list_sub <- speed.list[[i]]
  speed.list_sub <- st_transform(speed.list_sub, crs = 3857)
  me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
  bd_crop <- st_crop(bd, bounds)
  
  daynight_tracksMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    #geom_sf(data = bd_crop, fill = NA) +
    geom_sf(data = speed.list_sub, aes(color = day_night), show.legend = "line", 
            size = 0.3, alpha = 0.5) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    coord_sf(crs = 3857) +
    scale_color_manual(values = c(Day = "yellow", Night = "red")) +
    labs(color="Day/Night") + 
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Day/Night Tracks") + 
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

daynight_tracksMAP[[1]]

