# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# INDIVIDUAL ELEPHANT IN STUDY AREA MAP
mx.cat <- length(mt_track_data(m1)$name)

# Creating list of maps identifying each individuals location in broader landscape
ele_in_studyareaMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  bounds <- st_bbox(box_buf_move)
  speed.list_sub <- speed.list[[i]]
  speed.list_sub <- st_transform(speed.list_sub, crs = 3857)
  me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
  bounds_ind <- bbox.buf.list[[i]]
  #bd_crop <- st_crop(bd, bounds)

  ele_in_studyareaMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = speed.list_sub, color = "red") +
    geom_sf(data = bounds_ind, color = "red", fill = NA, linewidth = 0.5) +
    coord_sf(crs = 3857) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle(mt_track_data(m1)$name[[i]]) +
    labs(fill = "Tracks") + 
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
    
    
ele_in_studyareaMAP[[1]] # Change number in bracket to walk through each individual elephant's map


