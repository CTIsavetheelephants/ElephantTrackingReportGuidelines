# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

source("Code/Mapping_setup.R") # For specific projects (e.g., South Sudan) that the CTI has coded, please see your project folder and source that Mapping setup script instead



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
  me.rast <- basemap_terra(bounds)
  bounds_ind <- bbox.buf.list[[i]]
  #bd_crop <- st_crop(bd, bounds)

  ele_in_studyareaMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = speed.list_sub, color = "red") +
    geom_sf(data = bounds_ind, color = "red", fill = NA, linewidth = 1) +
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle(mt_track_data(m1)$name[[i]]) +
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
    
    
ele_in_studyareaMAP[[3]] # Change number in bracket to walk through each individual elephant's map


