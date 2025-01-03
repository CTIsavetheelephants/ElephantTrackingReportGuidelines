# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

source("Code/Mapping_setup.R") # For specific projects (e.g., South Sudan) that the CTI has coded, please see your project folder and source that Mapping setup script instead

# For generating MCPs
source("Code/mcp.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Creating list of maps of MCPs for all individuals
seasonal_mcpMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  bounds <- st_bbox(bbox.buf.list[[i]])
  mcp.list_sub <- mcp.list[[i]]
  me.rast <- basemap_terra(bounds)
  bd_crop <- st_crop(bd, bounds)
  
  seasonal_mcpMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    geom_sf(data = mcp.list_sub, aes(fill = Season, color = Season), alpha=0.2) +
    labs(color="Season") + 
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Seasonal Home Range") + 
    theme(plot.title = element_text(size=10),
          plot.margin = unit(c(0,0,0,0), "lines")) +  
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
          legend.key.height = unit(0.5, 'cm'), #change legend key height
          legend.key.width = unit(0.5, 'cm'), #change legend key width
          legend.title = element_text(size=6), #change legend title font size
          legend.text = element_text(size=6)) #change legend text font size
  
}

seasonal_mcpMAP[[1]]

