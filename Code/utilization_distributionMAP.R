# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

source("Code/Mapping_setup.R") # For specific projects (e.g., South Sudan) that the CTI has coded, please see your project folder and source that Mapping setup script instead

rescale <- function(x) (x-minmax(rast(x))[[1]])/(minmax(rast(x))[[2]] - minmax(rast(x))[[1]]) * 100

#---------------------------------------------------------------------------
#---------------------------------------------------------------------------
# HOME RANGE/UTILIZATION DISTRIBUTION MAPS
# Estimating home range using KDE
ud.list <- list()

for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  m2 <- m2 %>% mutate(name = sort(mt_track_data(m1)$name)[i]) # have to add individual id back in
  
  # First: Kernel home range for each individual
  m2_spat <- as(m2, "Spatial") # first convert to spatialpointsdataframe to use kernelUD
  m2_spat <- m2_spat[,"name"] # including only unique id
  m2_spat_ud <- kernelUD(m2_spat, h = "href", extent = 0.5, grid = 500) # increase grid for finer resolution
  
  m2_spat_ud_rast <- raster(estUDm2spixdf(m2_spat_ud))
  m2_spat_ud_rast[m2_spat_ud_rast < 0.005] <- NA
  m2_spat_ud_rast <- rescale(m2_spat_ud_rast) # for easier plotting
  
  names(m2_spat_ud_rast) <- "layer"
  
  ud.list[[i]] <- m2_spat_ud_rast
}


plot(ud.list[[1]]) # visualize 


# Creating list of maps of utilization distributions for all individuals
utilization_distributionMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  
  bounds <- st_bbox(bbox.buf.list[[i]])
  ud.list_sub <- rast(ud.list[[i]])
  ud.list_sub <- crop(ud.list_sub, bounds)
  me.rast <- basemap_terra(bounds)
  bd_crop <- st_crop(bd, bounds)

  utilization_distributionMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
    geom_spatraster(data = ud.list_sub) +
    scale_fill_gradientn(na.value = "transparent", 
                         colours = alpha(c("palegreen", "springgreen4", "gold", "red","#7F0000"), 0.5)) +
    labs(fill="Probability of Use") + 
    annotation_scale(location = "bl",
                     pad_x = unit(2.5, "cm"), width_hint = 0.2) +
    ggtitle("Home Range") + 
    theme(plot.title = element_text(size=10),
          plot.margin = unit(c(0,0,0,0), "lines")) +  
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
          legend.key.height = unit(0.5, 'cm'), #change legend key height
          legend.key.width = unit(0.5, 'cm'), #change legend key width
          legend.title = element_text(size=6), #change legend title font size
          legend.text = element_text(size=6)) #change legend text font size
  
}

utilization_distributionMAP[[1]]

