devtools::install_github("16EAGLE/moveVis")
library(moveVis)
library(move)

# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")
source("Code/Mapping_setup.R")


##---------------------------------------------------------------------------
ele_dataset <- ele_dataset %>% 
  mutate(x_coord = st_coordinates(.)[,1], y_coord = st_coordinates(.)[,2]) %>%
  arrange(name, timestamp_eat)


# Convert movement data to move object
m1 <- move(ele_dataset$x_coord, ele_dataset$y_coord, ele_dataset$timestamp_eat,
           proj = CRS("EPSG:21037"), animal = ele_dataset$name)

newproj <- projection(m1)


##---------------------------------------------------------------------------
# Creating list of maps of average speed for all individuals
studyarea_crop_list <- list()

for (i in 1:length(ele_names)) {
  hill_single_crop <- crop(hill_single_large, bbox.buf.list[[i]])
  studyarea_crop_list[[i]] <- raster(project(hill_single_crop, newproj))
}

#plot(studyarea_crop_list[[5]]) # Change number in bracket to walk through each individual elephant's map

r_times <- as.POSIXct("2018-05-15 07:00:00")

for (i in 1:length(ele_names)){
  m <- align_move(m1[[i]], res = "mean", unit = "hours", spaceMethod = "euclidean")
  
  # create spatial frames with a OpenStreetMap watercolour map
  frames <- frames_spatial(m, r_list = studyarea_crop_list[[i]], r_times = r_times, r_type = "gradient",alpha = 0.5) %>% 
    add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
    add_scalebar() %>% 
    add_timestamps(type = "label") %>% 
    add_progress()
  
  #frames[[100]] # preview one of the frames, e.g. the 100th frame
  
  # animate frames
  animate_frames(frames, out_file = paste0("Data/", ele_names[[i]], "_animations.gif", collapse = ""))
  
}



