#devtools::install_github("16EAGLE/moveVis")
library(moveVis)
library(move)

# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/Mapping_setup_Thuma.R")


##---------------------------------------------------------------------------
ele_dataset <- ele_dataset %>% 
  mutate(x_coord = st_coordinates(.)[,1], y_coord = st_coordinates(.)[,2]) %>%
  arrange(name, timestamp_corrected)

ele_group1 <- c("Barack", "Diana", "F1", "Ndondwa", "Ubwana", "Omar al Bashir")
ele_dataset1 <- ele_dataset %>% filter(name %in% ele_group1)

ele_group2 <- c("Laz", "Chakuse")
ele_dataset2 <- ele_dataset %>% filter(name %in% ele_group2)

ele_group3 <- c("Namizimu")
ele_dataset3 <- ele_dataset %>% filter(name %in% ele_group3) %>% 
  filter(timestamp_corrected < as.POSIXct("2019-01-01 00:00:00", tz= "Etc/GMT-2"))


# Convert movement data to move object
m1 <- move(ele_dataset1$x_coord, ele_dataset1$y_coord, ele_dataset1$timestamp_corrected,
           proj = CRS("EPSG:20936"), animal = ele_dataset1$name)

newproj <- projection(m1)

m2 <- move(ele_dataset2$x_coord, ele_dataset2$y_coord, ele_dataset2$timestamp_corrected,
           proj = CRS("EPSG:20936"), animal = ele_dataset2$name)

m3 <- move(ele_dataset3$x_coord, ele_dataset3$y_coord, ele_dataset3$timestamp_corrected,
           proj = CRS("EPSG:20936"), animal = ele_dataset3$name)


##---------------------------------------------------------------------------
# Creating list of maps of average speed for all individuals
r_times <- as.POSIXct("2018-05-15 07:00:00")

for (i in 1:length(ele_names)){
  m <- align_move(m1, res = "mean", unit = "hours", spaceMethod = "euclidean")
  
  # create spatial frames with a OpenStreetMap watercolour map
  frames <- frames_spatial(m, map_type = "streets", map_service = "osm", 
                           r_times = r_times, alpha = 0.5) %>% 
    add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
    add_scalebar() %>% 
    add_timestamps(type = "label") %>% 
    add_progress()
  
  #frames[[100]] # preview one of the frames, e.g. the 100th frame
  
  # animate frames
  animate_frames(frames, out_file = paste0("Data/", "Thuma_elephants_group1", "_animations.gif", collapse = ""))
  
}

##---------------------------------------------------------------------------
# Creating list of maps of average speed for all individuals
r_times <- as.POSIXct("2018-05-15 07:00:00")

m <- align_move(m2, res = 20, unit = "hours", spaceMethod = "euclidean")
  
# create spatial frames with a OpenStreetMap watercolour map
frames <- frames_spatial(m, map_type = "streets", map_service = "osm", 
                         r_times = r_times, alpha = 0.5,
                         path_colours = c("red", "blue"),
                         tail_size = 0.8, tail_length = 8) %>% 
  add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
  add_scalebar() %>% 
  add_timestamps(type = "label") %>% 
  add_progress()

frames <- add_gg(frames, gg= expr(guides(linetype = FALSE) ))
  
#frames[[100]] # preview one of the frames, e.g. the 100th frame
  
# animate frames
animate_frames(frames, out_file = paste0("Data/", "Thuma_Laz_Chakuse", "_animations_FAST.gif", collapse = ""))
  


##---------------------------------------------------------------------------
# Creating list of maps of average speed for all individuals
r_times <- as.POSIXct("2018-05-15 07:00:00")

m <- align_move(m3, res = 20, unit = "hours", spaceMethod = "euclidean")

# create spatial frames with a OpenStreetMap watercolour map
frames <- frames_spatial(m, map_type = "streets", map_service = "osm", 
                         r_times = r_times, alpha = 0.5) %>% 
  add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
  add_scalebar() %>% 
  add_timestamps(type = "label") %>% 
  add_progress()

#frames[[100]] # preview one of the frames, e.g. the 100th frame

# animate frames
animate_frames(frames, out_file = paste0("Data/Animations/", "Thuma_elephants_group3", "_animations.gif", collapse = ""))


##---------------------------------------------------------------------------
# Creating list of maps of average speed for all individuals
r_times <- as.POSIXct("2018-05-15 07:00:00")

m <- align_move(m4, res = 20, unit = "hours", spaceMethod = "euclidean")

# create spatial frames with a OpenStreetMap watercolour map
frames <- frames_spatial(m, map_type = "streets", map_service = "osm", 
                          r_times = r_times, alpha = 0.5) %>% 
  add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
  add_scalebar() %>% 
  add_timestamps(type = "label") %>% 
  add_progress()
  
#frames[[100]] # preview one of the frames, e.g. the 100th frame
  
# animate frames
animate_frames(frames, out_file = paste0("Data/Animations/", "Thuma_elephants_group4", 
                                         "_animations.gif", collapse = "")) 


  

