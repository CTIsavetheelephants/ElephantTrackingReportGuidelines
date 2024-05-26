devtools::install_github("16EAGLE/moveVis")
library(moveVis)
library(move)

# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")
source("Code/Mapping_setup_SSudan.R")


##---------------------------------------------------------------------------
ele_dataset2 <- read.csv("Data/SSudan_all_elephants.csv", header = TRUE)

ele_dataset <- ele_dataset %>% 
  mutate(x_coord = st_coordinates(.)[,1], y_coord = st_coordinates(.)[,2]) %>%
  arrange(name, timestamp_eat) %>% filter(name %in% unique(ele_dataset2$ID))


# Convert movement data to move object
m1 <- move(ele_dataset$x_coord, ele_dataset$y_coord, ele_dataset$timestamp_eat,
           proj = CRS("EPSG:21037"), animal = ele_dataset$name)

newproj <- projection(m1)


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
  animate_frames(frames, out_file = paste0("Data/", "all_SSD_elephants3", "_animations.gif", collapse = ""))
  
}


