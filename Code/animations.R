#devtools::install_github("16EAGLE/moveVis") #may need to install
library(moveVis)
library(move)
library(gganimate)

# Needed functions - **change the source script path name to location on your computer
source("Code/Mapping_setup.R")


##---------------------------------------------------------------------------
ele_dataset <- ele_dataset %>%
  st_transform(., crs = 32637) %>% # please change the crs number to the epsg code for your area (go here to search: https://spatialreference.org/explorer.html)
  arrange(name, timestamp_corrected) %>%
  mutate(x_coord = st_coordinates(.)[,1], y_coord = st_coordinates(.)[,2])

# Convert movement data to move object
m1 <- move(ele_dataset$x_coord, ele_dataset$y_coord, ele_dataset$timestamp_corrected,
           proj = "EPSG:32637", animal = ele_dataset$name)



##---------------------------------------------------------------------------
# Creating one map of average speed for all individuals together
r_times <- as.POSIXct("2018-05-15 07:00:00")

# Change res to numeric value like 20 or higher to help with R memory issues 
m <- align_move(m1, res = "mean", unit = "hours", spaceMethod = "euclidean")

# create spatial frames with a OpenStreetMap watercolour map
frames <- frames_spatial(m, map_type = "topographic", map_service = "osm", 
                         alpha = 0.5, trace_show = TRUE) %>% 
  add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
  add_scalebar() %>% 
  add_timestamps(type = "label") %>% 
  add_progress()

frames <- add_gg(frames, gg = expr(guides(linetype = "none")))
  
frames[[100]] # preview one of the frames, e.g. the 100th frame
  
# animate frames; add in fps = 1 to slow down the animation (or 1.5 or 2)
animate_frames(frames, out_file = "allele_samburu_animations.gif")
  


##---------------------------------------------------------------------------
r_times <- as.POSIXct("2018-05-15 07:00:00")

for (i in 1:length(ele_names)){
  m <- align_move(m1[[3]], res = "mean", unit = "hours", spaceMethod = "euclidean")
  
  # create spatial frames with a OpenStreetMap watercolour map
  frames <- frames_spatial(m, map_type = "streets", map_service = "osm",
                           alpha = 0.5, trace_show = TRUE) %>% 
    add_labels(x = "X", y = "Y") %>% # add some customizations, such as axis labels
    add_scalebar() %>% 
    add_timestamps(type = "label") %>% 
    add_progress()
  
  frames <- add_gg(frames, gg = expr(guides(linetype = "none")))
  
  frames <- frames[c(1:500)] # preview one of the frames, e.g. the 100th frame
  
  # animate frames
  animate_frames(frames, out_file = paste0("Data/", ele_names[[i]], "_animations.gif", collapse = ""))
  
}

##---------------------------------------------------------------------------
# Another option focusing on one individual
armstrong <- read.csv("Data/Movementdata/Samburu_May15toJuly152024.csv", header = TRUE) %>%
  dplyr::select(fixtime, geometry, region, country, sex, name, species) %>%
  filter(species == "elephant", sex == "male", name == "Armstrong") %>%
  st_as_sf(wkt = "geometry", crs = 4326) %>%
  mutate(timestamp_corrected = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi")) %>%
  mutate(lon = st_coordinates(.)[,1], lat = st_coordinates(.)[,2]) %>%
  dplyr::arrange(name, fixtime) %>%
  dplyr::rename(id = name) %>%
  dplyr::distinct(id, lon, lat, timestamp_corrected, .keep_all = TRUE) %>%
  st_transform(., crs = 3857) %>%
  mutate(x = st_coordinates(.)[,1], y = st_coordinates(.)[,2]) %>%
  filter(timestamp_corrected > as.POSIXct("2024-06-15 00:00:00", tz="Africa/Nairobi")) %>%
  filter(timestamp_corrected < as.POSIXct("2024-06-30 00:00:00", tz="Africa/Nairobi")) %>%
  mutate(time_reduced = as.POSIXct(format(as.POSIXct(timestamp_corrected, format = '%m/%d/%Y %H:%M:%S'), format = '%m/%d/%Y %H:%M'), format = '%m/%d/%Y %H:%M'))

box_buf_armstrong <- st_bbox(armstrong) %>% 
  st_as_sfc() %>%
  st_as_sf() 

bounds <- st_bbox(box_buf_armstrong)
me.rast <- basemap_terra(bounds)

p <- ggplot()+
  geom_spatraster_rgb(data = me.rast) +
  
  # lines and points
  geom_path(data = armstrong, 
            aes(x=x,y=y,group=id), 
            alpha = 0.3, color = "red", linewidth = 1.5)+
  geom_point(data = armstrong, 
             aes(x=x,y=y,group=id),
             shape=19, size = 2, color = "red")+
  labs(x=NULL, y=NULL)+
  theme_dark()+
  theme(panel.grid = element_blank())
p


anim = p + 
  transition_reveal(along = timestamp_corrected)+
  ease_aes('linear')+
  ggtitle("Date: {frame_along}")

animate(anim, nframes = 365, fps = 10, res = 150, , width = 600, height = 800)
anim_save("Data/Armstrong_animation.gif", animation = animate(anim, nframes = 365, fps = 10, res = 150, , width = 600, height = 800))
