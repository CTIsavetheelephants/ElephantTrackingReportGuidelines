##===========================================================================##
## ANIMATIONS
## Produces animated GIFs of elephant movement tracks using two approaches:
##   1. moveVis — for all individuals or any individual over a full dataset
##   2. gganimate — for a single individual over a focused time window
##
## Run Mapping_setup.R before this script.
## Change the file paths and date filters marked with ** to match your data.
##===========================================================================##

#devtools::install_github("16EAGLE/moveVis") # install from GitHub if needed
library(moveVis)
library(move)
library(gganimate)
library(basemaps)

source("Code/Mapping_setup.R")

##===========================================================================##
## SECTION 1: ALL-INDIVIDUAL ANIMATION (moveVis)
##===========================================================================##

# Re-project for moveVis (uses UTM rather than Web Mercator for accuracy)
ele_anim <- ele_dataset %>%
  st_transform(crs = utm_crs) %>%
  arrange(name, timestamp_corrected) %>%
  mutate(
    x_coord = st_coordinates(.)[, 1],
    y_coord = st_coordinates(.)[, 2]
  )

m_move <- move(ele_anim$x_coord, ele_anim$y_coord, ele_anim$timestamp_corrected,
               proj = paste0("EPSG:", utm_crs), animal = ele_anim$name)

# Align all individuals to a common time grid (mean fix interval)
m_aligned <- align_move(m_move, res = "mean", unit = "hours", spaceMethod = "euclidean")

frames_all <- frames_spatial(
  m_aligned,
  map_type    = "topographic",
  map_service = "osm",
  alpha       = 0.5,
  trace_show  = TRUE
) %>%
  add_labels(x = "X", y = "Y") %>%
  add_scalebar() %>%
  add_timestamps(type = "label") %>%
  add_progress()

frames_all <- add_gg(frames_all, gg = expr(guides(linetype = "none")))

frames_all[[100]] # preview frame 100 before rendering

animate_frames(frames_all, out_file = "Outputs/allele_animations.gif")


##===========================================================================##
## SECTION 2: PER-INDIVIDUAL ANIMATIONS (moveVis)
##===========================================================================##

for (i in seq_along(ele_names)) {

  m_ind <- align_move(m_move[[i]], res = "mean", unit = "hours", spaceMethod = "euclidean")

  frames_ind <- frames_spatial(
    m_ind,
    map_type    = "streets",
    map_service = "osm",
    alpha       = 0.5,
    trace_show  = TRUE
  ) %>%
    add_labels(x = "X", y = "Y") %>%
    add_scalebar() %>%
    add_timestamps(type = "label") %>%
    add_progress()

  frames_ind <- add_gg(frames_ind, gg = expr(guides(linetype = "none")))
  frames_ind <- frames_ind[1:500] # trim to first 500 frames; adjust as needed

  animate_frames(
    frames_ind,
    out_file = paste0("Outputs/", ele_names[[i]], "_animation.gif")
  )

}


##===========================================================================##
## SECTION 3: SINGLE-INDIVIDUAL FOCUSED ANIMATION (gganimate)
## ** Customise the individual name, file path, and date window below
##===========================================================================##

# ** Change the CSV path, individual name, and date window to match your data
ind_data <- read.csv("Data/Movementdata/Samburu_May15toJuly152024.csv", header = TRUE) %>%
  dplyr::select(fixtime, geometry, region, country, sex, name, species) %>%
  filter(species == "elephant", name == "Armstrong") %>%  # ** change name
  st_as_sf(wkt = "geometry", crs = 4326) %>%
  mutate(
    timestamp_corrected = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = local_timezone),
    x = st_coordinates(st_transform(., crs = local_crs))[, 1],
    y = st_coordinates(st_transform(., crs = local_crs))[, 2]
  ) %>%
  st_transform(crs = local_crs) %>%
  arrange(name, timestamp_corrected) %>%
  # ** Change the date window below
  filter(
    timestamp_corrected > as.POSIXct("2024-06-15 00:00:00", tz = local_timezone),
    timestamp_corrected < as.POSIXct("2024-06-30 00:00:00", tz = local_timezone)
  )

bounds_ind <- st_bbox(ind_data) %>% st_as_sfc() %>% st_as_sf()
me.rast_ind <- basemap_terra(st_bbox(bounds_ind))

p <- ggplot() +
  geom_spatraster_rgb(data = me.rast_ind) +
  geom_path(data = ind_data, aes(x = x, y = y, group = name),
            alpha = 0.4, color = "#E84040", linewidth = 1.2) +
  geom_point(data = ind_data, aes(x = x, y = y),
             shape = 19, size = 2, color = "#E84040") +
  labs(x = NULL, y = NULL) +
  theme_dark() +
  theme(panel.grid = element_blank())

anim <- p +
  transition_reveal(along = timestamp_corrected) +
  ease_aes("linear") +
  ggtitle("Date: {frame_along}")

# ** Adjust nframes, fps, and dimensions as needed
final_anim <- animate(anim, nframes = 365, fps = 10, res = 150, width = 600, height = 800)
anim_save("Outputs/Armstrong_animation.gif", animation = final_anim)
