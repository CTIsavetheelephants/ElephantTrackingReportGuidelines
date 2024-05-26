# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

##---------------------------------------------------------------------------
box_buf_fr2 <- st_bbox(m1) %>% 
  st_as_sfc() %>%
  st_as_sf() %>% st_buffer(., dist = 5000)


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# INDIVIDUAL ELEPHANT IN STUDY AREA MAP
mx.cat <- length(mt_track_data(m1)$name)
tmap_mode("plot")
tmap_options(max.categories = mx.cat)

# Creating list of maps identifying each individuals location in broader landscape
ele_in_studyareaMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  m1_lines_sub <- m1_lines[i,]
  bounds <- st_bbox(box_buf_fr2)
  ele_in_studyareaMAP[[i]] <- tm_shape(hill_single_large, bbox = bounds,
                                       raster.downsample = TRUE)+
    tm_raster(palette = "-Greys", legend.show = FALSE, n = 10) + 
    tm_shape(st_make_valid(bd)) + tm_borders() +
    tm_shape(dsfr_boundary) + tm_borders(lwd = 2) +
    #tm_shape(bbox.buf.list[[i]]) + tm_borders(lwd = 3, col = "red") +
    tm_shape(st_make_valid(m1_lines_sub)) + tm_lines(col = "maroon") +
    tm_scale_bar(text.size = 0.6,just = 0, width = 0.2) +
    tm_compass(position = c("left", "bottom"), size = 1) +
    tm_legend(position = c("right", "top"), 
              frame = TRUE,
              bg.color="white", legend.text.size = 0.5,
              legend.title.size = 0.8) +
    tm_layout(asp = 0, title = ele_names[[i]], 
              title.position = c("left", "top"),
              title.size = 0.9)+
    tm_add_legend(type = "line", 
                  col = c("maroon", "black"),
                  lwd = c(2),
                  labels = c("GPS Tracks", "Forest Reserve"))
}

ele_in_studyareaMAP[[3]] # Change number in bracket to walk through each individual elephant's map

rm(m1_lines_sub);rm(bounds)

