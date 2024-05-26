# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# POINTS BY SEASON MAPS
points_by_seasonMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # convert to just sf object
  bounds <- st_bbox(bbox.buf.list[[i]])
  points_by_seasonMAP[[i]] <- tm_shape(hill_single_large, bbox = bounds,
                                           raster.downsample = TRUE)+
    tm_raster(palette = "-Greys", legend.show = FALSE, n = 10) + 
    tm_shape(st_make_valid(bd)) + tm_borders() +
    tm_shape(dsfr_boundary) + tm_borders(lwd = 2) +
    tm_shape(st_make_valid(m2)) + tm_dots(col = "season", 
                                          size = 0.08, alpha = 0.5,
                                          labels = c("Dry", "Wet"),
                                          palette=c(wet='blue', dry='yellow'),
                                          title = "Season") +
    tm_legend(inner.margins=c(.02,.03, .02, .01), legend.outside = FALSE,
              legend.position = c("right", "bottom"),
              bg.color = "white", legend.text.size = 0.5,
              legend.title.size = 0.8, frame = TRUE) +
    tm_layout(asp = 0, title = "Fixes per Season", title.position = c("left", "top"),
              title.size = 0.9) +
    tm_add_legend(type = "line", 
                  col = c("black"),
                  lwd = c(2),
                  labels = c("Forest Reserve"))
}

points_by_seasonMAP[[3]] # Change number in bracket to walk through each individual elephant's map

rm(m2);rm(bounds)
