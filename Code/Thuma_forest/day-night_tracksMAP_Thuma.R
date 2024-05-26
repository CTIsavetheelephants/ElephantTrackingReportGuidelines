# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# DAY-NIGHT TRACKS MAP
# Creating list of maps of speed for all individuals
daynight_tracksMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  speed.list_sub <- speed.list[[i]]
  bounds <- st_bbox(bbox.buf.list[[i]])
  daynight_tracksMAP[[i]] <- tm_shape(hill_single_large, bbox = bounds,
                                       raster.downsample = TRUE)+
    tm_raster(palette = "-Greys", legend.show = FALSE, n = 10) + 
    tm_shape(st_make_valid(bd)) + tm_borders() +
    tm_shape(dsfr_boundary) + tm_borders(lwd = 2) +
    tm_shape(st_make_valid(speed.list_sub)) + tm_lines(col = "day_night", style = "cat", 
                                                       lwd = 2,
                                                       title.col = "Day-Night Tracks",
                                                       breaks = c("Day","Night"),
                                                       palette = c("yellow","red"),
                                                       legend.col.reverse = TRUE) +
    tm_legend(position = c("right", "bottom"), 
              frame = TRUE,
              bg.color="white", legend.text.size = 0.5,
              legend.title.size = 0.8) +
    tm_layout(asp = 0, title = "Day vs Night Movements", title.position = c("left", "top"),
              title.size = 0.9) +
    tm_add_legend(type = "line", 
                  col = c("black"),
                  lwd = c(2),
                  labels = c("Forest Reserve"))
}

daynight_tracksMAP[[3]] # Change number in bracket to walk through each individual elephant's map

rm(speed.list_sub);rm(bounds)

