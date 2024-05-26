##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# AVERAGE SPEED PER GRID CELL MAPS
# Use the hillshade raster as the grid to summarize speed
template_raster <- hill_single_large
values(template_raster) <- 0
names(template_raster) <- "layer"
template_raster <- aggregate(template_raster, fact=3) # Change the "fact" to increase or decrease grid cell size


speed.raster.list <- list()

for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  #m2$speed <- drop_units(m2$speed)
  
  speed.raster.list[[i]] <- terra::rasterize(vect(m2), template_raster, field = "speed_quantile",  
                                             fun = "mean", background = NA)
  
}

# Getting the max and median average speed across all individuals to create unified scale
high_val <- max(unlist(lapply(speed.raster.list, FUN = function (x) {
  range(values(x), na.rm = TRUE)[2]
})))

mid_val <- median(unlist(lapply(speed.raster.list, FUN = function (x) {
  median(values(x), na.rm = TRUE)
})))


# Creating list of maps of average speed for all individuals
average_speedMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  speed.raster.list_sub <- speed.raster.list[[i]]
  bounds <- st_bbox(bbox.buf.list[[i]])
  average_speedMAP[[i]] <- tm_shape(hill_single_large, bbox = bounds,
                                        raster.downsample = TRUE)+
    tm_raster(palette = "-Greys", legend.show = FALSE, n = 10) + 
    tm_shape(bd) + tm_borders() +
    tm_shape(dsfr_boundary) + tm_borders(lwd = 2) +
    tm_shape(speed.raster.list_sub) + tm_raster(col = "mean",
                                                palette = c("lightgreen","yellow","red"),
                                                title = "Speed Percentile (km/hr)",
                                                style = "cont",
                                                breaks = c(0,mid_val,high_val),
                                                legend.reverse = TRUE) +
    tm_legend(position = c("right", "bottom"), 
              frame = TRUE,
              bg.color="white", legend.text.size = 0.5,
              legend.title.size = 0.8) +
    tm_layout(asp = 0, title = "Average Speed per Grid Cell", 
              title.position = c("left", "top"),
              title.size = 0.9) +
    tm_add_legend(type = "line", 
                  col = c("black"),
                  lwd = c(2),
                  labels = c("Forest Reserve"))
}

average_speedMAP[[1]] # Change number in bracket to walk through each individual elephant's map

rm(m2);rm(high_val);rm(mid_val);rm(bounds);rm(speed.raster.list_sub);rm(template_raster)

