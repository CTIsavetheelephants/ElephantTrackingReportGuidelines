# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

rescale <- function(x) (x-minmax(rast(x))[[1]])/(minmax(rast(x))[[2]] - minmax(rast(x))[[1]]) * 100

#---------------------------------------------------------------------------
#---------------------------------------------------------------------------
# HOME RANGE/UTILIZATION DISTRIBUTION MAPS
# Estimating home range using AKDE
ud.list <- list()

for (i in 1:1:length(mt_track_data(m1)$name)) {
  m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[i])
  mt_track_id(m2) <- NULL # converts to just an sf object
  m2 <- m2 %>% mutate(name = sort(mt_track_data(m1)$name)[i]) # have to add individual id back in
  
  # First: Kernel home range for each individual
  m2_spat <- as(m2, "Spatial") # first convert to spatialpointsdataframe to use kernelUD
  m2_spat <- m2_spat[,"name"] # including only unique id
  m2_spat_ud <- kernelUD(m2_spat, h = "href", extent = 0.5, grid = 300) # increase grid for finer resolution
  
  m2_spat_ud_rast <- raster(estUDm2spixdf(m2_spat_ud))
  m2_spat_ud_rast[m2_spat_ud_rast < 0.000000000005] <- NA
  m2_spat_ud_rast <- rescale(m2_spat_ud_rast) # for easier plotting
  
  ud.list[[i]] <- m2_spat_ud_rast
}
plot(ud.list[[3]]) # visualize 


# Creating list of maps of utilization distributions for all individuals
utilization_distributionMAP <- list()

for (i in 1:length(mt_track_data(m1)$name)) {
  ud.list_sub <- ud.list[[i]]
  bounds <- st_bbox(bbox.buf.list[[i]])
  n <- names(ud.list_sub)
  high_val <- range(values(ud.list[[i]]), na.rm = TRUE)[2]
  mid_val <- median(values(ud.list[[i]]), na.rm = TRUE)
  utilization_distributionMAP[[i]] <- tm_shape(hill_single_large, bbox = bounds,
                                                   raster.downsample = TRUE)+
    tm_raster(palette = "-Greys", legend.show = FALSE, n = 10) + 
    tm_shape(st_make_valid(bd)) + tm_borders() +
    tm_shape(dsfr_boundary) + tm_borders(lwd = 2) +
    tm_shape(ud.list_sub) + tm_raster(col = n,
                                      palette = "-RdYlGn",
                                      title = "Probability of Use",
                                      style = "cont",
                                      breaks = c(0,high_val), # can add mid value here also
                                      labels = c("Low","High"), alpha = 0.7,
                                      legend.reverse = TRUE) +
    tm_legend(position = c("right", "bottom"), 
              frame = TRUE,
              bg.color="white", legend.text.size = 0.5,
              legend.title.size = 0.8) +
    tm_layout(title = "Estimated Probability of Use", title.position = c("left", "top"),
              title.size = 0.9) +
    tm_add_legend(type = "line", 
                  col = c("black"),
                  lwd = c(2),
                  labels = c("Forest Reserve"))
}

utilization_distributionMAP[[3]] # Change number in bracket to walk through each individual elephant's map

rm(m2_spat);rm(m2);rm(m2_spat_ud);rm(m2_spat_ud_rast);rm(ud.list_sub);rm(high_val);
rm(mid_val);rm(bounds)


