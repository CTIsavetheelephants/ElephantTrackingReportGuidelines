source("Code/Mapping_setup.R")

##===========================================================================##
## INDIVIDUAL IN STUDY AREA MAP
## Shows each elephant's tracks within the full study area extent, with a
## bounding box highlighting that individual's range. Useful for quickly
## locating each individual relative to the broader landscape.
## One map per individual.
##===========================================================================##

ele_in_studyareaMAP <- list()

for (i in seq_along(ele_names)) {

  bounds      <- st_bbox(box_buf_move)
  me.rast     <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e           <- ext(me.rast)
  speed_sub   <- speed.list[[i]]
  ind_bbox    <- bbox.buf.list[[i]]

  ele_in_studyareaMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = speed_sub, color = "#E84040", linewidth = 0.3, alpha = 0.8) +
    geom_sf(data = ind_bbox, color = "#E84040", fill = NA, linewidth = 0.6) +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    ggtitle(ele_names[[i]]) +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_in_studyarea.png"),
    plot = ele_in_studyareaMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

ele_in_studyareaMAP[[1]]
