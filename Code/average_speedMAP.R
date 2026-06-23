source("Code/Mapping_setup.R")

##===========================================================================##
## AVERAGE SPEED PER GRID CELL MAP
## Rasterizes GPS fixes onto a coarsened grid and colors each cell by the
## mean speed of all fixes within it. One map per individual.
##===========================================================================##

# Coarsen the template raster by a factor of 2 to create visible grid cells.
# Increase fact for larger cells (faster); decrease for finer detail.
template_coarse <- aggregate(template_raster, fact = 2, fun = "mean")

# Rasterize each individual's fixes onto the coarsened grid
speed.raster.list <- lapply(seq_along(ele_names), function(i) {
  m2 <- m1 %>%
    filter(name == ele_names[i]) %>%
    { mt_track_id(.) <- NULL; . }
  terra::rasterize(vect(m2), template_coarse, field = "speed", fun = "mean", background = NA)
})


# --- Map each individual's average speed raster ---
average_speedMAP <- list()

for (i in seq_along(ele_names)) {

  bounds      <- st_bbox(bbox.buf.list[[i]])
  me.rast     <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e           <- ext(me.rast)
  bd_crop     <- st_filter(bd, st_as_sfc(st_bbox(bounds)))
  speed_rast  <- project(crop(speed.raster.list[[i]], bounds), paste0("epsg:", local_crs))

  average_speedMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_spatraster(data = speed_rast) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_fill_viridis_c(
      option   = "plasma",
      name     = "Avg Speed\n(km/hr)",
      na.value = "transparent",
      alpha    = 0.85
    ) +
    ggtitle("Average Speed per Grid Cell") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_average_speed.png"),
    plot = average_speedMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

average_speedMAP[[1]]
