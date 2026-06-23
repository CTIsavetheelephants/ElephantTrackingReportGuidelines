source("Code/Mapping_setup.R")

##===========================================================================##
## SPEED SEGMENTS MAP
## Shows movement speed along each GPS track segment, colored from low (cool)
## to high (warm). One map per individual.
##===========================================================================##

speed_segmentsMAP <- list()

for (i in seq_along(ele_names)) {

  bounds        <- st_bbox(bbox.buf.list[[i]])
  me.rast       <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e             <- ext(me.rast)
  bd_crop       <- st_filter(bd, st_as_sfc(st_bbox(bounds)))
  speed_sub     <- speed.list[[i]]

  speed_segmentsMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf(data = speed_sub, aes(color = speed), linewidth = 0.4, alpha = 0.8) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_color_viridis_c(
      option    = "plasma",
      name      = "Speed\n(km/hr)",
      na.value  = "transparent"
    ) +
    ggtitle("Track Speed") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_speed_segments.png"),
    plot = speed_segmentsMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

speed_segmentsMAP[[1]]
