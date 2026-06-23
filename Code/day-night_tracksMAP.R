source("Code/Mapping_setup.R")

##===========================================================================##
## DAY / NIGHT TRACKS MAP
## Colors each track segment by whether the fix was recorded during the day
## or at night, using the thresholds set in Mapping_setup.R. One map per
## individual.
##===========================================================================##

daynight_tracksMAP <- list()

for (i in seq_along(ele_names)) {

  bounds    <- st_bbox(bbox.buf.list[[i]])
  me.rast   <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e         <- ext(me.rast)
  bd_crop   <- st_filter(bd, st_as_sfc(st_bbox(bounds)))
  speed_sub <- speed.list[[i]]

  daynight_tracksMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf(data = speed_sub, aes(color = day_night),
            show.legend = "line", linewidth = 0.4, alpha = 0.85) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_color_manual(
      name   = "Period",
      values = c(Day = "#FFB300", Night = "#1B2A6B")
    ) +
    ggtitle("Day / Night Tracks") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_daynight_tracks.png"),
    plot = daynight_tracksMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

daynight_tracksMAP[[1]]
