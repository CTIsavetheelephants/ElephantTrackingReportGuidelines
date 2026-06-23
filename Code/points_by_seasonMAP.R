source("Code/Mapping_setup.R")

##===========================================================================##
## POINTS BY SEASON MAP
## Plots each GPS fix as a point colored by season (Wet / Dry), using the
## season definitions set in Mapping_setup.R. One map per individual.
##===========================================================================##

points_by_seasonMAP <- list()

for (i in seq_along(ele_names)) {

  m2      <- m1 %>% filter(name == ele_names[i])
  bounds  <- st_bbox(bbox.buf.list[[i]])
  me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e       <- ext(me.rast)
  bd_crop <- st_filter(bd, st_as_sfc(st_bbox(bounds)))

  points_by_seasonMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf(data = m2, aes(color = season), shape = 20, size = 0.8, alpha = 0.7) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_color_manual(
      name   = "Season",
      values = c(Wet = "#3498DB", Dry = "#E67E22")
    ) +
    ggtitle("Points by Season") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_points_by_season.png"),
    plot = points_by_seasonMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

points_by_seasonMAP[[1]]
