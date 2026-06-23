source("Code/Mapping_setup.R")

##===========================================================================##
## INDIVIDUAL ELEPHANT TRACKS MAP
## Shows all elephants' full trajectories on a single map, colored by
## individual identity. Useful for a population-level overview.
## To show only a subset, replace m1_lines with m1_lines[c(1:3), ].
##===========================================================================##

bounds    <- st_bbox(box_buf_move)
me.rast   <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
e         <- ext(me.rast)
bd_crop   <- st_filter(bd, st_as_sfc(st_bbox(bounds)))

individual_elephant_tracksMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
  geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
  geom_sf(data = m1_lines, aes(color = name), linewidth = 0.5, alpha = 0.85) +
  coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
  labs(color = "Individual") +
  ggtitle("Tracks by Individual") +
  map_scalebar + map_northarrow + map_axes + map_theme

individual_elephant_tracksMAP

ggsave(
  filename = "Outputs/individual_elephant_tracks.png",
  plot = individual_elephant_tracksMAP, height = 7, width = 8, dpi = 300
)
