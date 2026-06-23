source("Code/Mapping_setup.R")

##===========================================================================##
## HISTORICAL VS. CURRENT TRACKS MAP
## Colors track segments by whether they fall before or after the cutoff date
## set in Mapping_setup.R (historical_cutoff). Shows all individuals on one
## map — useful for comparing range shifts over time.
##===========================================================================##

# The Period column ("Historical" / "Current") is added in Mapping_setup.R.
# Convert segments geometry to active geometry for plotting.
m2 <- m1
st_geometry(m2) <- "segments"
mt_track_id(m2) <- NULL

bounds  <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
e       <- ext(me.rast)
bd_crop <- st_filter(bd, st_as_sfc(st_bbox(bounds)))

historicalvscurrent_tracksMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
  geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
  geom_sf(data = m2, aes(color = Period), show.legend = "line",
          linewidth = 0.3, alpha = 0.8) +
  coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
  scale_color_manual(values = c(Historical = "#9B9B9B", Current = "#E84040")) +
  labs(color = "Period") +
  ggtitle("Historical vs. Current Tracks") +
  map_scalebar + map_northarrow + map_axes + map_theme

historicalvscurrent_tracksMAP

ggsave(
  filename = "Outputs/historical_vs_current_tracks.png",
  plot = historicalvscurrent_tracksMAP, height = 7, width = 8, dpi = 300
)
