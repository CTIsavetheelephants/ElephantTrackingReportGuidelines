source("Code/Mapping_setup.R")

##===========================================================================##
## TRACKS BY SEX MAP
## Shows all elephants' full trajectories colored by sex. Requires a "sex"
## column in your movement dataset.
##===========================================================================##

bounds  <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
e       <- ext(me.rast)
bd_crop <- st_filter(bd, st_as_sfc(st_bbox(bounds)))

# Join sex info from the original dataset (one row per individual)
sex_lookup <- ele_dataset %>%
  st_drop_geometry() %>%
  group_by(name) %>%
  summarise(sex = first(sex), .groups = "drop")

m1_lines_sex <- m1_lines %>% left_join(sex_lookup, by = "name")

sex_tracksMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
  geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
  geom_sf(data = m1_lines_sex, aes(color = sex), linewidth = 0.5, alpha = 0.85) +
  coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
  labs(color = "Sex") +
  ggtitle("Tracks by Sex") +
  map_scalebar + map_northarrow + map_axes + map_theme

sex_tracksMAP

ggsave(
  filename = "Outputs/tracks_by_sex.png",
  plot = sex_tracksMAP, height = 7, width = 8, dpi = 300
)
