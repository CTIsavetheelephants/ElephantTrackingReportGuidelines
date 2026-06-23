source("Code/Mapping_setup.R")

##===========================================================================##
## POPULATION HEATMAP
## Counts GPS fixes per grid cell across all individuals to show where the
## population spends the most time. Uses a coarser grid than the individual
## speed maps to make the population-level pattern clearer.
##===========================================================================##

# Coarsen the template raster by a factor of 5 for a population-level view.
# Increase fact for larger (smoother) cells; decrease for more detail.
template_pop <- aggregate(template_raster, fact = 5, fun = "mean")

point_density <- terra::rasterize(vect(m1), template_pop, fun = "sum", background = NA)

# Breaks evenly spaced on the log1p scale so they appear evenly along the color bar
max_count   <- global(point_density, "max", na.rm = TRUE)[[1]]
count_breaks <- round(expm1(seq(0, log1p(max_count), length.out = 5)))
count_breaks[1] <- 1  # replace 0 with 1 (lowest meaningful count)

bounds  <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
e       <- ext(me.rast)
bd_crop <- st_filter(bd, st_as_sfc(st_bbox(bounds)))

population_heatMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_spatraster(data = point_density) +
  geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
  geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
  coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
  scale_fill_gradientn(
    colours  = alpha(c("#2471A3", "#52A863", "yellow", "red"), 0.8),
    name     = "Fix\nCount",
    na.value = "transparent",
    trans    = "log1p",  # compresses high-count outliers so mid-range cells show variation
    breaks   = count_breaks
  ) +
  ggtitle("Population Heatmap") +
  map_scalebar + map_northarrow + map_axes + map_theme

population_heatMAP

ggsave(
  filename = "Outputs/population_heatmap.png",
  plot = population_heatMAP, height = 7, width = 8, dpi = 300
)
