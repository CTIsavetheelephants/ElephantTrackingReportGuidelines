##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# PROPORTION NIGHTTIME MOVEMENT PER GRID CELL MAPS
template_raster_2 <- aggregate(template_raster, fact=2, fun = "mean") # Change the "fact" to increase or decrease grid cell size
sf_use_s2(FALSE)

# First create a raster counting all gps location per grid cell
point.dens <- terra::rasterize(vect(m1), template_raster_2, fun = "sum", background = NA)
point.dens

# Subset by night and day and creat a raster counting only night gps locations per grid cell
m1_night <- m1 %>% filter(day_night == "Night")
point.dens.night <- terra::rasterize(vect(m1_night), template_raster_2, fun = "sum", background = NA)
point.dens.night

# Divide the two
prop.night <- point.dens.night/point.dens
plot(prop.night)

# Layers and basemaps
bounds <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 9)
bd_crop <- st_crop(bd, bounds)
prop.night <- crop(prop.night, bounds)

proportion_nighttime_movementMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_sf(data = bd_crop, fill = NA) +
  geom_spatraster(data = prop.night) +
  geom_sf_text(data = bd_crop, aes(label = Name), size = 2) +
  coord_sf(crs = 3857) +
  scale_fill_viridis(discrete = FALSE, na.value = NA, direction = -1) +
  annotation_scale(location = "bl",
                   pad_x = unit(2.5, "cm"), width_hint = 0.2) +
  ggtitle("Population Nighttime Movement") +
  labs(fill = "Proportion Night") + 
  theme_classic() +
  theme(plot.title = element_text(size=10, margin=margin(0,0,-5,10))) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(legend.key.size = unit(0.5, 'cm'), #change legend key size
        legend.key.height = unit(0.5, 'cm'), #change legend key height
        legend.key.width = unit(0.5, 'cm'), #change legend key width
        legend.title = element_text(size=8), #change legend title font size
        legend.text = element_text(size=6),
        legend.margin=margin(0,0,0,0),
        legend.box.margin=margin(0,10,0,-10))

proportion_nighttime_movementMAP
