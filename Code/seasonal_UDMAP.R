source("Code/Mapping_setup.R")

##===========================================================================##
## SEASONAL KDE HOME RANGE MAP
## Estimates a 90% kernel density home range polygon separately for wet and
## dry seasons. Wet season uses a slightly larger bandwidth extent to account
## for broader ranging during resource-rich periods. One map per individual.
##===========================================================================##

# --- Estimate seasonal KDE polygons for each individual ---
hr.list <- list()

for (i in seq_along(ele_names)) {

  m2 <- m1 %>%
    filter(name == ele_names[i]) %>%
    { mt_track_id(.) <- NULL; . } %>%
    mutate(name = ele_names[i])

  # Wet season: larger extent (0.8) allows the KDE to capture broader ranging
  m2_spat_wet <- as(m2 %>% filter(season == "Wet"), "Spatial")[, "name"]
  ud_wet      <- kernelUD(m2_spat_wet, h = "href", extent = 0.8, grid = 100)
  hr_wet      <- st_as_sf(getverticeshr(ud_wet, percent = 90)) %>% mutate(Season = "Wet")

  # Dry season: smaller extent reflects more restricted home range
  m2_spat_dry <- as(m2 %>% filter(season == "Dry"), "Spatial")[, "name"]
  ud_dry      <- kernelUD(m2_spat_dry, h = "href", extent = 0.5, grid = 100)
  hr_dry      <- st_as_sf(getverticeshr(ud_dry, percent = 90)) %>% mutate(Season = "Dry")

  hr.list[[i]] <- rbind(hr_wet, hr_dry)
}


# --- Map each individual's seasonal home ranges ---
seasonal_UDMAP <- list()

for (i in seq_along(ele_names)) {

  bounds  <- st_bbox(bbox.buf.list[[i]])
  me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e       <- ext(me.rast)
  bd_crop <- st_filter(bd, st_as_sfc(st_bbox(bounds)))

  seasonal_UDMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf(data = hr.list[[i]], aes(fill = Season), alpha = 0.4, show.legend = "polygon") +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_fill_manual(values = c(Wet = "#3498DB", Dry = "#E67E22")) +
    labs(fill = "Season") +
    ggtitle("Seasonal Home Range (90% KDE)") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_seasonal_UD.png"),
    plot = seasonal_UDMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

seasonal_UDMAP[[1]]
