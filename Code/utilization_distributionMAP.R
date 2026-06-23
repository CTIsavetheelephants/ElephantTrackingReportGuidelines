source("Code/Mapping_setup.R")

##===========================================================================##
## UTILIZATION DISTRIBUTION (KDE HOME RANGE) MAP
## Estimates a kernel density home range for each individual using bandwidth
## selection method "href". The density surface is rescaled to 0–100 for
## easier visual interpretation. One map per individual.
##===========================================================================##

# Rescale a terra raster to a 0-100 range
rescale_raster <- function(x) {
  mn <- minmax(x)[[1]]
  mx <- minmax(x)[[2]]
  (x - mn) / (mx - mn) * 100
}

# --- Estimate KDE for each individual ---
ud.list <- list()

for (i in seq_along(ele_names)) {

  m2 <- m1 %>%
    filter(name == ele_names[i]) %>%
    { mt_track_id(.) <- NULL; . } %>%
    mutate(name = ele_names[i])

  m2_spat    <- as(m2, "Spatial")[, "name"]
  m2_ud      <- kernelUD(m2_spat, h = "href", extent = 2, grid = 200)

  # Convert to terra raster; remove near-zero edge values before rescaling
  ud_rast    <- rast(raster(estUDm2spixdf(m2_ud)))
  crs(ud_rast) <- paste0("EPSG:", local_crs)
  ud_rast[ud_rast < 1e-12] <- NA
  ud_rast    <- rescale_raster(ud_rast)
  names(ud_rast) <- "layer"

  ud.list[[i]] <- ud_rast
}


# --- Map each individual's UD ---
utilization_distributionMAP <- list()

for (i in seq_along(ele_names)) {

  bounds      <- bbox.buf.list[[i]]
  me.rast     <- get_tiles(st_bbox(bounds), provider = "OpenStreetMap", zoom = zoom_level)
  e           <- ext(me.rast)
  bd_crop     <- st_filter(bd, st_as_sfc(st_bbox(bounds)))
  ud_sub      <- crop(ud.list[[i]], bounds)

  utilization_distributionMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_spatraster(data = ud_sub) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_fill_gradientn(
      colours  = alpha(c("#52A863", "yellow", "red"), 0.75),
      name     = "Intensity\nof Use",
      na.value = "transparent"
    ) +
    ggtitle("Intensity of Use") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_intensity_of_use.png"),
    plot = utilization_distributionMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

utilization_distributionMAP[[1]]
