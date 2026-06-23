source("Code/Mapping_setup.R")

##===========================================================================##
## SEASONAL MCP MAP
## Plots the 100th-percentile minimum convex polygon (MCP) for wet and dry
## seasons. MCPs are computed in Mapping_setup.R. One map per individual.
##===========================================================================##

seasonal_mcpMAP <- list()

for (i in seq_along(ele_names)) {

  bounds      <- st_bbox(bbox.buf.list[[i]])
  me.rast     <- get_tiles(bounds, provider = "OpenStreetMap", zoom = zoom_level)
  e           <- ext(me.rast)
  bd_crop     <- st_filter(bd, st_as_sfc(st_bbox(bounds)))
  mcp_sub     <- mcp.list[[i]]

  seasonal_mcpMAP[[i]] <- ggplot() +
    geom_spatraster_rgb(data = me.rast) +
    geom_sf(data = bd_crop, fill = NA, color = "grey30", linewidth = 0.2) +
    geom_sf(data = mcp_sub, aes(fill = Season, color = Season), alpha = 0.25) +
    geom_sf_text(data = bd_crop, aes(label = NAME), size = 1.5, color = "grey20") +
    coord_sf(crs = local_crs, datum = sf::st_crs(4326), xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_fill_manual(values  = c(Wet = "#3498DB", Dry = "#E67E22")) +
    scale_color_manual(values = c(Wet = "#2471A3", Dry = "#CA6F1E")) +
    guides(color = "none") +  # suppress duplicate legend; fill legend is sufficient
    labs(fill = "Season") +
    ggtitle("Seasonal Home Range (MCP)") +
    map_scalebar + map_northarrow + map_axes + map_theme

  ggsave(
    filename = paste0("Outputs/", ele_names[[i]], "_seasonal_mcp.png"),
    plot = seasonal_mcpMAP[[i]], height = 6, width = 6, dpi = 300
  )

}

seasonal_mcpMAP[[1]]
