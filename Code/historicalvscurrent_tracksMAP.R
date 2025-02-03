# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Historical versus Current Tracks
# Add column to data indicating historical and current tracks. Change timezone format if needed, and change date to start of current data
date_defs <- as.POSIXct(c("2025-01-01 23:59:59"), 
                        format = "%Y-%m-%d %H:%M:%S", tz = "Africa/Nairobi")
m1 %<>% mutate(Period = ifelse(timestamp_corrected < date_defs, "historical", "current"))

m2 <- m1 
st_geometry(m2) <- "segments" # Setting line segments as the active geometry
mt_track_id(m2) <- NULL # makes this only an sf/dataframe object (i.e. removes move2)

# Layers and basemaps
bounds <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
bd_crop <- st_crop(bd, bounds)

historicalvscurrent_tracksMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_sf(data = bd_crop, fill = NA) +
  geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
  geom_sf(data = m2, aes(color = Period), show.legend = "line") + # to subset to the first 2 individuals, subset m1_lines via m1_lines[c(1:2),]
  coord_sf(crs = 3857) +
  labs(color="Period") + 
  scale_color_manual(na.value = "transparent", values = c("red","grey")) +
  annotation_scale(location = "bl",
                   pad_x = unit(2.5, "cm"), width_hint = 0.2) +
  ggtitle("Historical versus Current") + 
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

historicalvscurrent_tracksMAP
