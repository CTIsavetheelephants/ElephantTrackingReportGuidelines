# Needed functions - **change the source script path name to location on your computer
# For creating line segments for each consecutive pair of gps fixes
source("Code/mt_segments2.R")

# For initial coding and data setup
source("Code/Mapping_setup.R") # For specific projects (e.g., South Sudan) that the CTI has coded, please see your project folder and source that Mapping setup script instead


##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Inidividual Elephant Tracks
# Layers and basemaps
bounds <- st_bbox(box_buf_move)
me.rast <- get_tiles(bounds, provider = "OpenStreetMap", zoom = 11)
bd_crop <- st_crop(bd, bounds)

# Getting sex info
df_s <- ele_dataset %>%
  st_drop_geometry() %>%
  group_by(name) %>%
  summarise(sex = first(sex))

m1_lines <- m1_lines %>%
  left_join(., df_s)
  

sex_tracksMAP <- ggplot() +
  geom_spatraster_rgb(data = me.rast) +
  geom_sf(data = bd_crop, fill = NA) +
  geom_sf_text(data = bd_crop, aes(label = NAME), size = 2) +
  geom_sf(data = m1_lines, aes(color = sex)) + # to subset to the first 2 individuals, subset m1_lines via m1_lines[c(1:2),]
  coord_sf(crs = 3857) +
  labs(color="Sex") + 
  annotation_scale(location = "bl",
                   pad_x = unit(2.5, "cm"), width_hint = 0.2) +
  ggtitle("Tracks by Sex") + 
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

sex_tracksMAP
