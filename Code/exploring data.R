library(sp)
library(terra)
library(move)
library(move2)
library(tidyverse)
library(sf)
library(RColorBrewer)
library(classInt)
library(amt)
library(mapview)
library(elevatr)
library(ggplot2)
library(raster)
library(ggnewscale)
library(tidyterra)
library(magrittr)
library(units)
library(ggmap)
library(viridis)
library(OpenStreetMap)
library(rnaturalearth)
library(osmdata)


##---------------------------------------------------------------------------
# Load movement dataset
samb <- read.csv("Data/Samburu_Feb2024.csv", header = TRUE)
samb <- samb %>% st_as_sf(wkt = "geometry", crs = 4326) %>%
  mutate(timestamp_gmt = as.POSIXct(fixtime, format = "%Y-%m-%d %H:%M:%S", tz = "GMT")) %>%
  mutate(timestamp_eat = with_tz(timestamp_gmt, "Africa/Nairobi"))
head(samb)
range(samb$timestamp_eat) # "2023-12-01 06:00:06 EAT" "2024-02-26 05:50:06 EAT"
#mapview(samb)

unique(samb$name)
class(samb$fixtime)

# Create bounding box from movement data, used to select mapping area
box_buf <- st_bbox(samb) %>% 
  st_as_sfc() %>%
  st_as_sf() %>% st_buffer(., dist = 2500)
plot(box_buf)


# Convert movement data to move2 object for calculating speed and net displacement
m1 <- mt_as_move2(samb, 
                  time_column = "timestamp_eat", 
                  track_id_column = "name" ) |>
    sf::st_set_crs(4326)

m1 %<>% mutate(speed = mt_speed(.), displacement = c(st_distance(
  !!!syms(attr(., "sf_column")),
  (!!!syms(attr(., "sf_column")))[row_number() == 1]))) %>%
  mutate(longitude = st_coordinates(m1)[,1], latitude = st_coordinates(m1)[,2])


if (length(unique(samb$name)) == length(which(is.na(m1$speed)))) {
  print("TRUE") # number of NAs should equal number of individuals
} else {
  print("FALSE")
}

# Determining a unified scale across individuals at which to plot movement speeds
m1$speed <- set_units(m1$speed, km/hr)
m1 %<>% mutate(speed_quantile = ntile(speed, 20)) # Breaking speed into 20 classes
head(m1)

# Creating a season
m1 %<>% mutate(month = month(timestamp_eat)) %>% 
  mutate(quantile_bins = cut(speed,breaks=quantile(speed, probs=seq(0,1, by=0.05), na.rm=TRUE),include.lowest=TRUE)) %>%
  mutate(season = ifelse(month %in% c(2,3,4,5,11,12), "wet", "dry")) # multiple wet seasons
head(m1)

# Subset to individual
m2 <- m1 %>% filter(name == sort(mt_track_data(m1)$name)[3])
mt_track_id(m2) <- NULL # converts to just an sf object
m2 <- m2 %>% mutate(name = mt_track_data(m1)$name[1]) %>%
  arrange(name, timestamp_eat)

ind <- sort(mt_track_data(m1)$name)[3]

##---------------------------------------------------------------------------
# Get openmap
samb_map <- openmap(c(st_bbox(samb)[[4]], st_bbox(samb)[[1]]), 
                    c(st_bbox(samb)[[2]], st_bbox(samb)[[3]]), zoom = 10,
                  type = "esri-shaded", mergeTiles = TRUE) # 
samb_map <- OpenStreetMap::openproj(samb_map)

plot(samb_map)


##---------------------------------------------------------------------------
# Load shapefiles
# Read in boundary layers
bd <- st_read("Data/Ewaso/property_boundary_gcs_wgs84.shp")
names(bd)
head(bd)
unique(bd$LANDUSE)

# Can select from the following:
# [1] "Trust Land"             "Forest Reserves"        "Government Land"        "Ranches"               
# [5] "Rhino Sanctuary"        "National Reserves"      "Settlements"            "CCA"                   
# [9] "Mukogodo Group Ranches" "Urban Settlements"      "Swamp"                  "Large Scale Farms"     
# [13] "PWS"                    "National Park" 

# Example for filtering if needed: bd_forest <- bd %>% filter(LANDUSE == "Forest Reserves")

plot(st_geometry(bd))


##---------------------------------------------------------------------------
# Mapping by lines 
m2.map1 <- autoplot.OpenStreetMap(samb_map) + 
  geom_path(data = m2,
             aes(x = longitude, y = latitude, 
             color = "red"), linewidth = 0.5) +
  scale_color_manual(name = " " , values = "red", labels = ind) 
m2.map1



##---------------------------------------------------------------------------
# Generating MCP 
mcp <- function(x, percentile=95){
  
  centroid <- sf::st_centroid(sf::st_union(x))
  dist <- as.numeric(sf::st_distance(x, centroid))
  within_percentile_range <- dist <= quantile(dist, percentile/100)
  x_filter <- st_union(x[within_percentile_range,])
  st_convex_hull(x_filter)
  
}

m2.mcp <- st_sf(mcp(m2, percentile = 100)) 
class(m2.mcp)

# Extract x and y for plotting
m2.mcp.dat <- data.frame(st_geometry(m2.mcp)[[1]][[1]]) %>% mutate(mcp = 1)

##---------------------------------------------------------------------------
# Mapping with point density
m2.map2 <- autoplot.OpenStreetMap(samb_map) + 
  stat_density2d(data = m2,
                 aes(x = longitude, y = latitude, 
                     fill = after_stat(level)), alpha = 0.2, bins = 100, 
                 geom="polygon") + 
  #geom_point(data  =m2,
  #           aes(x = longitude, y = latitude), 
  #           color = "red", fill="red", alpha=0.1, size = 0.2) + 
  scale_fill_gradientn(colours=rev(brewer.pal(7, "Spectral")), name = "Point density
                       ") + 
  geom_polygon(data = m2.mcp.dat, aes(x = X1, y = X2, color = as.factor(mcp)), fill = NA) +
  labs(color = " ") + scale_color_manual(values = 1, labels = "MCP")


m2.map2

##---------------------------------------------------------------------------
# Mapping by speed quantile 
m2.map3 <- autoplot.OpenStreetMap(samb_map) + 
  geom_path(data = m2,
            aes(x = longitude, y = latitude, 
                color = speed_quantile), linewidth = 0.5) +
  scale_color_gradientn(name = "Speed km/hr", breaks = c(1,5,10,15,20),
                     labels = c(levels(m2$quantile_bins)[1],
                                levels(m2$quantile_bins)[5],
                                levels(m2$quantile_bins)[10],
                                levels(m2$quantile_bins)[15],
                                levels(m2$quantile_bins)[20]),
                     colors = colorspace::diverge_hcl(7))

m2.map3

##---------------------------------------------------------------------------
# Mapping points in raster format - heatmap
mdt <- elevatr::get_elev_raster(box_buf, z = 10)
raster::plot(mdt)

mdt_terra <- rast(mdt)
crs(mdt_terra) <- "epsg:4326"
plot(mdt_terra)

template_raster <- mdt_terra
values(template_raster) <- 0
names(template_raster) <- "layer"
template_raster <- aggregate(template_raster, fact=15)

m2$speed <- drop_units(m2$speed)
heat.m2 <- terra::rasterize(vect(m2), template_raster, field = "speed",  fun = "mean", background = NA)
plot(heat.m2)


##---------------------------------------------------------------------------
# Mapping with points
ggplot(m2, aes(x = longitude, y = latitude)) + 
  geom_point(size = 0.1, alpha = 0.05) + 
  coord_equal() + 
  xlab('Longitude') + 
  ylab('Latitude')






















##---------------------------------------------------------------------------
##---------------------------------------------------------------------------
# Creating line segments
m1_lines <- m1
m1_lines$segments <- mt_segments(m1_lines) 
st_geometry(m1_lines) <- "segments" # Setting line segments as the active geometry



# OLD mapping homerange
# Estimating home range using AKDE
m2 <- m1 %>% filter(name == mt_track_data(m1)$name[1])
mt_track_id(m2) <- NULL # converts to just an sf object
m2 <- m2 %>% mutate(name = mt_track_data(m1)$name[1]) # have to add individual id back in

# First: Kernel home range for each individual
m2_spat <- as(m2, "Spatial") # first convert to spatialpointsdataframe to use kernelUD
m2_spat <- m2_spat[,c(18)] # including only unique id
m2_spat_ud <- kernelUD(m2_spat, h = "href", extent = 0.5, grid = 200)
image(m2_spat_ud)
m2_spat_ud_rast <- estUDm2spixdf(m2_spat_ud)
m2_spat_ud_rast <- st_as_sf(estUDm2spixdf(m2_spat_ud), crs = crs(m2_spat))

m2_spat_ud_rast <- m2_spat_ud_rast %>% filter(Armstrong > 0)
plot(m2_spat_ud_rast)
plot(st_geometry(m2), add = TRUE)

# Converting the utilization distribution to a dataframe and spatial object
m2_spat_ud_dat <- data.frame(x = m2_spat_ud$Armstrong@coords[,1], 
                             y = m2_spat_ud$Armstrong@coords[,2],
                             density = m2_spat_ud$Armstrong$ud)
m2_spat_ud_dat <- m2_spat_ud_dat %>% filter(density > 0)
m2_spat_ud_sf <- st_as_sf(m2_spat_ud_dat, coords = c("x", "y"), crs = 4326)

test <- terra::rasterize(vect(m2_spat_ud_rast), y = mdt_terra, field = "Armstrong")
terra::plot(test)

ud1 <- getverticeshr(m2_spat_ud, percent = 95)

# Convert to sf and cast as polygon
ud1 <- st_as_sf(ud1) 
ud1 <- st_cast(ud1, "POLYGON") 
ud1 <- ud1 %>%
  mutate(area = st_area(ud1))


m2_dat <- as.data.frame(m2)
m2_density <- pointdensity(df = m2_dat, lat_col = "latitude", lon_col = "longitude",
                           date_col = "timestamp_eat", grid_size = 0.5, radius = 5)
ggplot(aes(x = lon, y = lat, colour = count), 
       shape = 16, size = 2, data = m2_density) + 
  geom_point() + 
  scale_colour_gradient(low = "green", high = "red")


turtles.mcp <- mcp(turtles.sp, percent = 100)



m2 <- m1
m2 <- as.data.frame(m2)
m2 <- m2[order(m2$name, m2$timestamp_eat),]
m2 <- move(x = m2$longitude, y = m2$latitude, time = m2$timestamp_eat,
           proj = crs(m1), data = m2,
           animal = m2$name, sensor = "GPS")

m2.tel <- as.telemetry(m2)

level <- 0.95 # we want to display 95% confidence intervals
xlim <- c(0,2 %#% "month") # to create a window of 2 months

SVF <- variogram(animal1_buffalo)
par(mfrow = c(1,2))
plot(SVF, fraction = 1, level = level)
abline(v = 1, col = "red", lty = 2) # adding a line at 1 month 
plot(SVF, xlim = xlim, level = level)
abline(v = 1, col = "red", lty = 2)

vg.individual <- variogram(m2.tel[[1]])
guess <- variogram.fit(vg.individual, interactive = FALSE)
model.guess <- summary(guess)$name
fitted.mods <- ctmm.select(m2.tel[[1]], CTMM = guess, verbose = FALSE)
akde.individual <- akde(m2.tel[[1]], CTMM = fitted.mods)

plot(m2.tel[[1]], UD = akde.individual)



# OLD getting hillshad
# Get elevation layer
mdt <- elevatr::get_elev_raster(box_buf, z = 10)
raster::plot(mdt)

mdt_terra <- rast(mdt)
terra::plot(mdt_terra)

# Mask mdt to area of interest, and convert to a dataframe
mdt <- crop(mdt, box_buf, mask = TRUE) 
mdtdf <- as.data.frame(mdt, xy = TRUE)
names(mdtdf)[3] <- "alt"

sl <- rast(terrain(mdt, "slope", unit = "radians"))
terra::plot(sl)

asp <- rast(terrain(mdt, "aspect", unit = "radians"))
terra::plot(asp)

# calculate the hillshade effect with 45º of elevation
hill_single <- shade(sl, asp, 
                     angle = 45, 
                     direction = 300,
                     normalize= TRUE)
hilldf_single <- as.data.frame(hill_single, xy = TRUE)

terra::plot(hill_single, col = grey(1:100/100))



# OLD plots of kernel density
ggplot() +
  geom_raster(data = hilldf_single,
              aes(x, y, fill = hillshade),
              show.legend = FALSE) + 
  stat_density2d(aes(x = longitude, y = latitude, fill = ..level..), 
                 alpha = .5,
                 h = 0.05,
                 geom = "polygon", 
                 data = m2) + 
  scale_fill_gradient(low = "transparent", high = "red") + 
  theme(legend.position = 'none')

ggplot() +
  geom_raster(data = hilldf_single,
              aes(x, y, fill = hillshade),
              show.legend = FALSE) +
  stat_density_2d(data = m2, aes(x = longitude, y = latitude, fill = stat(density)), 
                  geom = "raster", contour = FALSE) +
  scale_fill_gradient(low = "transparent", high = "red") +
  theme_bw() +
  # scale_radius() +
  # scale_radius(range = c(-0.332088004, 6)) +
  #scale_radius(range = c(-1, 6)) + 
  theme(legend.position = 'none')


plot(samb_map)

# Get rivers
ne_download(scale = 10, type = "rivers_lake_centerlines", category = "physical",
            destdir = "Data/Mapdata/", load = FALSE)
rivers <- ne_load(scale = 10, type = "rivers_lake_centerlines", 
                  destdir = "Data/Mapdata/", returnclass = "sf")
rivers <- rivers %>% 
  st_crop(st_bbox(samb))

# Get administrative boundaries
kenya_boundaries <- ne_states(country = 'kenya', returnclass = "sf") %>% 
  st_crop(st_bbox(samb))

