library(PBSmapping)
data("nepacLLhigh")

###################################### BASIC MAP ##################################################

library(tidyverse)
library(sf)
library(ggplot2)
library(ggspatial)
library(viridis)
library(PBSmapping)

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)

data("nepacLLhigh")
isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))

isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

close_polygon <- function(coords) {
  if (!all(coords[1, ] == coords[nrow(coords), ])) {
    coords <- rbind(coords, coords[1, ])
  }
  return(coords)
}

haro_strait_coords <- close_polygon(matrix(c(
  -123.036950, 48.458103, 
  -123.199351, 48.429651, 
  -123.307290, 48.661879, 
  -123.163219, 48.645984), ncol = 2, byrow = TRUE))

rum_island_coords <- close_polygon(matrix(c(
  -123.295941, 48.708798,
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.163219, 48.645984,
  -123.307290, 48.661879), ncol = 2, byrow = TRUE))

swanson_channel_coords <- close_polygon(matrix(c(
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.311058, 48.819573, 
  -123.262953, 48.875080,
  -123.331232, 48.903328,
  -123.372666, 48.837955,
  -123.367854, 48.774577,
  -123.295941, 48.708798), ncol = 2, byrow = TRUE))

boundary_pass_coords <- close_polygon(matrix(c(
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.173344, 48.680155,
  -123.048909, 48.707786,
  -122.971238, 48.788871,
  -123.101630, 48.815896), ncol = 2, byrow = TRUE))

study_areas <- st_sf(
  name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
  geometry = st_sfc(
    st_polygon(list(haro_strait_coords)),
    st_polygon(list(rum_island_coords)),
    st_polygon(list(swanson_channel_coords)),
    st_polygon(list(boundary_pass_coords))),
  crs = 4326) %>%
  #st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")

library(ncdf4)
download.file(url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D", destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc")

nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
head(order(bath),100)
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")

temp = NULL
for (i in 1:length(gridy))	{ temp = rbind( temp ,data.frame(gridx=gridx,gridy=gridy[i],bath=bath[,i])	)
if(i%%10==0) print(i)}				

ntemp = data.frame(lon=c(lon), lat=c(lat),temp)

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)

ntemp <- ntemp %>%
  filter(lon >= xlim[1], lon <= xlim[2],
         lat >= ylim[1], lat <= ylim[2])

ntemp <- ntemp %>% replace_na(list(bath = 0))

#ntemp <- sf::st_transform(sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326), crs = 32610) #ENLÈVES SI PAS UTM
#ntemp <- sf::st_transform(sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326), crs = 32610) #ENLÈVES SI PAS UTM
#ntemp <- cbind(ntemp, sf::st_coordinates(ntemp)) #ENLÈVES SI PAS UTM

library(akima)
interp_bathy <- with(ntemp, akima::interp(x = lon, y = lat, z = bath, nx = 400, ny = 400)) #REMPLACES PAR LATL LON
interp_df <- as.data.frame(expand.grid(lon = interp_bathy$x, lat = interp_bathy$y))
interp_df$bath <- as.vector(interp_bathy$z)

isobath_levels <- seq(0, 350, by = 50)

area_colors <- c(
  "Haro Strait" = "#428faa",
  "Rum Island" = "#40b8ad",
  "Swanson Channel" = "#45385f",
  "Boundary Pass" = "#7ecc98"
)
study_areas <- study_areas %>%
  mutate(order = factor(name, levels = c(" Boundary Pass", "Haro Strait", "Swanson Channel", "Rum Island"))) %>%
  arrange(order)

label_coords <- data.frame(
  name = c("Haro Strait", "Swanson Channel", "Boundary Pass", "Rum Island"),
  lon = c(-123.182143, -123.242426, -123.283872, -123.263345),
  lat = c(48.712649, 48.645314,48.739160, 48.698983),
  angle = c(10, 0, 320, 0)
)

n_classes <- length(isobath_levels) - 1
couleurs_degrade <- scales::colour_ramp(c("grey82", "gray12"))(seq(0, 1, length.out = n_classes))

ggplot() +
  geom_contour_filled(data = interp_df, aes(x = lon, y = lat, z = bath), 
                      breaks = isobath_levels, alpha = 0.7) +
  #scale_fill_viridis_d(name = "Depth (m)", direction = -1) +
  scale_fill_manual(
    values = couleurs_degrade,
    name = "Profondeur (m)"
  ) +
  geom_sf(data = study_areas, aes(color = name), fill = NA, size = 1.5, show.legend = FALSE, linewidth = 1) +
  scale_color_manual(values = area_colors) +
  geom_text(
    data = label_coords,
    aes(x = lon, y = lat, label = name, angle = angle),
    color = "white",
    fontface = "italic",
    size = 2.5
  ) +
  geom_sf(data = isles_sf, fill = "grey18", color = "black", alpha = 1) +
  annotation_scale(location = "tr", width_hint = 0.25, text_col = "white", text_cex = 1.3) +
  theme_dark() +
  scale_x_continuous(breaks = pretty(xlim, n = 5)) +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  theme(
    axis.text = element_text(size = 20),
    axis.title = element_text(size = 23),
    plot.title = element_text(size = 24, face = "bold"),
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 20),
    plot.margin = margin(20, 20, 20, 20)
  ) +
  labs(
    title = "",
    x = "Longitude", y = "Latitude"
  )

#####


###################################### HYDROPHONE MAP ############################################################

# --- LIBRAIRIES ---
library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)
library(ggrepel)
library(marmap)
library(ggspatial)
library(cowplot)

# --- DONNÉES DE BASE ---
data("nepacLLhigh")

isles <- clipPolys(nepacLLhigh, xlim = c(-124.0, -122.5), ylim = c(48.1, 49.2))
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

inclusion_area_coords <- matrix(
  c(
    -123.178667, 48.622280,
    -123.161577, 48.646607,
    -123.237425, 48.688891,
    -123.183631, 48.735365,
    -123.225186, 48.743187,
    -123.230929, 48.736351,
    -123.284111, 48.758703,
    -123.290392, 48.714960,
    -123.295388, 48.709630,
    -123.296836, 48.706487,
    -123.276807, 48.671341,
    -123.277341, 48.669970,
    -123.282382, 48.670636,
    -123.275799, 48.662959,
    -123.178667, 48.622280 ),
  ncol = 2, byrow = TRUE)
range_poly <- st_sf(
  geometry = st_sfc(st_polygon(list(inclusion_area_coords))),
  crs = 4326)

hydrophones <- data.frame(
  name = "Rum Island Hydrophone",
  Latitude = 48.66299863,
  Longitude = -123.27438109)
hydrophones_sf <- st_as_sf(
  hydrophones,
  coords = c("Longitude", "Latitude"),
  crs = 4326)

label_nudge_y <- 0.01

xlim <- c(-123.31, -123.15)
ylim <- c(48.62, 48.76)

zones_labels <- data.frame(
  label = c("Boundary Pass", "Haro Strait", "Swanson Channel"),
  x = c(-123.182143, -123.242426, -123.283872),
  y = c(48.712649, 48.645314,48.739160),
  angle = c(10, 0, 320)
)

shiplane <- read.csv("/Users/mathiaspouly/Downloads/Shiplanes.csv")
if ("lat" %in% names(shiplane)) names(shiplane)[names(shiplane) == "lat"] <- "Latitude"
if ("long" %in% names(shiplane)) names(shiplane)[names(shiplane) == "long"] <- "Longitude"
shiplane_mat <- as.matrix(na.omit(shiplane[, c("Longitude", "Latitude")]))
if (!all(shiplane_mat[1,] == shiplane_mat[nrow(shiplane_mat),])) {
  shiplane_mat <- rbind(shiplane_mat, shiplane_mat[1,]) }
shiplane_poly <- st_sf(
  geometry = st_sfc(st_polygon(list(shiplane_mat))),
  crs = 4326)

#Bathymetrie

library(ncdf4)
download.file(url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D", destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc")

nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
head(order(bath),100)
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")

temp = NULL
for (i in 1:length(gridy))	{ temp = rbind( temp ,data.frame(gridx=gridx,gridy=gridy[i],bath=bath[,i])	)
if(i%%10==0) print(i)}				

ntemp = data.frame(lon=c(lon), lat=c(lat),temp)

xlim <- c(-123.31, -123.15)
ylim <- c(48.62, 48.76)

ntemp <- ntemp %>%
  filter(lon >= xlim[1], lon <= xlim[2],
         lat >= ylim[1], lat <= ylim[2])

ntemp <- ntemp %>% replace_na(list(bath = 0))

#ntemp <- sf::st_transform(sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326), crs = 32610) #ENLÈVES SI PAS UTM
#ntemp <- sf::st_transform(sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326), crs = 32610) #ENLÈVES SI PAS UTM
#ntemp <- cbind(ntemp, sf::st_coordinates(ntemp)) #ENLÈVES SI PAS UTM

library(akima)
interp_bathy <- with(ntemp, akima::interp(x = lon, y = lat, z = bath, nx = 2000, ny = 2000)) 
interp_df <- as.data.frame(expand.grid(lon = interp_bathy$x, lat = interp_bathy$y))
interp_df$bath <- as.vector(interp_bathy$z)



# Bathymétrie pour la mini-map (zone large)

library(ncdf4)
download.file(url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D", destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc")

nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
head(order(bath),100)
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")
temp = NULL
for (i in 1:length(gridy))	{ temp = rbind( temp ,data.frame(gridx=gridx,gridy=gridy[i],bath=bath[,i])	)
if(i%%10==0) print(i)}				
ntemp = data.frame(lon=c(lon), lat=c(lat),temp)
mini_xlim <- c(-124.0, -122.5)
mini_ylim <- c(48.1, 49.2)
ntemp <- ntemp %>%
  filter(lon >= mini_xlim[1], lon <= mini_xlim[2],
         lat >= mini_ylim[1], lat <= mini_ylim[2])
ntemp <- ntemp %>% replace_na(list(bath = 0))
library(akima)
interp_bathy_mini <- with(ntemp, akima::interp(x = lon, y = lat, z = bath, nx = 400, ny = 400)) #REMPLACES PAR LATL LON
interp_df_mini <- as.data.frame(expand.grid(lon = interp_bathy_mini$x, lat = interp_bathy_mini$y))
interp_df_mini$bath <- as.vector(interp_bathy_mini$z)

# Rectangle pour la zone d'étude (bbox pour l'inset)
study_bbox <- st_bbox(c(xmin = xlim[1], xmax = xlim[2], ymin = ylim[1], ymax = ylim[2]), crs = st_crs(4326))
study_rect <- st_as_sfc(study_bbox)

bbox_isles_2 <- st_bbox(isles_sf)
study_rect_2 <- st_as_sfc(bbox_isles_2)

# --- BORDURE OSM LUE EN GEOJSON ---
frontiere_osm <- st_read("/Users/mathiaspouly/Downloads/OSMB-76eda57f818fcd6138988532a97ed4d122c62590.geojson")

# Découpage à la zone d'intérêt
frontiere_crop <- st_crop(frontiere_osm, 
                          xmin = min(xlim)-0.01, xmax = max(xlim)+0.01, 
                          ymin = min(ylim)-0.01, ymax = max(ylim)+0.01)

n_classes <- length(isobath_levels) - 1
couleurs_degrade <- scales::colour_ramp(c("grey82", "gray25"))(seq(0, 1, length.out = n_classes))
isobath_levels <- seq(0, 394, by = 50)

# --- MINIMAP ---
mini_map <- ggplot()+
  geom_contour_filled(data = interp_df_mini, aes(x = lon, y = lat, z = bath), 
                      breaks = isobath_levels, alpha = 0.7) +
  #scale_fill_viridis_d(name = "Depth (m)", direction = -1, option = "G") +
  scale_fill_manual(
    values = couleurs_degrade,
    name = "Profondeur (m)"
  ) +
  geom_sf(data = isles_sf, fill = "grey38", color = "black", size = 0.18) +
  geom_rect(aes(xmin = xlim[1], xmax = xlim[2], ymin = ylim[1], ymax = ylim[2]), 
            fill = NA, color = "black", size = 0.55) + 
  geom_sf(data = study_rect_2, fill = NA, color = "black", size = 0.5) +
  coord_sf(
    xlim = mini_xlim,
    ylim = mini_ylim
  ) +
  theme_void()+
  theme(
    legend.position = "none"
  )

mini_map

# --- CARTE PRINCIPALE ---
main_map <- ggplot()+
  geom_contour_filled(data = interp_df, aes(x = lon, y = lat, z = bath), 
                                breaks = isobath_levels, alpha = 0.7) +
  #scale_fill_viridis_d(name = "Depth (m)", direction = -1, option="G") +
  scale_fill_manual(
   values = couleurs_degrade,
    name = "Profondeur (m)"
  ) +
  geom_sf(data = frontiere_crop, color = "red", size = 1.2, fill = NA) + # fill=NA empêche tout remplissage
  annotate("text",
           x = min(xlim) + 0.01, y = max(ylim) - 0.01,
           label = "", size = 6, fontface = "bold", color = "red", hjust = 0, vjust = 1
  ) +
  annotate("text",
           x = min(xlim) + 0.01, y = min(ylim) + 0.01,
           label = "", size = 6, fontface = "bold", color = "red", hjust = 0, vjust = 0
  )+
  geom_sf(data = shiplane_poly, fill = NA, color = "black", size = 0.9, linetype = 4)+
  geom_sf(data = range_poly, fill = "lightblue", alpha = 0.4, color = "darkblue", size = 0.9, linewidth = 0.5) +
  geom_sf(data = isles_sf, fill = "grey38", color = "black", alpha = 1) +
  geom_sf(data = hydrophones_sf,
          shape = 21, size = 3.2, fill = "darkblue", color = "black", stroke = 0.9) +
  geom_label_repel(
    data = hydrophones,
    aes(x = Longitude, y = Latitude, label = name),
    nudge_y = label_nudge_y,
    min.segment.length = 0,
    size = 5,
    fill = "white",
    color = "black",
    fontface = "bold",
    segment.color = "black"
  ) +
  geom_text(
    data = zones_labels,
    aes(x = x, y = y, label = label, angle = angle),
    color = "black",
    fontface = "italic",
    size = 4.7
  ) +
  scale_x_continuous(breaks = pretty(xlim, n = 5)) +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    bar_cols = c("grey60", "white"),
    text_col = "black"
  ) +
  theme_minimal(base_size = 14) +
  labs(
    title = "",
    x = "Longitude",
    y = "Latitude"
  ) +
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 0.8),
    legend.position = "none"
  )

mini_map <- mini_map + theme(plot.margin = margin(1,1,1,1))
main_map <- main_map + theme(plot.margin = margin(1,1,1,1))

hydrophone <- plot_grid(
  main_map,
  mini_map,
  nrow = 1,
  rel_widths = c(1, 0.7),
  align = "h",
  axis = "t"
)

hydrophone

# --- SAUVEGARDE ---
save_path <- "/Volumes/Extreme SSD/Others/"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
file_name <- file.path(save_path, "hydrophone.png")
ggsave(file_name, plot = hydrophone, width = 11, height = 8, dpi = 300)


###################################### SRKW TRAJECTORIES + CRITÈRES pour faire variable ###################################################
" Most important code because it help to create the final resposne variables "

library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)
library(lubridate)
library(trajr)
library(openxlsx) 


data("nepacLLhigh")

isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))

isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

close_polygon <- function(coords) {
  if (!all(coords[1, ] == coords[nrow(coords), ])) {
    coords <- rbind(coords, coords[1, ])  
  }
  return(coords)
}
haro_strait_coords <- close_polygon(matrix(c(
  -123.044091, 48.452751,
  -123.255578, 48.418128,
  -123.352713, 48.667775,
  -123.163219, 48.645984,
  -123.044091, 48.452751), ncol=2, byrow=TRUE))

rum_island_coords <- close_polygon(matrix(c(
  -123.295941, 48.708798,
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.163219, 48.645984,
  -123.352713, 48.667775), ncol=2, byrow=TRUE))

swanson_channel_coords <- close_polygon(matrix(c(
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.262953, 48.875080,
  -123.331232, 48.903328,
  -123.449377, 48.825101,
  -123.295941, 48.708798), ncol=2, byrow=TRUE))

boundary_pass_coords <- close_polygon(matrix(c(
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.173344, 48.680155,
  -123.048909, 48.707786,
  -122.893172, 48.776590,
  -123.090337, 48.825102), ncol=2, byrow=TRUE))

study_areas <- st_sf(
  name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
  geometry = st_sfc(
    st_polygon(list(haro_strait_coords)),
    st_polygon(list(rum_island_coords)),
    st_polygon(list(swanson_channel_coords)),
    st_polygon(list(boundary_pass_coords))
  ),
  crs = 4326
)

visual_path <- "/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/New data /SRKW_final.csv"
observations <- read.csv(visual_path)

observations$datetime <- ymd_hms(observations$datetime)
observations <- observations %>% arrange(datetime)

observations$trajectory <- NA
trajectory_number <- 1

max_speed <- 30
max_interval <- 6

calculate_speed <- function(lat1, lon1, lat2, lon2, time_diff) {
  R <- 6371 # Rayon de la Terre en km
  delta_lat <- (lat2 - lat1) * pi / 180
  delta_lon <- (lon2 - lon1) * pi / 180
  a <- sin(delta_lat / 2) * sin(delta_lat / 2) +
    cos(lat1 * pi / 180) * cos(lat2 * pi / 180) *
    sin(delta_lon / 2) * sin(delta_lon / 2)
  c <- 2 * atan2(sqrt(a), sqrt(1 - a))
  distance <- R * c
  speed <- distance / (time_diff / 3600) 
  return(speed)}

for (i in 1:(nrow(observations) - 1)) {
  observations$trajectory[i] <- trajectory_number
  time_diff <- as.numeric(difftime(observations$datetime[i + 1], observations$datetime[i], units = "secs"))
  
  if (!is.na(time_diff) && time_diff > 0) {
    speed <- calculate_speed(observations$Latitude[i], observations$Longitude[i], observations$Latitude[i + 1], observations$Longitude[i + 1], time_diff)
    
    if (!is.na(speed) && (time_diff > max_interval * 3600 || speed > max_speed)) {
      trajectory_number <- trajectory_number + 1}}}

observations$trajectory[nrow(observations)] <- trajectory_number

ggplot() +
  geom_sf(data = study_areas, aes(fill = name), color = "black", alpha = 0.5) +
  scale_fill_manual(values = c("Haro Strait" = "green",
                               "Rum Island" = "orange",
                               "Swanson Channel" = "purple",
                               "Boundary Pass" = "red")) +
  geom_sf(data = isles_sf, fill = "grey88", color = "black", alpha = 1) +
  theme_minimal() +
  labs(title = "",
       x = "Longitude",
       y = "Latitude",
       fill = "Study Area") +
  geom_path(data = observations, aes(x = Longitude, y = Latitude, group = trajectory), color = "black", size= 0.15)

write.csv(observations, '/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/New data /SRKW_trajectories2.csv', row.names = FALSE)
write.xlsx(observations, file = "/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/New data /SRKW_trajectories2.xlsx", rowNames = FALSE)

#Ensuite ajouter xlx à excel traj_avant_filtre --> puis on fais les bails --> puis csv etc... tu connais

#pdf boat ####
library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)

# Charger les données des bateaux commerciaux
commercial_boats_data <- read.csv("/Volumes/Extreme SSD/AIS Data/csv final/SPL BOAT /Relevant_Boats_with_Trajectories.csv")
commercial_boats_sf <- st_as_sf(commercial_boats_data, coords = c("LON", "LAT"), crs = 4326)

# Charger les données des zones d'étude
data("nepacLLhigh")
isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

close_polygon <- function(coords) {
  if (!all(coords[1, ] == coords[nrow(coords), ])) {
    coords <- rbind(coords, coords[1, ])  
  }
  return(coords)
}

# Définir les zones d'étude
haro_strait_coords <- close_polygon(matrix(c(
  -123.044091, 48.452751,
  -123.255578, 48.418128,
  -123.352713, 48.667775,
  -123.163219, 48.645984,
  -123.044091, 48.452751), ncol=2, byrow=TRUE))

rum_island_coords <- close_polygon(matrix(c(
  -123.295941, 48.708798,
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.163219, 48.645984,
  -123.352713, 48.667775), ncol=2, byrow=TRUE))

swanson_channel_coords <- close_polygon(matrix(c(
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.262953, 48.875080,
  -123.331232, 48.903328,
  -123.449377, 48.825101,
  -123.295941, 48.708798), ncol=2, byrow=TRUE))

boundary_pass_coords <- close_polygon(matrix(c(
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.173344, 48.680155,
  -123.048909, 48.707786,
  -122.893172, 48.776590,
  -123.090337, 48.825102), ncol=2, byrow=TRUE))

study_areas <- st_sf(
  name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
  geometry = st_sfc(
    st_polygon(list(haro_strait_coords)),
    st_polygon(list(rum_island_coords)),
    st_polygon(list(swanson_channel_coords)),
    st_polygon(list(boundary_pass_coords))
  ),
  crs = 4326
)

# Charger les données des observations
observations <- read.csv("/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories_rum.csv")

# Fichier PDF de sortie
output_pdf <- "/Volumes/Extreme SSD/AIS Data/csv final/Trajectories_and_Boats.pdf"
pdf(output_pdf, width = 10, height = 8)

# Boucle pour chaque trajectoire unique
for (trajectory_id in unique(observations$trajectory)) {
  # Filtrer les données pour cette trajectoire
  trajectory_data <- observations %>% filter(trajectory == trajectory_id)
  
  # Filtrer les bateaux associés à cette trajectoire
  associated_boats <- commercial_boats_data %>%
    filter(Trajectory == trajectory_id) %>%
    st_as_sf(coords = c("LON", "LAT"), crs = 4326)
  
  # Créer le graphique
  p <- ggplot() +
    geom_sf(data = study_areas, aes(fill = name), color = "black", alpha = 0.5) +
    scale_fill_manual(values = c("Haro Strait" = "green",
                                 "Rum Island" = "orange",
                                 "Swanson Channel" = "purple",
                                 "Boundary Pass" = "red")) +
    geom_sf(data = isles_sf, fill = "grey88", color = "black", alpha = 1) +
    geom_path(data = trajectory_data, aes(x = Longitude, y = Latitude, group = trajectory), color = "blue", size = 0.8) +
    geom_sf(data = associated_boats, color = "red", size = 0.6, shape = 20) +
    theme_minimal() +
    labs(title = paste("Trajectory ID:", trajectory_id),
         x = "Longitude",
         y = "Latitude",
         fill = "Study Area")
  
  # Afficher le graphique dans le PDF
  print(p)
}

# Fermer le fichier PDF
dev.off()

#####


###################################### BOAT MAP ############################################################

library(PBSmapping)
library(sf)
library(ggplot2)

# Charger les données des îles
data("nepacLLhigh")

# Limiter la carte à la région d'intérêt
isles <- clipPolys(nepacLLhigh, xlim = c(-123.37, -123.1), ylim = c(48.6, 48.8))

# Convertir les îles en format sf
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  # Correction pour éviter les erreurs de conversion
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

# Charger les données des observations de bateaux
boat_data_path <- "/Volumes/Extreme SSD/AIS Data/Raw/FULL AIS/AIS_with_distances_boat_types_sl_and_spl_filtered.csv"
boat_data <- read.csv(boat_data_path)

# Convertir les données des observations de bateaux en format sf
boat_sf <- st_as_sf(boat_data, coords = c("LON", "LAT"), crs = 4326)

# Plot combiné avec ggplot2
ggplot() +
  geom_sf(data = boat_sf, color = "blue", size = 0.6, shape = 20) +
  geom_sf(data = isles_sf, fill = "grey88", color = "black", alpha = 1) +
  theme_minimal() +
  labs(title = "Boat Observations within the Specified Area",
       x = "Longitude",
       y = "Latitude") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



###################################### BOAT SPL MAP ###################################################################

library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)

# Charger les données des îles
data("nepacLLhigh")

# Limiter la carte à la région d'intérêt
isles <- clipPolys(nepacLLhigh, xlim = c(-123.37, -123.1), ylim = c(48.6, 48.8))

# Convertir les îles en format sf
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  # Correction pour éviter les erreurs de conversion
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

# Charger les données des observations de bateaux
boat_data_path <- "/Volumes/Extreme SSD/AIS Data/Raw/FULL AIS/AIS_with_distances_boat_types_sl_and_spl_filtered.csv"
boat_data <- read.csv(boat_data_path)

# Convertir les données des observations de bateaux en format sf
boat_sf <- st_as_sf(boat_data, coords = c("LON", "LAT"), crs = 4326)

# Créer une heatmap des SPL induits par les bateaux
ggplot() +
  geom_sf(data = isles_sf, fill = "black", color = "black", alpha = 0.4) +
  scale_fill_viridis_c(option = "viridis") +
  geom_point(data = boat_data, aes(x = LON, y = LAT, color = SoundPressureLevel), size = 0.6, shape = 20) +
  scale_color_viridis_c(option = "viridis") +
  theme_minimal() +
  labs(title = "",
       x = "Longitude",
       y = "Latitude",
       fill = "Density",
       color = "Boat SPL (dB re 1µPa)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

###################################### BOAT Lp(sum) MAP #############################################################

library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)
library(lubridate)
library(viridis)

# Charger les données des îles
data("nepacLLhigh")

# Limiter la carte à la région d'intérêt
isles <- clipPolys(nepacLLhigh, xlim = c(-123.37, -123.1), ylim = c(48.6, 48.8))

# Convertir les îles en format sf
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  # Correction pour éviter les erreurs de conversion
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

# Charger les données des observations de bateaux
boat_data_path <- "/Volumes/Extreme SSD/AIS Data/Raw/FULL AIS/AIS_with_distances_boat_types_sl_and_spl_filtered.csv"
boat_data <- read.csv(boat_data_path)

# Convertir les données des observations de bateaux en format sf
boat_sf <- st_as_sf(boat_data, coords = c("LON", "LAT"), crs = 4326)

# Définir une grille encore plus fine
grid_size <- 0.0004  # Taille de chaque carré de la grille, plus petit pour une grille plus détaillée
grid <- st_make_grid(isles_sf, cellsize = grid_size)

# Calculer le lp_sum pour chaque carré de la grille
lp_sum <- function(spl_values) {
  10 * log10(sum(10 ^ (spl_values / 10)))
}

# Joindre les bateaux à la grille et calculer lp_sum
boat_grid <- st_join(st_sf(geometry = grid), boat_sf, join = st_intersects)

# Calculer lp_sum pour chaque carré de la grille
grid_lp_sum <- boat_grid %>%
  group_by(geometry) %>%
  summarise(lp_sum = ifelse(length(SoundPressureLevel) > 0, lp_sum(SoundPressureLevel), 0), .groups = 'drop')

# Créer une heatmap des lp_sum
ggplot() +
  geom_sf(data = grid_lp_sum, aes(fill = lp_sum), color = NA) +
  scale_fill_viridis_c(option = "viridis", na.value = "transparent") +
  geom_sf(data = isles_sf, fill = "grey87", color = "black", alpha = 1) +
  theme_minimal() +
  labs(title = "Heatmap of Accumulated Sound Pressure Levels (lp_sum)",
       x = "Longitude",
       y = "Latitude",
       fill = "lp_sum (dB)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")


###################################### BOAT Lp(sum) MAP interpolé #################################################

library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)
library(lubridate)
library(viridis)
library(akima)  # Pour l'interpolation bilinéaire

# Charger les données des îles
data("nepacLLhigh")

# Limiter la carte à la région d'intérêt
isles <- clipPolys(nepacLLhigh, xlim = c(-123.37, -123.1), ylim = c(48.6, 48.8))

# Convertir les îles en format sf
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  # Correction pour éviter les erreurs de conversion
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

# Charger les données des observations de bateaux
boat_data_path <- "/Volumes/Extreme SSD/AIS Data/Raw/FULL AIS/AIS_with_distances_boat_types_sl_and_spl_filtered.csv"
boat_data <- read.csv(boat_data_path)

# Convertir les données des observations de bateaux en format sf
boat_sf <- st_as_sf(boat_data, coords = c("LON", "LAT"), crs = 4326)

# Définir une grille encore plus fine
grid_size <- 0.0003  # Taille de chaque carré de la grille, plus petit pour une grille plus détaillée
grid <- st_make_grid(isles_sf, cellsize = grid_size)

# Calculer le lp_sum pour chaque carré de la grille
lp_sum <- function(spl_values) {
  10 * log10(sum(10 ^ (spl_values / 10)))
}

# Joindre les bateaux à la grille et calculer lp_sum
boat_grid <- st_join(st_sf(geometry = grid), boat_sf, join = st_intersects)

# Calculer lp_sum pour chaque carré de la grille
grid_lp_sum <- boat_grid %>%
  group_by(geometry) %>%
  summarise(lp_sum = ifelse(length(SoundPressureLevel) > 0, lp_sum(SoundPressureLevel), 0), .groups = 'drop')

# Extraire les coordonnées et valeurs de lp_sum
coords <- st_coordinates(st_centroid(grid_lp_sum))
values <- grid_lp_sum$lp_sum

# Supprimer les valeurs manquantes et infinies
valid_indices <- which(!is.na(values) & is.finite(values))
coords <- coords[valid_indices, ]
values <- values[valid_indices]

# Appliquer l'interpolation bilinéaire
interp_result <- interp(coords[, 1], coords[, 2], values, xo = seq(min(coords[, 1]), max(coords[, 1]), length = 100), yo = seq(min(coords[, 2]), max(coords[, 2]), length = 100))

# Convertir le résultat en format data frame
interp_df <- data.frame(expand.grid(x = interp_result$x, y = interp_result$y), z = as.vector(interp_result$z))

# Définir la zone d'inclusion
inclusion_area_coords <- matrix(c(
  -123.178667, 48.622280, -123.161577, 48.646607, -123.237425, 48.688891, 
  -123.183631, 48.735365, -123.225186, 48.743187, -123.230929, 48.736351, 
  -123.284111, 48.758703, -123.290392, 48.714960, -123.295388, 48.709630, 
  -123.296836, 48.706487, -123.276807, 48.671341, -123.277341, 48.669970, 
  -123.282382, 48.670636, -123.275799, 48.662959, -123.178667, 48.622280
), byrow = TRUE, ncol = 2)

inclusion_area <- st_polygon(list(inclusion_area_coords)) %>%
  st_sfc(crs = 4326)

# Filtrer les points interpolés à l'intérieur de la zone d'inclusion
interp_sf <- st_as_sf(interp_df, coords = c("x", "y"), crs = 4326)
interp_filtered <- st_filter(interp_sf, inclusion_area)

# Extraire les coordonnées et ajouter les colonnes x et y
interp_filtered_coords <- st_coordinates(interp_filtered)
interp_filtered <- as.data.frame(interp_filtered)
interp_filtered$x <- interp_filtered_coords[, 1]
interp_filtered$y <- interp_filtered_coords[, 2]

xlim <- c(-123.31, -123.15)
ylim <- c(48.62, 48.76)

# Créer une heatmap lissée des lp_sum
lpsum <- ggplot() +
  geom_tile(data = interp_filtered, aes(x = x, y = y, fill = z), alpha = 0.8) +
  geom_sf(data = range_poly, fill = "lightblue", alpha = 0, color = "grey10", size = 1.5, linewidth = 1.5) +
  scale_fill_viridis_c(option = "inferno", na.value = "transparent") +
  geom_sf(data = isles_sf, fill = "grey87", color = "black", alpha = 1) +
  geom_text(
    data = zones_labels,
    aes(x = x, y = y, label = label, angle = angle),
    color = "white",
    fontface = "italic",
    size = 4.7
  ) +
  scale_x_continuous(breaks = pretty(xlim, n = 5)) +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    bar_cols = c("grey60", "white"),
    text_col = "white"
  ) +
  labs(
    title = "",
    x = "Longitude",
    y = "Latitude",
    fill = "Lp_sum (dB re 1µPa)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.background = element_rect(fill = "black", color = NA),        # SEULEMENT le fond de la map
    panel.grid.major = element_line(color = "grey30"),
    panel.grid.minor = element_line(color = "grey20"),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5)
    # NE PAS toucher à plot.background
  )

lpsum

save_path <- "/Volumes/Extreme SSD/Others/"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
file_name <- file.path(save_path, "lpsum.png")
ggsave(file_name, plot = lpsum, width = 10, height = 8, dpi = 300)

#####


###################################### CODE RUTH ############################################################################

# Installer et charger les packages nécessaires
install_if_missing <- function(package) {
  if (!require(package, character.only = TRUE)) {
    install.packages(package, dependencies = TRUE)
    library(package, character.only = TRUE)
  }
}

packages <- c("PBSmapping", "MASS", "sp", "mgcv", "raster", "tidyverse", "RColorBrewer", "spatstat", "gdistance", "sf", "maptools")
lapply(packages, install_if_missing)

# Télécharger et installer maptools si nécessaire
pkgFile <- "maptools_1.1-8.tar.gz"
if (!require("maptools", character.only = TRUE)) {
  download.file(url = "https://cran.r-project.org/src/contrib/Archive/maptools/maptools_1.1-8.tar.gz", destfile = pkgFile)
  install.packages(pkgs = pkgFile, type = "source", repos = NULL)
  unlink(pkgFile)
  library(maptools)
}

# Importer le fichier CSV de données
TR166 <- read.csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories.csv')
# Supprimer les données sans information Lat/Long
TR166 <- TR166[!is.na(TR166$Lat), ]

# Fonction de transformation UTM en Latitude/Longitude
UTMtoLATLON <- function(x, y) {
  xy <- data.frame(ID = 1:length(x), X = x, Y = y)
  coordinates(xy) <- c("X", "Y")
  proj4string(xy) <- CRS("+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
  res <- spTransform(xy, CRS("+proj=longlat +datum=WGS84"))
  return(as.data.frame(res))
}

# Définir la fonction de conversion de LAT/LON en UTM
LATLON_toUTM <- function(lat, lon) {
  sf_point <- st_sfc(st_point(c(lon, lat)), crs = 4326)
  st_coordinates(st_transform(sf_point, crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0"))
}

# Transformer les coordonnées et mettre à jour le dataframe
Temp <- cbind(TR166, do.call(rbind, lapply(1:nrow(TR166), function(i) {
  LATLON_toUTM(TR166$Latitude[i], TR166$Longitude[i])
})))

names(Temp) <- ifelse(names(Temp) == 'X', 'UTMx', ifelse(names(Temp) == 'Y', 'UTMy', names(Temp)))
TR166 <- Temp

# Obtenir la basemap du package PBSmapping
data(nepacLLhigh)

# Configurer la fenêtre de tracé
dev.off()
quartz(height = 6, width = 7.68)
par(mfrow = c(1, 1), oma = c(1, 1, .5, .5), mar = c(1, 1.5, 0, 1))

isles <- clipPolys(nepacLLhigh, c(-123.5, -122.85), c(48.4, 48.95))

# Tracer la carte de base
plotMap(isles, col = rgb(0, 0, 0, .3), bg = rgb(0, 0, 0, .1), tck = -.01, border = TRUE, lwd = .5,
        mgp = c(1.9, .7, 0), cex = 1, plt = c(.07, .98, .07, .98), xaxs = 'i', yaxs = 'i', axes = FALSE, xlab = '', ylab = '')
box(col = 'blue', lwd = 1.1)

# Tracer les trajectoires uniques
unique_trajectories <- unique(TR166$trajectory)
for (trajectory in unique_trajectories) {
  points(TR166$Long[TR166$trajectory == trajectory], TR166$Lat[TR166$trajectory == trajectory],
         pch = 16, cex = .8, col = rgb(1, .2, .3, 1), type = 'o')
  if ((trajectory %% 10) == 0) print(trajectory)
}

# Créer les points spatiaux pour les trajectoires
for (trajectory in unique_trajectories) {
  WhalePts <- SpatialPoints(coords = cbind(
    x_coords = TR166$UTMx[TR166$trajectory == trajectory],
    y_coords = TR166$UTMy[TR166$trajectory == trajectory]
  ))
}

# Définir les limites de la carte et convertir en UTM
xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)
zone <- 10

nepacUTMhigh <- nepacLLhigh
attr(nepacUTMhigh, "zone") <- zone
nepacUTMhigh <- convUL(nepacUTMhigh)

temp <- data.frame(PID = 1:4, POS = rep(1, 4), X = c(xlim, xlim), Y = c(ylim, rev(ylim)))
temp <- convUL(as.PolySet(temp, projection = "LL", zone = zone))

x <- range(temp$X)
y <- range(temp$Y)

isles <- clipPolys(nepacUTMhigh, x, y)

# Créer un masque et préparer les polygones
temp <- islespgons <- islespgons3 <- NULL
temp2 <- NULL
count <- 1

idx <- 0
for (i in 1:nrow(isles)) {
  if (isles$POS[i] == 1) {
    idx <- idx + 1
    islespgons <- c(islespgons, list(temp))
    if (!is.null(temp) && (length(unlist(temp)) > 6)) {
      islespgons3 <- c(islespgons3, list(sp::Polygons(list(sp::Polygon(cbind(temp[, 'X'], temp[, 'Y']))), ID = idx)))
    }
    temp <- NULL
    temp2 <- rbind(temp2, c(X = NA, Y = NA))
    temp <- rbind(temp, isles[i, c('X', 'Y')])
    if (i != 1) count <- count + nrow(islespgons[[idx]])
    print(paste(idx, i))
  }
  if (isles$POS[i] != 1) {
    temp <- rbind(temp, isles[i, c('X', 'Y')])
    temp2 <- rbind(temp2, isles[i, c('X', 'Y')])
  }
}

temp2[1, ] <- temp2[2, ]
head(temp2)

# Créer une matrice/raster de l'eau
d1 <- expand.grid(y = seq(y[2], y[1], -.2), x = seq(x[1], x[2], .2))
d2 <- as.matrix(cbind(d1[, 2], d1[, 1]))

# Vérifier les valeurs infinies dans les données
if (any(is.infinite(d2))) {
  stop("Les données contiennent des valeurs infinies.")
}

d1_inout <- !in.out(as.matrix(temp2), d2)

# Créer un raster pour indiquer les zones terrestres/aquatiques
R <- raster(nrow = length(seq(x[1], x[2], .2)),
            ncol = length(seq(y[1], y[2], .2)),
            xmn = x[1], xmx = x[2], ymn = y[1], ymx = y[2])

values(R) <- d1_inout

# Transposer pour obtenir la bonne orientation
tR <- t(R)
Poly <- sp::SpatialPolygons(islespgons3)
RR <- rasterize(Poly, R)

# Définir les cellules terrestres à 0 et les cellules aquatiques à 1
RR[!is.na(RR)] <- 0
RR[is.na(RR)] <- 1

# Préparer une matrice de transition pour le calcul du coût de déplacement
tr1 <- transition(RR, transitionFunction = mean, directions = 8)
tr1 <- geoCorrection(tr1, type = "c")

# Automatiser les trajectoires des baleines
tracks <- NULL
plot(NA, xlim = c(462.9915, 510.9824), ylim = c(5360.881, 5421.908))

for (isl in unique(isles[, 1])) {
  polygon(cbind(isles[isles[, 1] == isl, 4], isles[isles[, 1] == isl, 5]) * 1,
          col = rgb(0, .9, .3, .2), border = "grey10")
}

unique_days <- unique(substr(TR166$trajectory, 1, 10))
for (day in 1:length(unique_days)) {
  if (sum(!is.na(TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'Longitude'])) > 1) {
    NoNaPts <- which(!is.na(TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMx']))
    
    WhalePts <- SpatialPoints(coords = cbind(
      x_coords = TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMx'][NoNaPts] / 1,
      y_coords = TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMy'][NoNaPts] / 1
    ))
    
    for (i in 1:(length(WhalePts) - 1)) {
      if (length(WhalePts[i, ]) > 0 && length(WhalePts[i + 1, ]) > 0) {
        temp_path <- tryCatch(shortestPath(tr1, WhalePts[i, ], WhalePts[i + 1, ], output = "SpatialLines"),
                              error = function(e) NULL)
        if (!is.null(temp_path)) {
          tracks <- rbind(tracks, data.frame(Track = day, Step = i, UTM.x = as.data.frame(geom(temp_path))$x, UTM.y = as.data.frame(geom(temp_path))$y))
          plot(temp_path, add = TRUE, col = rgb(.3, .3, .1, .2), lwd = 3)
          points(TR166$UTMx[substr(TR166$trajectory, 1, 10) == unique_days[day]],
                 TR166$UTMy[substr(TR166$trajectory, 1, 10) == unique_days[day]],
                 pch = 16, cex = .8, col = rgb(.7, .2, .3, .1), type = 'o', lwd = 3, lty = 3)
        }
      }
    }
  }
}



###################################### CODE GGPLOT SRKW TRAJ ############################################################################

install_if_missing <- function(package) {
  if (!require(package, character.only = TRUE)) {
    install.packages(package, dependencies = TRUE)
    library(package, character.only = TRUE)}}

packages <- c("PBSmapping", "MASS", "sp", "mgcv", "raster", "tidyverse", "RColorBrewer", "spatstat", "gdistance", "sf", "maptools")
lapply(packages, install_if_missing)

pkgFile <- "maptools_1.1-8.tar.gz"
if (!require("maptools", character.only = TRUE)) {
  download.file(url = "https://cran.r-project.org/src/contrib/Archive/maptools/maptools_1.1-8.tar.gz", destfile = pkgFile)
  install.packages(pkgs = pkgFile, type = "source", repos = NULL)
  unlink(pkgFile)
  library(maptools)}

#island
data("nepacLLhigh")
isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))

isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

close_polygon <- function(coords) {
  if (!all(coords[1, ] == coords[nrow(coords), ])) {
    coords <- rbind(coords, coords[1, ])}
  return(coords)}

haro_strait_coords <- close_polygon(matrix(c(
  -123.036950, 48.458103, 
  -123.199351, 48.429651, 
  -123.307290, 48.661879, 
  -123.163219, 48.645984), ncol = 2, byrow = TRUE))

rum_island_coords <- close_polygon(matrix(c(
  -123.295941, 48.708798,
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.163219, 48.645984,
  -123.307290, 48.661879), ncol = 2, byrow = TRUE))

swanson_channel_coords <- close_polygon(matrix(c(
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.311058, 48.819573, 
  -123.262953, 48.875080,
  -123.331232, 48.903328,
  -123.372666, 48.837955,
  -123.367854, 48.774577,
  -123.295941, 48.708798), ncol = 2, byrow = TRUE))

boundary_pass_coords <- close_polygon(matrix(c(
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.173344, 48.680155,
  -123.048909, 48.707786,
  -122.971238, 48.788871,
  -123.101630, 48.815896), ncol = 2, byrow = TRUE))

study_areas <- st_sf(
  name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
  geometry = st_sfc(
    st_polygon(list(haro_strait_coords)),
    st_polygon(list(rum_island_coords)),
    st_polygon(list(swanson_channel_coords)),
    st_polygon(list(boundary_pass_coords))),
  crs = 4326) %>%
  st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")

TR166 <- read.csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories_rum.csv')
TR166 <- TR166[!is.na(TR166$Lat), ]

LATLON_toUTM <- function(lat, lon) {
  sf_point <- st_sfc(st_point(c(lon, lat)), crs = 4326)
  st_coordinates(st_transform(sf_point, crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0"))}

Temp <- cbind(TR166, do.call(rbind, lapply(1:nrow(TR166), function(i) {
  LATLON_toUTM(TR166$Latitude[i], TR166$Longitude[i])})))

names(Temp) <- ifelse(names(Temp) == 'X', 'UTMx', ifelse(names(Temp) == 'Y', 'UTMy', names(Temp)))
TR166 <- Temp

tracks <- NULL

unique_trajectories <- unique(TR166$trajectory)

for (trajectory in unique_trajectories) {
  WhalePts <- SpatialPoints(coords = cbind(
    x_coords = TR166$UTMx[TR166$trajectory == trajectory],
    y_coords = TR166$UTMy[TR166$trajectory == trajectory]))}

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)
zone <- 10

nepacUTMhigh <- nepacLLhigh
attr(nepacUTMhigh, "zone") <- zone
nepacUTMhigh <- convUL(nepacUTMhigh)

temp <- data.frame(PID = 1:4, POS = rep(1, 4), X = c(xlim, xlim), Y = c(ylim, rev(ylim)))
temp <- convUL(as.PolySet(temp, projection = "LL", zone = zone))

x <- range(temp$X)
y <- range(temp$Y)

isles <- clipPolys(nepacUTMhigh, x, y)

temp <- islespgons <- islespgons3 <- NULL
temp2 <- NULL
count <- 1

idx <- 0
for (i in 1:nrow(isles)) {
  if (isles$POS[i] == 1) {
    idx <- idx + 1
    islespgons <- c(islespgons, list(temp))
    if (!is.null(temp) && (length(unlist(temp)) > 6)) {
      islespgons3 <- c(islespgons3, list(sp::Polygons(list(sp::Polygon(cbind(temp[, 'X'], temp[, 'Y']))), ID = idx)))}
    temp <- NULL
    temp2 <- rbind(temp2, c(X = NA, Y = NA))
    temp <- rbind(temp, isles[i, c('X', 'Y')])
    if (i != 1) count <- count + nrow(islespgons[[idx]])
    print(paste(idx, i))}
  if (isles$POS[i] != 1) {
    temp <- rbind(temp, isles[i, c('X', 'Y')])
    temp2 <- rbind(temp2, isles[i, c('X', 'Y')])}}

temp2[1, ] <- temp2[2, ]
head(temp2)

d1 <- expand.grid(y = seq(y[2], y[1], -.03), x = seq(x[1], x[2], .03))  # Change the resolution here
d2 <- as.matrix(cbind(d1[, 2], d1[, 1]))

if (any(is.infinite(d2))) {
  stop("Les données contiennent des valeurs infinies.")}

d1_inout <- !in.out(as.matrix(temp2), d2)

R <- raster(nrow = length(seq(x[1], x[2], .03)),  # Change the resolution here
            ncol = length(seq(y[1], y[2], .03)),  # Change the resolution here
            xmn = x[1], xmx = x[2], ymn = y[1], ymx = y[2])

values(R) <- d1_inout

tR <- t(R)
Poly <- sp::SpatialPolygons(islespgons3)
RR <- rasterize(Poly, R)

RR[!is.na(RR)] <- 0
RR[is.na(RR)] <- 1

tr1 <- transition(RR, transitionFunction = mean, directions = 16)  # Increase the number of directions
tr1 <- geoCorrection(tr1, type = "c")

unique_days <- unique(substr(TR166$trajectory, 1, 10))
for (day in 1:length(unique_days)) {
  if (sum(!is.na(TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'Longitude'])) > 1) {
    NoNaPts <- which(!is.na(TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMx']))
    
    WhalePts <- SpatialPoints(coords = cbind(
      x_coords = TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMx'][NoNaPts] / 1,
      y_coords = TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMy'][NoNaPts] / 1))
    
    for (i in 1:(length(WhalePts) - 1)) {
      if (length(WhalePts[i, ]) > 0 && length(WhalePts[i + 1, ]) > 0) {
        temp_path <- tryCatch(shortestPath(tr1, WhalePts[i, ], WhalePts[i + 1, ], output = "SpatialLines"),
                              error = function(e) NULL)
        if (!is.null(temp_path)) {tracks <- rbind(tracks, data.frame(Track = day, Step = i, UTM.x = as.data.frame(geom(temp_path))$x, UTM.y = as.data.frame(geom(temp_path))$y))}}}}}

tracks_df <- as.data.frame(tracks)

write.csv(tracks_df, '/Users/mathiaspouly/Desktop/track_df.csv', row.names = FALSE)
tracks_df <- read_csv('/Users/mathiaspouly/Desktop/track_df.csv')



#___________________________________________#

traj_points_sf <- st_as_sf(tracks_df, coords = c("UTM.x", "UTM.y"), crs = st_crs(study_areas))
zone_idx <- st_within(traj_points_sf, study_areas)
tracks_df$zone <- sapply(zone_idx, function(x) if(length(x) == 0) NA else study_areas$name[x])

tracks_df <- tracks_df %>%
  arrange(Track, Step) %>%
  group_by(Track) %>%
  mutate(
    xend = lead(UTM.x),
    yend = lead(UTM.y),
    zone_start = zone,
    zone_end = lead(zone)
  ) %>%
  ungroup() %>%
  filter(!is.na(xend) & !is.na(yend)) 

zone_colors <- c("Haro Strait" = "#428faa",
                 "Rum Island" = "#40b8ad",
                 "Swanson Channel" = "#45385f",
                 "Boundary Pass" = "#7ecc98")

tracks_df <- na.omit(tracks_df)
#___________________________________________#

library(ncdf4)

download.file(url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D", destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc")

nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
head(order(bath),100)
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")

temp = NULL
for (i in 1:length(gridy))	{ temp = rbind( temp ,data.frame(gridx=gridx,gridy=gridy[i],bath=bath[,i])	)
if(i%%10==0) print(i)}				

ntemp = data.frame(lon=c(lon), lat=c(lat),temp)

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)

ntemp <- ntemp %>%
  filter(lon >= xlim[1], lon <= xlim[2],
         lat >= ylim[1], lat <= ylim[2])

ntemp <- ntemp %>% replace_na(list(bath = 0))

ntemp <- sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326) %>%
  sf::st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
ntemp <- cbind(ntemp, sf::st_coordinates(ntemp))

library(akima)
interp_bathy <- with(ntemp, akima::interp(x = X, y = Y, z = bath, nx = 400, ny = 400)) #REMPLACES PAR LATL LON
interp_df <- as.data.frame(expand.grid(lon = interp_bathy$x, lat = interp_bathy$y))
interp_df$bath <- as.vector(interp_bathy$z)

isobath_levels <- seq(0, 350, by = 50)

n_classes <- length(isobath_levels) - 1
couleurs_degrade <- scales::colour_ramp(c("grey82", "gray12"))(seq(0, 1, length.out = n_classes))

#___________________________________________#

traj <-ggplot() +
  # Bathymétrie
  geom_contour_filled(
    data = interp_df, 
    aes(x = lon, y = lat, z = bath),
    breaks = isobath_levels, alpha = 0.7
  ) +
  # Couleurs bathy (pas de légende !)
  scale_fill_manual(
    values = couleurs_degrade,
    name = "Profondeur (m)",
    guide = "none" # <-- retire la légende profondeur
  ) +
  # Trajets
  geom_segment(
    data = tracks_df,
    aes(x = UTM.x, y = UTM.y, xend = xend, yend = yend, color = zone_start, group = Track),
    size = 0.4
  ) +
  # Couleurs zones
  scale_color_manual(values = zone_colors, na.value = "black") +
  # Contours
  geom_sf(data = study_areas, fill = NA, color = "black", size = 1.1) +
  geom_sf(data = isles_sf, fill = "grey28", color = "black", alpha = 1, size = 0.6) +
  # Axes et labels
  labs(
    x = "Longitude", y = "Latitude",
    color = "Zone"
  ) +
  annotation_scale(
    location = "tr",
    width_hint = 0.22,
    bar_cols = c("grey60", "white"),
    text_col = "black",
    pad_y = unit(0.7, "cm"),
    pad_x = unit(0.8, "cm")
  ) +
  coord_sf(
    xlim = c(463.7317 ,510.9824),
    ylim = c(5360.881 ,5421.908),
    expand = FALSE
  ) +
  # Thème publication
  theme(
    text = element_text(family = "Arial", color = "black", size = 12),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, size = 0.8),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 10, color = "black"),
    axis.ticks = element_line(color = "black", size = 0.4),
    axis.ticks.length = unit(0.18, "cm"),
    legend.background = element_rect(fill = "white", color = "black", size = 0.3),
    legend.key = element_rect(fill = "white", color = NA),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key.size = unit(0.7, "cm"),
    panel.grid.major = element_line(color = "grey94", size = 0.15),
    panel.grid.minor = element_blank(),
    plot.margin = margin(8, 8, 8, 8)
  )


traj 

ggsave(
  filename = "/Volumes/Extreme SSD/Habitat use results/traj_plot.jpg",
  plot = traj, 
  width = 9,         
  height = 9,       
  dpi = 300       
)

###################################### CODE MAP FINAL DESTINATION ######################################

library(dplyr)
library(ggplot2)
library(sf)
library(akima)
library(ncdf4)
library(scales)

# 1. Création des points de trajectoire et association aux zones
traj_points_sf <- st_as_sf(tracks_df, coords = c("UTM.x", "UTM.y"), crs = st_crs(study_areas))
zone_idx <- st_within(traj_points_sf, study_areas)
tracks_df$zone <- sapply(zone_idx, function(x) if(length(x) == 0) NA else study_areas$name[x])

# 2. Construction du dataframe de segments et ajout de la zone finale
tracks_df <- tracks_df %>%
  arrange(Track, Step) %>%
  group_by(Track) %>%
  mutate(
    xend = lead(UTM.x),
    yend = lead(UTM.y),
    zone_start = zone,
    zone_end = lead(zone),
    final_zone = last(na.omit(zone))
  ) %>%
  ungroup() %>%
  filter(!is.na(xend) & !is.na(yend)) 

# 3. Couleurs des zones
zone_colors <- c("Haro Strait" = "#428faa",
                 "Rum Island" = "#40b8ad",
                 "Swanson Channel" = "#45385f",
                 "Boundary Pass" = "#7ecc98")

# 4. Manipulation bathymétrique
download.file(
  url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D",
  destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc"
)

nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")

temp = NULL
for (i in 1:length(gridy)) {
  temp = rbind(temp, data.frame(gridx=gridx, gridy=gridy[i], bath=bath[,i]))
  if(i %% 10 == 0) print(i)
}

ntemp = data.frame(lon = c(lon), lat = c(lat), temp)

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)

ntemp <- ntemp %>%
  filter(lon >= xlim[1], lon <= xlim[2],
         lat >= ylim[1], lat <= ylim[2])

ntemp <- ntemp %>% tidyr::replace_na(list(bath = 0))

ntemp <- sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326) %>%
  sf::st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
ntemp <- cbind(ntemp, sf::st_coordinates(ntemp))

interp_bathy <- with(ntemp, akima::interp(x = X, y = Y, z = bath, nx = 400, ny = 400))
interp_df <- as.data.frame(expand.grid(lon = interp_bathy$x, lat = interp_bathy$y))
interp_df$bath <- as.vector(interp_bathy$z)

isobath_levels <- seq(0, 350, by = 50)
n_classes <- length(isobath_levels) - 1
couleurs_degrade <- scales::colour_ramp(c("grey82", "gray12"))(seq(0, 1, length.out = n_classes))

# 5. Plot des trajectoires colorées par la zone du dernier point
traj <- ggplot() +
  # Bathymétrie
  geom_contour_filled(
    data = interp_df, 
    aes(x = lon, y = lat, z = bath),
    breaks = isobath_levels, alpha = 0.7
  ) +
  scale_fill_manual(
    values = couleurs_degrade,
    name = "Profondeur (m)",
    guide = "none"
  ) +
  # Trajets colorés par la zone finale
  geom_segment(
    data = tracks_df,
    aes(x = UTM.x, y = UTM.y, xend = xend, yend = yend, color = final_zone, group = Track),
    size = 0.4
  ) +
  scale_color_manual(values = zone_colors, na.value = "black") +
  geom_sf(data = study_areas, fill = NA, color = "black", size = 1.1) +
  geom_sf(data = isles_sf, fill = "grey28", color = "black", alpha = 1, size = 0.6) +
  labs(
    x = "Longitude", y = "Latitude",
    color = "Direction"
  ) +
  annotation_scale(
    location = "tr",
    width_hint = 0.22,
    bar_cols = c("grey60", "white"),
    text_col = "black",
    pad_y = unit(0.7, "cm"),
    pad_x = unit(0.8, "cm")
  ) +
  coord_sf(
    xlim = c(463.7317 ,510.9824),
    ylim = c(5360.881 ,5421.908),
    expand = FALSE
  ) +
  theme(
    text = element_text(family = "Arial", color = "black", size = 12),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, size = 0.8),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 10, color = "black"),
    axis.ticks = element_line(color = "black", size = 0.4),
    axis.ticks.length = unit(0.18, "cm"),
    legend.background = element_rect(fill = "white", color = "black", size = 0.3),
    legend.key = element_rect(fill = "white", color = NA),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key.size = unit(0.7, "cm"),
    panel.grid.major = element_line(color = "grey94", size = 0.15),
    panel.grid.minor = element_blank(),
    plot.margin = margin(8, 8, 8, 8)
  )

traj

ggsave(
  filename = "/Volumes/Extreme SSD/Habitat use results/traj_plot.jpg",
  plot = traj, 
  width = 9,         
  height = 9,       
  dpi = 300       
)


###################################### CODE MAP FINAL DESTINATION TRIPLE ###################################### 
# LIBRAIRIES
library(dplyr)
library(ggplot2)
library(sf)
library(akima)
library(ncdf4)
library(scales)
library(patchwork)

# 1. Création des points de trajectoire et association aux zones
traj_points_sf <- st_as_sf(tracks_df, coords = c("UTM.x", "UTM.y"), crs = st_crs(study_areas))
zone_idx <- st_within(traj_points_sf, study_areas)
tracks_df$zone <- sapply(zone_idx, function(x) if(length(x) == 0) NA else study_areas$name[x])

# 2. Construction du dataframe de segments et ajout de la zone finale
tracks_df <- tracks_df %>%
  arrange(Track, Step) %>%
  group_by(Track) %>%
  mutate(
    xend = lead(UTM.x),
    yend = lead(UTM.y),
    zone_start = zone,
    zone_end = lead(zone),
    final_zone = last(na.omit(zone))
  ) %>%
  ungroup() %>%
  filter(!is.na(xend) & !is.na(yend)) 

# 3. Couleurs des zones
zone_colors <- c("Haro Strait" = "#2b6b86",
                 "Swanson Channel" = "#45385f",
                 "Boundary Pass" = "#7ecc98")

# 4. Manipulation bathymétrique
download.file(
  url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D",
  destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc"
)

nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")

temp = NULL
for (i in 1:length(gridy)) {
  temp = rbind(temp, data.frame(gridx=gridx, gridy=gridy[i], bath=bath[,i]))
  if(i %% 10 == 0) print(i)
}

ntemp = data.frame(lon = c(lon), lat = c(lat), temp)

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)

ntemp <- ntemp %>%
  filter(lon >= xlim[1], lon <= xlim[2],
         lat >= ylim[1], lat <= ylim[2])

ntemp <- ntemp %>% tidyr::replace_na(list(bath = 0))

ntemp <- sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326) %>%
  sf::st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
ntemp <- cbind(ntemp, sf::st_coordinates(ntemp))

interp_bathy <- with(ntemp, akima::interp(x = X, y = Y, z = bath, nx = 400, ny = 400))
interp_df <- as.data.frame(expand.grid(lon = interp_bathy$x, lat = interp_bathy$y))
interp_df$bath <- as.vector(interp_bathy$z)

isobath_levels <- seq(0, 350, by = 50)
n_classes <- length(isobath_levels) - 1
couleurs_degrade <- scales::colour_ramp(c("grey82", "gray12"))(seq(0, 1, length.out = n_classes))

# 5. Génération des 3 cartes individuelles pour chaque zone
zones_to_plot <- c("Haro Strait", "Swanson Channel", "Boundary Pass") # adapte selon tes besoins

traj_plots <- lapply(seq_along(zones_to_plot), function(i) {
  this_zone <- zones_to_plot[i]
  p <- ggplot() +
    geom_contour_filled(
      data = interp_df,
      aes(x = lon, y = lat, z = bath),
      breaks = isobath_levels, alpha = 0.7
    ) +
    scale_fill_manual(
      values = couleurs_degrade,
      name = "Profondeur (m)",
      guide = "none"
    ) +
    geom_segment(
      data = subset(tracks_df, final_zone == this_zone),
      aes(x = UTM.x, y = UTM.y, xend = xend, yend = yend, group = Track),
      color = zone_colors[this_zone],
      size = 0.7
    ) +
    labs(
      x = "Longitude", y = "Latitude",
      title = paste0("Direction : ", this_zone)
    ) +
    geom_sf(data = study_areas, fill = NA, color = "black", size = 1.1) +
    geom_sf(data = isles_sf, fill = "grey20", color = "black", alpha = 1, size = 0.6) +
    annotation_scale(
      location = "tr",
      width_hint = 0.22,
      bar_cols = c("grey60", "white"),
      text_col = "black",
      pad_y = unit(0.7, "cm"),
      pad_x = unit(0.8, "cm")
    ) +
    coord_sf(
      xlim = c(463.7317 ,510.9824),
      ylim = c(5360.881 ,5421.908),
      expand = FALSE
    ) +
    theme(
      text = element_text(family = "Arial", color = "black", size = 12),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      panel.border = element_rect(color = "black", fill = NA, size = 0.8),
      axis.title = element_text(size = 13, face = "bold"),
      axis.text = element_text(size = 10, color = "black"),
      axis.ticks = element_line(color = "black", size = 0.4),
      axis.ticks.length = unit(0.18, "cm"),
      legend.background = element_rect(fill = "white", color = "black", size = 0.3),
      legend.key = element_rect(fill = "white", color = NA),
      legend.title = element_text(size = 12, face = "bold"),
      legend.text = element_text(size = 10),
      legend.key.size = unit(0.7, "cm"),
      panel.grid.major = element_line(color = "grey94", size = 0.15),
      panel.grid.minor = element_blank(),
      plot.margin = margin(8, 8, 8, 8),
      ## Ce qui suit centre et colle le titre :
      plot.title = element_text(
        hjust = 0.5,                # Centrage horizontal
        face = "bold", size = 16,   # Optionnel : style du titre
        margin = margin(b = 5)      # Optionnel : espace sous le titre
      ),
      plot.title.position = "plot"  # Colle le titre au plot
    ) 
  # On retire l'axe X pour les plots 2 et 3 uniquement
  if (i != 1) {
    p <- p + theme(axis.ticks.y = element_blank(),axis.title.y = element_blank(), axis.text.y = element_blank())
  }
  p
})

# 6. Assembler les cartes côte à côte avec patchwork
traj_grid <- traj_plots[[1]] + traj_plots[[2]] + traj_plots[[3]] + patchwork::plot_layout(ncol = 3)

# 7. Exporter la figure unique
ggsave(
  filename = "/Volumes/Extreme SSD/Habitat use results/traj_plot_grid.jpg",
  plot = traj_grid,
  width = 16,    # 3 x 9 pour garder le ratio
  height = 7,
  dpi = 300
)

#####


nb_swanson <- sum(SRKW_summary$direction == "towards Swanson Channel", na.rm = TRUE)
nb_total <- sum(!is.na(SRKW_summary$direction))

(nb_swanson / nb_total) * 100

nb_swanson <- sum(SRKW_summary$direction == "towards Haro Strait", na.rm = TRUE)
nb_total <- sum(!is.na(SRKW_summary$direction))

(nb_swanson / nb_total) * 100


nb_swanson <- sum(SRKW_summary$direction == "towards Boundary Pass", na.rm = TRUE)
nb_total <- sum(!is.na(SRKW_summary$direction))

(nb_swanson / nb_total) * 100







###################################### ANALYSE TRAJ ############################################################################
# SEASON MAP -----

install_if_missing <- function(package) {
  if (!require(package, character.only = TRUE)) {
    install.packages(package, dependencies = TRUE)
    library(package, character.only = TRUE)}}

packages <- c("PBSmapping", "MASS", "sp", "mgcv", "raster", "tidyverse", "RColorBrewer", "spatstat", "gdistance", "sf", "maptools")
lapply(packages, install_if_missing)

pkgFile <- "maptools_1.1-8.tar.gz"
if (!require("maptools", character.only = TRUE)) {
  download.file(url = "https://cran.r-project.org/src/contrib/Archive/maptools/maptools_1.1-8.tar.gz", destfile = pkgFile)
  install.packages(pkgs = pkgFile, type = "source", repos = NULL)
  unlink(pkgFile)
  library(maptools)}

#island
data("nepacLLhigh")
isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))

isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0") %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

close_polygon <- function(coords) {
  if (!all(coords[1, ] == coords[nrow(coords), ])) {
    coords <- rbind(coords, coords[1, ])}
  return(coords)}

haro_strait_coords <- close_polygon(matrix(c(
  -123.044091, 48.452751,
  -123.255578, 48.418128,
  -123.352713, 48.667775,
  -123.163219, 48.645984,
  -123.044091, 48.452751), ncol = 2, byrow = TRUE))

rum_island_coords <- close_polygon(matrix(c(
  -123.295941, 48.708798,
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.163219, 48.645984,
  -123.352713, 48.667775), ncol = 2, byrow = TRUE))

swanson_channel_coords <- close_polygon(matrix(c(
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.262953, 48.875080,
  -123.331232, 48.903328,
  -123.449377, 48.825101,
  -123.295941, 48.708798), ncol = 2, byrow = TRUE))

boundary_pass_coords <- close_polygon(matrix(c(
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.173344, 48.680155,
  -123.048909, 48.707786,
  -122.893172, 48.776590,
  -123.090337, 48.825102), ncol = 2, byrow = TRUE))

study_areas <- st_sf(
  name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
  geometry = st_sfc(
    st_polygon(list(haro_strait_coords)),
    st_polygon(list(rum_island_coords)),
    st_polygon(list(swanson_channel_coords)),
    st_polygon(list(boundary_pass_coords))),
  crs = 4326) %>%
  st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")

TR166 <- read.csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories.csv')
TR166 <- TR166[!is.na(TR166$Lat), ]

LATLON_toUTM <- function(lat, lon) {
  sf_point <- st_sfc(st_point(c(lon, lat)), crs = 4326)
  st_coordinates(st_transform(sf_point, crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0"))}

Temp <- cbind(TR166, do.call(rbind, lapply(1:nrow(TR166), function(i) {
  LATLON_toUTM(TR166$Latitude[i], TR166$Longitude[i])})))

names(Temp) <- ifelse(names(Temp) == 'X', 'UTMx', ifelse(names(Temp) == 'Y', 'UTMy', names(Temp)))
TR166 <- Temp

tracks <- NULL

unique_trajectories <- unique(TR166$trajectory)
for (trajectory in unique_trajectories) {
  points(TR166$Long[TR166$trajectory == trajectory], TR166$Lat[TR166$trajectory == trajectory],
         pch = 16, cex = .8, col = rgb(1, .2, .3, 1), type = 'o')
  if ((trajectory %% 10) == 0) print(trajectory)}

for (trajectory in unique_trajectories) {
  WhalePts <- SpatialPoints(coords = cbind(
    x_coords = TR166$UTMx[TR166$trajectory == trajectory],
    y_coords = TR166$UTMy[TR166$trajectory == trajectory]))}

xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)
zone <- 10

nepacUTMhigh <- nepacLLhigh
attr(nepacUTMhigh, "zone") <- zone
nepacUTMhigh <- convUL(nepacUTMhigh)

temp <- data.frame(PID = 1:4, POS = rep(1, 4), X = c(xlim, xlim), Y = c(ylim, rev(ylim)))
temp <- convUL(as.PolySet(temp, projection = "LL", zone = zone))

x <- range(temp$X)
y <- range(temp$Y)

isles <- clipPolys(nepacUTMhigh, x, y)

temp <- islespgons <- islespgons3 <- NULL
temp2 <- NULL
count <- 1

idx <- 0
for (i in 1:nrow(isles)) {
  if (isles$POS[i] == 1) {
    idx <- idx + 1
    islespgons <- c(islespgons, list(temp))
    if (!is.null(temp) && (length(unlist(temp)) > 6)) {
      islespgons3 <- c(islespgons3, list(sp::Polygons(list(sp::Polygon(cbind(temp[, 'X'], temp[, 'Y']))), ID = idx)))}
    temp <- NULL
    temp2 <- rbind(temp2, c(X = NA, Y = NA))
    temp <- rbind(temp, isles[i, c('X', 'Y')])
    if (i != 1) count <- count + nrow(islespgons[[idx]])
    print(paste(idx, i))}
  if (isles$POS[i] != 1) {
    temp <- rbind(temp, isles[i, c('X', 'Y')])
    temp2 <- rbind(temp2, isles[i, c('X', 'Y')])}}

temp2[1, ] <- temp2[2, ]
head(temp2)

d1 <- expand.grid(y = seq(y[2], y[1], -.1), x = seq(x[1], x[2], .1))  # Change the resolution here
d2 <- as.matrix(cbind(d1[, 2], d1[, 1]))

if (any(is.infinite(d2))) {
  stop("Les données contiennent des valeurs infinies.")}

d1_inout <- !in.out(as.matrix(temp2), d2)

R <- raster(nrow = length(seq(x[1], x[2], .1)),  # Change the resolution here
            ncol = length(seq(y[1], y[2], .1)),  # Change the resolution here
            xmn = x[1], xmx = x[2], ymn = y[1], ymx = y[2])

values(R) <- d1_inout

tR <- t(R)
Poly <- sp::SpatialPolygons(islespgons3)
RR <- rasterize(Poly, R)

RR[!is.na(RR)] <- 0
RR[is.na(RR)] <- 1

tr1 <- transition(RR, transitionFunction = mean, directions = 16)  # Increase the number of directions
tr1 <- geoCorrection(tr1, type = "c")

unique_days <- unique(substr(TR166$trajectory, 1, 10))
for (day in 1:length(unique_days)) {
  if (sum(!is.na(TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'Longitude'])) > 1) {
    NoNaPts <- which(!is.na(TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMx']))
    
    WhalePts <- SpatialPoints(coords = cbind(
      x_coords = TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMx'][NoNaPts] / 1,
      y_coords = TR166[substr(TR166$trajectory, 1, 10) == unique_days[day], 'UTMy'][NoNaPts] / 1))
    
    for (i in 1:(length(WhalePts) - 1)) {
      if (length(WhalePts[i, ]) > 0 && length(WhalePts[i + 1, ]) > 0) {
        temp_path <- tryCatch(shortestPath(tr1, WhalePts[i, ], WhalePts[i + 1, ], output = "SpatialLines"),
                              error = function(e) NULL)
        if (!is.null(temp_path)) {tracks <- rbind(tracks, data.frame(Track = day, Step = i, UTM.x = as.data.frame(geom(temp_path))$x, UTM.y = as.data.frame(geom(temp_path))$y))}}}}}

tracks_df <- as.data.frame(tracks)

# Associe la saison à chaque Track dans tracks_df
tracks_df$Season <- NA
for (track in unique(tracks_df$Track)) {
  season <- unique(TR166$Season[substr(TR166$trajectory, 1, 10) == unique_days[track]])
  tracks_df$Season[tracks_df$Track == track] <- season[1]
}

ggplot() +
  geom_sf(data = study_areas, aes(fill = name), alpha = 0.6) +
  scale_fill_manual(values = c(
    "Haro Strait" = "#428faa",
    "Rum Island" = "#40b8ad",
    "Swanson Channel" = "#45385f",
    "Boundary Pass" = "#ade2bf"
  )) +
  geom_path(
    data = tracks_df,
    aes(x = UTM.x, y = UTM.y, group = Track),
    color = "black", size = 0.3
  ) +
  geom_sf(data = isles_sf, fill = "grey88", color = "black", alpha = 1) +
  labs(
    x = "Longitude",
    y = "Latitude",
    fill = "Study Area"
  ) +
  facet_wrap(~ Season) +
  theme_minimal(base_size = 15) +
  theme(
    plot.title = element_text(hjust = 0.2),
    strip.text = element_text(face = "bold", size = 12, color = "black"),
    strip.background = element_rect(fill = "white", color = NA)
  )

length(tracks_df$Season)



# TRAJ DISTRIBUTION ----

library(tidyverse)
library(lubridate)

SRKW_summary <- read_csv("/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/New idea/SRKW_summary.csv") %>%
  mutate(
    date = as.Date(datetime),
    month = floor_date(date, "month")
  ) %>%
  drop_na(month, direction)

palette_direction <- c(
  "towards Haro Strait" = "#428faa",
  "towards Swanson Channel" = "#45385f",
  "towards Boundary Pass" = "#ade2bf"
)

plot <- SRKW_summary %>%
  count(month, direction) %>%
  ggplot(aes(x = month, y = n, fill = direction)) +
  geom_col(position = "stack", color = "black") +
  scale_fill_manual(values = palette_direction) +
  scale_x_date(
    date_labels = "%b %Y",
    date_breaks = "2 months"
  ) +
  scale_y_continuous(
    breaks = function(x) seq(0, max(x), by = 1),   # n'affiche que des entiers
    expand = c(0,0)
  ) +
  labs(
    title = "",
    x = "Month",
    y = "Number of trajectories",
    fill = "Direction"
  ) +
  theme_bw(base_size = 13) +
  theme(
    panel.border = element_rect(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "right",  
    legend.key.size = unit(0.4, "cm"), 
    legend.text = element_text(size = 8),  
    legend.title = element_text(size = 9), 
    axis.text.x = element_text(angle = 45, hjust = 1))

save_path <- "/Volumes/Extreme SSD/Habitat use results/"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
file_name <- file.path(save_path, "distribution.png")
ggsave(file_name, plot = plot, width = 12, height = 5, dpi = 300)

#####


###################################### MAP FINAL DISCUSSION ############################################################################
# CURRENT DIRECTION + SPEED MAP ----

library(PBSmapping)
library(sf)
library(ggplot2)
library(dplyr)
library(ncdf4)
library(rerddap)
library(viridis)

# 1. Préparation de la carte
data("nepacLLhigh")
xlim <- c(-123.5, -122.85)
ylim <- c(48.4, 48.95)

isles <- clipPolys(nepacLLhigh, xlim = xlim, ylim = ylim)
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%  
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

# 2. Construction de la grille fine
cell_size <- 0.01 #best = 0.02 pour l'instant
lon_grid <- seq(xlim[1], xlim[2], by = cell_size)
lat_grid <- seq(ylim[1], ylim[2], by = cell_size)
grid <- expand.grid(lon = lon_grid, lat = lat_grid)

# 3. Charger bathy pour conversion lon/lat → gridX/gridY (pas de déroulage !)
nc_bath <- nc_open("/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc")
lon_bathy <- ncvar_get(nc_bath, "longitude")
lat_bathy <- ncvar_get(nc_bath, "latitude")
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")
nc_close(nc_bath)

find_nearest_ij <- function(lon_pt, lat_pt, lon_mat, lat_mat) {
  dists <- (lon_mat - lon_pt)^2 + (lat_mat - lat_pt)^2
  idx <- which(dists == min(dists), arr.ind=TRUE)
  return(idx[1,])
}

grid$gridx <- NA
grid$gridy <- NA
for (i in 1:nrow(grid)) {
  ij <- find_nearest_ij(grid$lon[i], grid$lat[i], lon_bathy, lat_bathy)
  grid$gridx[i] <- gridx[ij[1]]
  grid$gridy[i] <- gridy[ij[2]]
}

# 4. Extraction des courants (surface, date choisie)
url <- "https://salishsea.eos.ubc.ca/erddap/"
t0 <- "2024-05-29T20:45:00Z"

get_griddap_val <- function(dataset_id, varname, gridx, gridy, time, depth=0) {
  outInfo <- info(dataset_id, url = url)
  v <- tryCatch({
    res <- griddap(
      outInfo,
      time = c(time, time),
      depth = c(depth, depth),
      gridX = c(gridx, gridx),
      gridY = c(gridy, gridy)
    )
    res$data[[varname]][1]
  }, error = function(e) NA)
  return(v)
}

grid$u <- NA
grid$v <- NA
for (i in 1:nrow(grid)) {
  grid$u[i] <- get_griddap_val("ubcSSg3DuGridFields1hV21-11", "uVelocity", grid$gridx[i], grid$gridy[i], t0)
  grid$v[i] <- get_griddap_val("ubcSSg3DvGridFields1hV21-11", "vVelocity", grid$gridx[i], grid$gridy[i], t0)
  if (i %% 20 == 0) cat(i, "of", nrow(grid), "\n")
}

grid <- grid %>%
  mutate(
    norm = sqrt(u^2 + v^2),
    current_dir = (atan2(v, u) * 180 / pi + 360) %% 360
  )

# 6. Calcul de la vitesse
grid$norm <- sqrt(grid$u^2 + grid$v^2)

# 7. Création des polygones carrés colorés
make_square <- function(lon, lat, size) {
  st_polygon(list(matrix(
    c(
      lon - size/2, lat - size/2,
      lon + size/2, lat - size/2,
      lon + size/2, lat + size/2,
      lon - size/2, lat + size/2,
      lon - size/2, lat - size/2
    ), ncol=2, byrow=TRUE
  )))
}
cell_polys <- st_sfc(lapply(1:nrow(grid), function(i) make_square(grid$lon[i], grid$lat[i], cell_size)), crs=4326)
cell_sf <- st_sf(geometry=cell_polys, norm=grid$norm, lon=grid$lon, lat=grid$lat, u=grid$u, v=grid$v)

# 8. Traj
track_df_env <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')
traj_num <- 100 # <-- Change ce numéro selon la trajectoire désirée

#84 = Cool vers Swanson 
#100 (depuis boundary) + 195 (depuis swanson)  = Cool vers Haro
#96  = Cool vers Boundary

traj <- track_df_env %>% filter(trajectory == traj_num)

library(grid) 
traj_arrow <- tail(traj, 2)

current <- ggplot() +
  geom_sf(data = cell_sf, aes(fill = norm), color = "grey20", size = 0.02) +
  geom_segment(
    data = grid %>% filter(!is.na(u) & !is.na(v)),
    aes(
      x = lon, y = lat,
      xend = lon + 0.009 * u / norm,
      yend = lat + 0.009 * v / norm
    ),
    color = "white", arrow = arrow(length = unit(0.09, "cm")), size = 0.25
  ) +
  geom_sf(data = isles_sf, fill = "grey88", color = "black", alpha = 1) +
  # --- La trajectoire (ligne rouge) ---
  geom_path(data = traj, aes(x = Longitude, y = Latitude), color = "white", size = 1.2) +
  # --- Ajouter la flèche sur le dernier segment ---
  geom_segment(
    data = data.frame(
      x = traj_arrow$Longitude[1],
      y = traj_arrow$Latitude[1],
      xend = traj_arrow$Longitude[2],
      yend = traj_arrow$Latitude[2]
    ),
    aes(x = x, y = y, xend = xend, yend = yend),
    arrow = arrow(length = unit(0.3, "cm"), type = "open"),
    color = "white", size = 1.6
  ) +
  annotation_scale(
    location = "tr",
    width_hint = 0.25,
    bar_cols = c("grey60", "white"),
    text_col = "white",
    pad_y = unit(0.7, "cm"),
    pad_x = unit(0.8, "cm")
  ) +
  geom_point(data = traj, aes(x = Longitude, y = Latitude), color = "white", size = 1) +
  scale_fill_viridis(option = "G", name = "speed (m/s)") +
  theme_minimal() +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(title = "",
       x = "Longitude", y = "Latitude") +
  theme(
    text = element_text(family = "Arial", color = "black", size = 12),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(color = "black", fill = NA, size = 0.8),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 10, color = "black"),
    axis.ticks = element_line(color = "black", size = 0.4),
    axis.ticks.length = unit(0.18, "cm"),
    legend.background = element_rect(fill = "white", color = "black", size = 0.3),
    legend.key = element_rect(fill = "white", color = NA),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key.size = unit(0.7, "cm"),
    panel.grid.major = element_line(color = "grey94", size = 0.15),
    panel.grid.minor = element_blank(),
    plot.margin = margin(8, 8, 8, 8),
    legend.position = "right")

save_path <- "/Volumes/Extreme SSD/Habitat use results/"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
file_name <- file.path(save_path, "current.png")
ggsave(file_name, plot = current, width = 9, height = 9, dpi = 300)

# BOAT + NOISE MAP ----- 
library(tidyverse)
library(sf)
library(viridis)
library(ggplot2)
library(PBSmapping)
library(ggrepel)
library(marmap)
library(ggspatial)
library(cowplot)

# Charger les trajectoires animales avec l'environnement
track_df_env <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')

# Charger la carte du littoral
data("nepacLLhigh")
isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
isles_sf <- isles %>%
  mutate(PID = as.integer(PID)) %>%
  st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
  group_by(PID) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast("POLYGON") %>%
  st_make_valid()

# Fonction pour fermer les polygones
close_polygon <- function(coords) {
  if (!all(coords[1, ] == coords[nrow(coords), ])) {
    coords <- rbind(coords, coords[1, ])}
  return(coords)
}

# Définition des polygones des zones d'étude
haro_strait_coords <- close_polygon(matrix(c(
  -123.036950, 48.458103, 
  -123.199351, 48.429651, 
  -123.307290, 48.661879, 
  -123.163219, 48.645984), ncol = 2, byrow = TRUE))

rum_island_coords <- close_polygon(matrix(c(
  -123.295941, 48.708798,
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.163219, 48.645984,
  -123.307290, 48.661879), ncol = 2, byrow = TRUE))

swanson_channel_coords <- close_polygon(matrix(c(
  -123.290507, 48.715034,
  -123.283423, 48.756558,
  -123.311058, 48.819573, 
  -123.262953, 48.875080,
  -123.331232, 48.903328,
  -123.372666, 48.837955,
  -123.367854, 48.774577,
  -123.295941, 48.708798), ncol = 2, byrow = TRUE))

boundary_pass_coords <- close_polygon(matrix(c(
  -123.184077, 48.735570,
  -123.237442, 48.688946,
  -123.173344, 48.680155,
  -123.048909, 48.707786,
  -122.971238, 48.788871,
  -123.101630, 48.815896), ncol = 2, byrow = TRUE))

study_areas <- st_sf(
  name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
  geometry = st_sfc(
    st_polygon(list(haro_strait_coords)),
    st_polygon(list(rum_island_coords)),
    st_polygon(list(swanson_channel_coords)),
    st_polygon(list(boundary_pass_coords))),
  crs = 4326) %>%
  st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")

# Conversion des points de trajectoire en objets spatiaux
track_points_sf <- st_as_sf(track_df_env, coords = c("UTM.x", "UTM.y"), crs = st_crs(study_areas))
zone_idx <- st_within(track_points_sf, study_areas)
track_df_env$zone <- sapply(zone_idx, function(x) if(length(x) == 0) NA else study_areas$name[x])

track_df_env <- track_df_env %>%
  mutate(
    color_type = ifelse(zone == "Rum Island", "spl_rum", "noir")
  )

# Charger les données des bateaux commerciaux
commercial_boats_data <- read_csv("/Volumes/Extreme SSD/AIS Data/csv final/SPL BOAT /Relevant_Boats_with_Trajectories.csv")

# Sélection de la trajectoire à afficher
traj_num <- c(100)    # Remplace 84 si besoin
track_sel <- track_df_env %>% filter(trajectory %in% traj_num)

# On suppose qu'il y a une colonne "Trajectory" dans commercial_boats_data correspondant à "trajectory" dans track_df_env
boats_sel <- commercial_boats_data %>%
  filter(Trajectory %in% traj_num) %>%
  st_as_sf(coords = c("LON", "LAT"), crs = 4326) %>%
  st_transform(crs = st_crs(study_areas)) # Assure la même projection

# --- Garder uniquement les bateaux situés dans Rum Island ---
rum_island_sf <- study_areas %>% filter(name == "Rum Island")
boats_sel_rum <- boats_sel[st_within(boats_sel, rum_island_sf, sparse = FALSE)[,1],]

# --- Construction des segments pour chemin continu ---
track_sel <- track_sel %>%
  arrange(trajectory, Step) %>%
  group_by(trajectory) %>%
  mutate(
    xend = lead(UTM.x),
    yend = lead(UTM.y),
    color_type_end = lead(color_type),
    spl_end = lead(X100.1000)
  ) %>%
  ungroup() %>%
  filter(!is.na(xend), !is.na(yend))

#Bathy 
xlim <- c(-123.31, -123.15)
ylim <- c(48.62, 48.76)

bathy <- getNOAA.bathy(
  lon1 = min(xlim), lon2 = max(xlim),
  lat1 = min(ylim), lat2 = max(ylim),
  resolution = 0.00001
)

bathy_df <- marmap::fortify.bathy(bathy)

bathy_palette <- colorRampPalette(c("grey85", "grey20"))


# --- Visualisation ---
ggplot() +
  scale_fill_gradientn(
    colours = bathy_palette(100),
    limits = range(bathy_df$z, na.rm = TRUE),
    name = "Profondeur (m)",
    guide = "none"
  ) +
  geom_sf(data = study_areas, fill = NA, color = "grey90", size = 1) +
  geom_sf(data = isles_sf, fill = "grey18", color = "black", alpha = 1) +
  geom_sf(data = boats_sel_rum, color = "lightblue", size = 0.1, shape = 21, fill = "lightblue", alpha = 0.6) +
  # Segments blancs hors Rum
  geom_segment(
    data = track_sel %>% filter(color_type == "noir"),
    aes(x = UTM.x, y = UTM.y, xend = xend, yend = yend),
    color = "white", size = 1.5, lineend = "round"
  ) +
  # Segments colorés dans Rum
  geom_segment(
    data = track_sel %>% filter(color_type == "spl_rum"),
    aes(x = UTM.x, y = UTM.y, xend = xend, yend = yend, color = X100.1000),
    size = 1.5, lineend = "round"
  ) +
  scale_color_viridis(
    name = "SPL Rum Island (dB re 1μPa)",
    option = "inferno",
    limits = c(70, 100)
  ) +
  theme_dark() +
  labs(x = "UTM.x", y = "UTM.y") +
  guides(color = guide_colorbar(title.position = "top")) +
  theme(legend.position = "right")

#####


###################################### MAP VIDEO ############################################################################
# GIF TRAJECTORY ----

      # ---- LIBRAIRIES --
      library(tidyverse)
      library(sf)
      library(ggplot2)
      library(gganimate)
      library(ggspatial)
      library(viridis)
      library(gifski)
      library(av)
      
      # ---- PARAMÈTRES --
      
      tracks_df <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')
      
      data("nepacLLhigh")
      isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
      
      isles_sf <- isles %>%
        mutate(PID = as.integer(PID)) %>%
        st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
        group_by(PID) %>%
        summarise(geometry = st_combine(geometry)) %>%
        st_cast("POLYGON") %>%
        st_make_valid()
      
      close_polygon <- function(coords) {
        if (!all(coords[1, ] == coords[nrow(coords), ])) {
          coords <- rbind(coords, coords[1, ])}
        return(coords)}
      
      haro_strait_coords <- close_polygon(matrix(c(
        -123.036950, 48.458103, 
        -123.199351, 48.429651, 
        -123.307290, 48.661879, 
        -123.163219, 48.645984), ncol = 2, byrow = TRUE))
      
      rum_island_coords <- close_polygon(matrix(c(
        -123.295941, 48.708798,
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.163219, 48.645984,
        -123.307290, 48.661879), ncol = 2, byrow = TRUE))
      
      swanson_channel_coords <- close_polygon(matrix(c(
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.311058, 48.819573, 
        -123.262953, 48.875080,
        -123.331232, 48.903328,
        -123.372666, 48.837955,
        -123.367854, 48.774577,
        -123.295941, 48.708798), ncol = 2, byrow = TRUE))
      
      boundary_pass_coords <- close_polygon(matrix(c(
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.173344, 48.680155,
        -123.048909, 48.707786,
        -122.971238, 48.788871,
        -123.101630, 48.815896), ncol = 2, byrow = TRUE))
      
      study_areas <- st_sf(
        name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
        geometry = st_sfc(
          st_polygon(list(haro_strait_coords)),
          st_polygon(list(rum_island_coords)),
          st_polygon(list(swanson_channel_coords)),
          st_polygon(list(boundary_pass_coords))),
        crs = 4326) %>%
        st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
      
      # ---- CHOIX DE LA TRAJECTOIRE --
      traj_choice <-  195     
      # track <- NULL #si je veux toutes les trajectoires
      
      # ---- PRÉPARATION --
      df_anim <- tracks_df %>%
        filter(trajectory == traj_choice) %>%
        arrange(Datetime) %>%
        mutate(frame_id = row_number()) 
      
      # ---- CRÉATION DU PLOT ANIMÉ --
      zone_colors <- c("Haro Strait" = "#428faa",
                       "Rum Island" = "#40b8ad",
                       "Swanson Channel" = "#45385f",
                       "Boundary Pass" = "#7ecc98")
      
      if (!"zone" %in% colnames(df_anim)) {
        df_anim$zone <- NA
      }
      
      p <- ggplot() +
        geom_sf(data = study_areas, fill = NA, color = "black", size = 1) +
        geom_sf(data = isles_sf, fill = "grey88", color = "black", alpha = 1) +
        geom_path(data = df_anim, aes(x = UTM.x, y = UTM.y),
                  color = "red", linewidth = 1, alpha = 0.3) +
        geom_point(data = df_anim, aes(x = UTM.x, y = UTM.y),
                   color = "red", size = 1.5, alpha = 0.3) +
        geom_path(data = df_anim, aes(x = UTM.x, y = UTM.y, group = trajectory),
                  color = "royalblue", linewidth = 1.2, alpha = 0.8) +
        geom_point(data = df_anim, aes(x = UTM.x, y = UTM.y, group = trajectory),
                   color = "royalblue", size = 2, alpha = 1) +
        geom_point(data = df_anim, aes(x = UTM.x, y = UTM.y, frame = frame_id),
                   color = "darkblue", size = 3) +
        
        annotation_scale(location = "tr", width_hint = 0.25) +
        theme_minimal() +
        labs(
          title = paste("Trajectoire", traj_choice, "- {frame_time}"),
          x = "UTM X", y = "UTM Y"
        ) +
        transition_reveal(Datetime) +
        ease_aes('linear')
      
      # ---- ANIMATION ET EXPORT --
      gif_file <- "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/srkw_trajectory.gif"
      animate(p,
              duration = 6,
              nframes = nrow(df_anim),
              width = 900, height = 700,
              renderer = gifski_renderer(gif_file),
              fps = 20, 
              rewind = FALSE)
      
      # MP4 :
      
      #mp4_file <- "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/srkw_trajectory.mp4"
      #animate(p,
      #nframes = nrow(df_anim),
      #width = 900, height = 700,
      #renderer = av_renderer(mp4_file),
      #fps = 20,
      #rewind = FALSE)



# GIF TRAJ = 1 ----

      # ---- LIBRAIRIES --
      library(tidyverse)
      library(sf)
      library(ggplot2)
      library(gganimate)
      library(ggspatial)
      library(viridis)
      library(gifski)
      library(av)
      library(PBSmapping)
      
      # ---- PARAMÈTRES --
      
      tracks_df <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')
      
      data("nepacLLhigh")
      isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
      
      isles_sf <- isles %>%
        mutate(PID = as.integer(PID)) %>%
        st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
        group_by(PID) %>%
        summarise(geometry = st_combine(geometry)) %>%
        st_cast("POLYGON") %>%
        st_make_valid()
      
      close_polygon <- function(coords) {
        if (!all(coords[1, ] == coords[nrow(coords), ])) {
          coords <- rbind(coords, coords[1, ])}
        return(coords)
      }
      
      haro_strait_coords <- close_polygon(matrix(c(
        -123.036950, 48.458103, 
        -123.199351, 48.429651, 
        -123.307290, 48.661879, 
        -123.163219, 48.645984), ncol = 2, byrow = TRUE))
      
      rum_island_coords <- close_polygon(matrix(c(
        -123.295941, 48.708798,
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.163219, 48.645984,
        -123.307290, 48.661879), ncol = 2, byrow = TRUE))
      
      swanson_channel_coords <- close_polygon(matrix(c(
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.311058, 48.819573, 
        -123.262953, 48.875080,
        -123.331232, 48.903328,
        -123.372666, 48.837955,
        -123.367854, 48.774577,
        -123.295941, 48.708798), ncol = 2, byrow = TRUE))
      
      boundary_pass_coords <- close_polygon(matrix(c(
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.173344, 48.680155,
        -123.048909, 48.707786,
        -122.971238, 48.788871,
        -123.101630, 48.815896), ncol = 2, byrow = TRUE))
      
      study_areas <- st_sf(
        name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
        geometry = st_sfc(
          st_polygon(list(haro_strait_coords)),
          st_polygon(list(rum_island_coords)),
          st_polygon(list(swanson_channel_coords)),
          st_polygon(list(boundary_pass_coords))),
        crs = 4326) %>%
        st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
      
      # ---- CHOIX DE LA TRAJECTOIRE --
      traj_choice <- 195
      
      # ---- PRÉPARATION --
      df_anim <- tracks_df %>%
        filter(trajectory == traj_choice) %>%
        arrange(Datetime) %>%
        mutate(frame_id = row_number())
      
      # ---- PRÉPARATION TAILLE GLISSANTE AVEC OPACITÉ GRADUÉE --
      tail_length <- 30
      
      tail_list <- vector("list", nrow(df_anim))
      for(i in seq_len(nrow(df_anim))) {
        min_index <- max(1, i - tail_length + 1)
        df <- df_anim[min_index:i, ] %>%
          mutate(current_frame = i,
                 tail_rank = row_number()) # 1 (ancien) à tail_length (le plus récent)
        tail_list[[i]] <- df
      }
      
      df_tail <- bind_rows(tail_list) %>%
        mutate(
          alpha = (tail_rank / tail_length)^2,  # pour modif dégradé (ajuste l'exposant pour ajuster le fondu)
          frame_time = format(Datetime, "Date: %d-%b-%Y | Hour: %H:%M")
        )
      
      # ---- CRÉATION DU PLOT ANIMÉ --
      p <- ggplot() +
        geom_sf(data = study_areas, fill = NA, color = "grey90", size = 1) +
        geom_sf(data = isles_sf, fill = "grey18", color = "black", alpha = 1) +
        geom_path(
          data = df_tail, 
          aes(x = UTM.x, y = UTM.y, group = current_frame, alpha = alpha), 
          color = "white", linewidth = 1.2, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail, 
          aes(x = UTM.x, y = UTM.y, group = current_frame, alpha = alpha), 
          color = "white", size = 4.5, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail %>% group_by(current_frame) %>% slice_tail(n = 1) %>% ungroup(),
          aes(x = UTM.x, y = UTM.y, group = current_frame), 
          color = "white", size = 4.5
        ) +
        annotation_scale(
          location = "tr", width_hint = 0.25,  text_col = "white",
          text_cex = 1.3  # <-- Taille du texte de l'échelle (mettre >1 pour augmenter)
        ) +
        theme_dark() +
        theme(
          axis.text = element_text(size = 20),        # Taille des valeurs sur les axes
          axis.title = element_text(size = 23),       # Taille des titres des axes
          plot.title = element_text(size = 24, face = "bold"), # Taille du titre général
          legend.text = element_text(size = 18),      # Taille du texte de légende (si affichée)
          legend.title = element_text(size = 20),     # Taille du titre de légende (si affichée)
          plot.margin = margin(20, 20, 20, 20)        # Marges autour du plot (optionnel)
        ) +
        labs(
          title = "",
          x = "Longitude", y = "Latitude"
        ) +
        transition_reveal(Datetime) +
        ease_aes('linear') +
        transition_manual(current_frame)
      
      # ---- ANIMATION ET EXPORT --
      gif_file <- "/Volumes/Extreme SSD/srkw_trajectory.gif"
      animate(p,
              duration = 2,
              nframes = nrow(df_anim),
              width = 1200, height = 1200,
              renderer = gifski_renderer(gif_file),
              fps = 20, 
              rewind = FALSE)
      
      # Pour mp4 :
      # mp4_file <- "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/srkw_trajectory.mp4"
      # animate(p,
      #         nframes = nrow(df_anim),
      #         width = 900, height = 700,
      #         renderer = av_renderer(mp4_file),
      #         fps = 20,
      #         rewind = FALSE)
      
      
# ****BEST**** GIF TRAJ > 1 ----  
      
      # ---- LIBRAIRIES --
      library(tidyverse)
      library(sf)
      library(ggplot2)
      library(gganimate)
      library(ggspatial)
      library(viridis)
      library(gifski)
      library(av)
      library(PBSmapping)
      
      # ---- PARAMÈTRES --
      
      tracks_df <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')
      
      data("nepacLLhigh")
      isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
      
      isles_sf <- isles %>%
        mutate(PID = as.integer(PID)) %>%
        st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
        group_by(PID) %>%
        summarise(geometry = st_combine(geometry)) %>%
        st_cast("POLYGON") %>%
        st_make_valid()
      
      close_polygon <- function(coords) {
        if (!all(coords[1, ] == coords[nrow(coords), ])) {
          coords <- rbind(coords, coords[1, ])}
        return(coords)
      }
      
      haro_strait_coords <- close_polygon(matrix(c(
        -123.036950, 48.458103, 
        -123.199351, 48.429651, 
        -123.307290, 48.661879, 
        -123.163219, 48.645984), ncol = 2, byrow = TRUE))
      
      rum_island_coords <- close_polygon(matrix(c(
        -123.295941, 48.708798,
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.163219, 48.645984,
        -123.307290, 48.661879), ncol = 2, byrow = TRUE))
      
      swanson_channel_coords <- close_polygon(matrix(c(
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.311058, 48.819573, 
        -123.262953, 48.875080,
        -123.331232, 48.903328,
        -123.372666, 48.837955,
        -123.367854, 48.774577,
        -123.295941, 48.708798), ncol = 2, byrow = TRUE))
      
      boundary_pass_coords <- close_polygon(matrix(c(
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.173344, 48.680155,
        -123.048909, 48.707786,
        -122.971238, 48.788871,
        -123.101630, 48.815896), ncol = 2, byrow = TRUE))
      
      study_areas <- st_sf(
        name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
        geometry = st_sfc(
          st_polygon(list(haro_strait_coords)),
          st_polygon(list(rum_island_coords)),
          st_polygon(list(swanson_channel_coords)),
          st_polygon(list(boundary_pass_coords))),
        crs = 4326) %>%
        st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
      
      # ---- CHOIX DES TRAJECTOIRES --
      #traj_choices <- c(195, 119, 96,84,50,88) # Mets ici les trajectoires que tu veux afficher
      traj_choices <- unique(tracks_df$trajectory) #tout en même temps
      
      n_traj <- length(unique(df_tail_all$trajectory))
      all_cols <- viridis(256, option = "mako") # 256 = max résolution
      palette <- tail(all_cols, n_traj)
      
      # ---- PRÉPARATION MULTI-TRAJECTOIRES --
      tail_length <- 30
      df_tails <- list()
      
      for(traj in traj_choices){
        df_anim <- tracks_df %>%
          filter(trajectory == traj) %>%
          arrange(Datetime) %>%
          mutate(frame_id = row_number(), trajectory = traj)
        
        tail_list <- vector("list", nrow(df_anim))
        for(i in seq_len(nrow(df_anim))) {
          min_index <- max(1, i - tail_length + 1)
          df <- df_anim[min_index:i, ] %>%
            mutate(current_frame = i,
                   tail_rank = row_number()) # 1 (ancien) à tail_length (le plus récent)
          tail_list[[i]] <- df
        }
        df_tail <- bind_rows(tail_list) %>%
          mutate(
            alpha = (tail_rank / tail_length)^2,  # pour modif dégradé (ajuste l'exposant pour ajuster le fondu)
            frame_time = format(Datetime, "Date: %d-%b-%Y | Hour: %H:%M")
          )
        df_tails[[as.character(traj)]] <- df_tail
      }
      
      df_tail_all <- bind_rows(df_tails)
      
      # ---- CRÉATION DU PLOT ANIMÉ --
      p <- ggplot() +
        geom_sf(data = study_areas, fill = NA, color = "grey90", size = 1) +
        geom_sf(data = isles_sf, fill = "grey18", color = "black", alpha = 1) +
        geom_path(
          data = df_tail_all, 
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), alpha = alpha, color = as.factor(trajectory)), 
          linewidth = 2.5, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail_all, 
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), alpha = alpha, color = as.factor(trajectory)), 
          size = 2.5, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail_all %>% group_by(trajectory, current_frame) %>% slice_tail(n = 1) %>% ungroup(),
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), color = as.factor(trajectory)), 
          size = 2.5
        ) +
        annotation_scale(
          location = "tr", width_hint = 0.25,  text_col = "white",
          text_cex = 1.3
        ) +
        scale_color_manual(values = palette) + # Palette de couleurs pour trajectoires
        theme_dark() +
        theme(
          axis.text = element_text(size = 20),
          axis.title = element_text(size = 23),
          plot.title = element_text(size = 24, face = "bold"),
          legend.text = element_text(size = 18),
          legend.title = element_text(size = 20),
          plot.margin = margin(20, 20, 20, 20)
        ) +
        labs(
          title = "",
          x = "Longitude", y = "Latitude"
        ) +
        transition_reveal(Datetime) +
        ease_aes('linear') +
        transition_manual(current_frame) +
        theme(legend.position = "none")
      
      # ---- ANIMATION ET EXPORT --
      gif_file <- "/Volumes/Extreme SSD/srkw_trajectory_+.gif"
      animate(p,
              duration = 10,
             nframes = max(df_tail_all$current_frame),
              width = 1000, height = 1200,
              renderer = gifski_renderer(gif_file),
              fps = 100, 
              rewind = FALSE)
      
      #mp4_file <- "/Volumes/Extreme SSD/srkw_trajectory_+.mp4"
      #animate(p,
      #        duration = 10,
      #        nframes = max(df_tail_all$current_frame),
      #        width = 1000, height = 1200,
      #        renderer = av_renderer(mp4_file),
      #        fps = 100,
      #        rewind = FALSE)

# ****BEST**** SAME BUT SAME TIME  ----
      
      # ---- LIBRAIRIES --
      library(tidyverse)
      library(sf)
      library(ggplot2)
      library(gganimate)
      library(ggspatial)
      library(viridis)
      library(gifski)
      library(av)
      library(PBSmapping)
      library(marmap)
      
      # ---- PARAMÈTRES --
      
      tracks_df <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')
      
      data("nepacLLhigh")
      isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
      
      isles_sf <- isles %>%
        mutate(PID = as.integer(PID)) %>%
        st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
        group_by(PID) %>%
        summarise(geometry = st_combine(geometry)) %>%
        st_cast("POLYGON") %>%
        st_make_valid()
      
      close_polygon <- function(coords) {
        if (!all(coords[1, ] == coords[nrow(coords), ])) {
          coords <- rbind(coords, coords[1, ])
        }
        return(coords)
      }
      
      haro_strait_coords <- close_polygon(matrix(c(
        -123.036950, 48.458103, 
        -123.199351, 48.429651, 
        -123.307290, 48.661879, 
        -123.163219, 48.645984), ncol = 2, byrow = TRUE))
      
      rum_island_coords <- close_polygon(matrix(c(
        -123.295941, 48.708798,
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.163219, 48.645984,
        -123.307290, 48.661879), ncol = 2, byrow = TRUE))
      
      swanson_channel_coords <- close_polygon(matrix(c(
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.311058, 48.819573, 
        -123.262953, 48.875080,
        -123.331232, 48.903328,
        -123.372666, 48.837955,
        -123.367854, 48.774577,
        -123.295941, 48.708798), ncol = 2, byrow = TRUE))
      
      boundary_pass_coords <- close_polygon(matrix(c(
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.173344, 48.680155,
        -123.048909, 48.707786,
        -122.971238, 48.788871,
        -123.101630, 48.815896), ncol = 2, byrow = TRUE))
      
      study_areas <- st_sf(
        name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
        geometry = st_sfc(
          st_polygon(list(haro_strait_coords)),
          st_polygon(list(rum_island_coords)),
          st_polygon(list(swanson_channel_coords)),
          st_polygon(list(boundary_pass_coords))),
        crs = 4326) %>%
        st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
      
      #Bathymetrie
      library(marmap)
      bathy <- getNOAA.bathy(lon1 = -123.5, lon2 = -122.85, lat1 = 48.4, lat2 = 48.95, resolution = 1)
      bathy_df <- marmap::fortify.bathy(bathy)
      
      
      # ---- CHOIX DES TRAJECTOIRES --
      #traj_choices <- 96 #
      traj_choices <- unique(tracks_df$trajectory) # toutes les trajectoires
      
  
      #96  = Cool vers Boundary
      
      # ---- SYNCHRONISATION DES TRAJECTOIRES + TAILS --
      n_common_frames <- 100                           # nombre de frames commun
      tail_prop <- 0.20                                # proportion de queue (20%)
      tail_length <- round(n_common_frames * tail_prop) # queue sur 20% du trajet
      
      df_tails <- list()
      
      for(traj in traj_choices){
        df_anim <- tracks_df %>%
          filter(trajectory == traj) %>%
          arrange(Datetime)
        
        orig_idx <- seq_len(nrow(df_anim))
        interp_idx <- seq(1, nrow(df_anim), length.out = n_common_frames)
        
        interp_df <- tibble(
          trajectory = traj,
          UTM.x = approx(orig_idx, df_anim$UTM.x, xout = interp_idx)$y,
          UTM.y = approx(orig_idx, df_anim$UTM.y, xout = interp_idx)$y,
          Datetime = as.POSIXct(approx(orig_idx, as.numeric(df_anim$Datetime), xout = interp_idx)$y, origin = "1970-01-01"),
          current_frame = 1:n_common_frames
        )
        
        tail_list <- vector("list", nrow(interp_df))
        for(i in seq_len(nrow(interp_df))) {
          min_index <- max(1, i - tail_length + 1)
          tail_list[[i]] <- interp_df[min_index:i, ] %>%
            mutate(current_frame = i,
                   tail_rank = row_number())
        }
        
        df_tail <- bind_rows(tail_list) %>%
          mutate(
            alpha = (tail_rank / tail_length)^2,
            frame_time = format(Datetime, "Date: %d-%b-%Y | Hour: %H:%M")
          )
        df_tails[[as.character(traj)]] <- df_tail
      }
      
      df_tail_all <- bind_rows(df_tails)
      
      # ---- PALETTE COULEUR --
      n_traj <- length(unique(df_tail_all$trajectory))
      all_cols <- viridis(256, option = "mako")
      palette <- tail(all_cols, n_traj)
      
      # ---- DEPTH --
      
      library(ncdf4)
      
      download.file(url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D", destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/test ERDAPP/bathy.nc")
      
      nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
      lon <- ncvar_get(nc_bath, "longitude")
      lat <- ncvar_get(nc_bath, "latitude")
      bath <- ncvar_get(nc_bath, "bathymetry")
      head(order(bath),100)
      gridx <- ncvar_get(nc_bath, "gridX")
      gridy <- ncvar_get(nc_bath, "gridY")
      
      temp = NULL
      for (i in 1:length(gridy))	{ temp = rbind( temp ,data.frame(gridx=gridx,gridy=gridy[i],bath=bath[,i])	)
      if(i%%10==0) print(i)}				
      
      ntemp = data.frame(lon=c(lon), lat=c(lat),temp)
      
      xlim <- c(-123.5, -122.85)
      ylim <- c(48.4, 48.95)
      
      ntemp <- ntemp %>%
        filter(lon >= xlim[1], lon <= xlim[2],
               lat >= ylim[1], lat <= ylim[2])
      
      ntemp <- ntemp %>% replace_na(list(bath = 0))
      
      ntemp <- sf::st_as_sf(ntemp, coords = c("lon", "lat"), crs = 4326) %>%
        sf::st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
      ntemp <- cbind(ntemp, sf::st_coordinates(ntemp))
      
      library(akima)
      interp_bathy <- with(ntemp, akima::interp(x = X, y = Y, z = bath, nx = 400, ny = 400)) #REMPLACES PAR LATL LON
      interp_df <- as.data.frame(expand.grid(lon = interp_bathy$x, lat = interp_bathy$y))
      interp_df$bath <- as.vector(interp_bathy$z)
      
      isobath_levels <- seq(0, 350, by = 50)
      
      n_classes <- length(isobath_levels) - 1
      couleurs_degrade <- scales::colour_ramp(c("grey70", "gray12"))(seq(0, 1, length.out = n_classes))
      
      frames <- unique(df_tail_all$current_frame)
      interp_df_anim <- tidyr::crossing(interp_df, current_frame = frames)
      
      # Thème publication
        
      # ---- PLOT ANIMÉ --
      p <- ggplot() +
        geom_contour_filled(
          data = interp_df_anim, 
          aes(x = lon, y = lat, z = bath),  
          breaks = isobath_levels, alpha = 0.7
        )+
          # Couleurs bathy (pas de légende !)
          scale_fill_manual(
            values = couleurs_degrade,
            name = "Profondeur (m)",
            guide = "none" # <-- retire la légende profondeur
          ) +
        geom_sf(data = study_areas, fill = NA, color = "grey90", size = 1) +
        geom_sf(data = isles_sf, fill = "grey18", color = "black", alpha = 1) +
        geom_path(
          data = df_tail_all, 
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), alpha = alpha, color = as.factor(trajectory)), 
          linewidth = 2.5, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail_all, 
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), alpha = alpha, color = as.factor(trajectory)), 
          size = 2.5, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail_all %>% group_by(trajectory, current_frame) %>% slice_tail(n = 1) %>% ungroup(),
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), color = as.factor(trajectory)), 
          size = 2.5
        ) +
        annotation_scale(
          location = "tr", width_hint = 0.25,  text_col = "white",
          text_cex = 1.3
        ) +
        scale_color_manual(values = palette) +
        theme_dark() +
        coord_sf(
          xlim = c(463.7317 ,510.9824),
          ylim = c(5360.881 ,5421.908),
          expand = FALSE
        ) +
        labs(
          title = "",
          x = "Longitude", y = "Latitude"
        ) +
        transition_manual(current_frame) +
        ease_aes('linear') +
        theme(
          text = element_text(family = "Arial", color = "black", size = 22),
          plot.background = element_rect(fill = "white", color = NA),
          panel.background = element_rect(fill = "white", color = NA),
          panel.border = element_rect(color = "black", fill = NA, size = 0.8),
          axis.title = element_text(size = 23, face = "bold"),
          axis.text = element_text(size = 20, color = "black"),
          axis.ticks = element_line(color = "black", size = 0.4),
          axis.ticks.length = unit(0.18, "cm"),
          legend.background = element_rect(fill = "white", color = "black", size = 0.3),
          legend.key = element_rect(fill = "white", color = NA),
          legend.title = element_text(size = 22, face = "bold"),
          legend.text = element_text(size = 20),
          legend.key.size = unit(0.7, "cm"),
          panel.grid.major = element_line(color = "grey94", size = 0.15),
          panel.grid.minor = element_blank(),
          plot.margin = margin(8, 8, 8, 8),
          legend.position = "none")
      
      # ---- ANIMATION ET EXPORT --
      gif_file <- "/Volumes/Extreme SSD/srkw_trajectory.gif"
      animate(p,
              duration = 4,
              nframes = n_common_frames,
              width = 1000, height = 1200,
              renderer = gifski_renderer(gif_file),
              fps = 100, 
              rewind = FALSE)
      
      
# GIF ALL TRAJ ###########
      
      # ---- LIBRAIRIES --
      library(tidyverse)
      library(sf)
      library(ggplot2)
      library(gganimate)
      library(ggspatial)
      library(viridis)
      library(gifski)
      library(av)
      library(PBSmapping)
      
      # ---- PARAMÈTRES --
      tracks_df <- read_csv('/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/track_w_env.csv')
      
      data("nepacLLhigh")
      isles <- clipPolys(nepacLLhigh, xlim = c(-123.5, -122.85), ylim = c(48.4, 48.95))
      
      isles_sf <- isles %>%
        mutate(PID = as.integer(PID)) %>%
        st_as_sf(coords = c("X", "Y"), crs = 4326) %>%
        group_by(PID) %>%
        summarise(geometry = st_combine(geometry)) %>%
        st_cast("POLYGON") %>%
        st_make_valid()
      
      close_polygon <- function(coords) {
        if (!all(coords[1, ] == coords[nrow(coords), ])) {
          coords <- rbind(coords, coords[1, ])}
        return(coords)
      }
      
      haro_strait_coords <- close_polygon(matrix(c(
        -123.036950, 48.458103, 
        -123.199351, 48.429651, 
        -123.307290, 48.661879, 
        -123.163219, 48.645984), ncol = 2, byrow = TRUE))
      
      rum_island_coords <- close_polygon(matrix(c(
        -123.295941, 48.708798,
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.163219, 48.645984,
        -123.307290, 48.661879), ncol = 2, byrow = TRUE))
      
      swanson_channel_coords <- close_polygon(matrix(c(
        -123.290507, 48.715034,
        -123.283423, 48.756558,
        -123.311058, 48.819573, 
        -123.262953, 48.875080,
        -123.331232, 48.903328,
        -123.372666, 48.837955,
        -123.367854, 48.774577,
        -123.295941, 48.708798), ncol = 2, byrow = TRUE))
      
      boundary_pass_coords <- close_polygon(matrix(c(
        -123.184077, 48.735570,
        -123.237442, 48.688946,
        -123.173344, 48.680155,
        -123.048909, 48.707786,
        -122.971238, 48.788871,
        -123.101630, 48.815896), ncol = 2, byrow = TRUE))
      
      study_areas <- st_sf(
        name = c("Haro Strait", "Rum Island", "Swanson Channel", "Boundary Pass"),
        geometry = st_sfc(
          st_polygon(list(haro_strait_coords)),
          st_polygon(list(rum_island_coords)),
          st_polygon(list(swanson_channel_coords)),
          st_polygon(list(boundary_pass_coords))),
        crs = 4326) %>%
        st_transform(crs = "+proj=utm +zone=10 +datum=NAD83 +units=km +ellps=GRS80 +towgs84=0,0,0")
      
      # ---- PRÉPARATION DES TRAJECTOIRES ET TAIL --
      df_anim <- tracks_df %>%
        arrange(trajectory, Datetime) %>%
        group_by(trajectory) %>%
        mutate(frame_id = row_number()) %>%
        ungroup()
      
      tail_length <- 50
      tail_list <- list()
      for(traj in unique(df_anim$trajectory)) {
        df_traj <- df_anim %>% filter(trajectory == traj)
        for(i in seq_len(nrow(df_traj))) {
          min_index <- max(1, i - tail_length + 1)
          df <- df_traj[min_index:i, ] %>%
            mutate(current_frame = i,
                   tail_rank = row_number())
          tail_list[[length(tail_list)+1]] <- df
        }
      }
      df_tail <- bind_rows(tail_list) %>%
        mutate(
          alpha = (tail_rank / tail_length)^2,
          frame_time = format(Datetime, "Date: %d-%b-%Y | Hour: %H:%M")
        )
      
      # ---- CRÉATION DU PLOT ANIMÉ --
      p <- ggplot() +
        geom_sf(data = study_areas, fill = NA, color = "grey90", size = 1) +
        geom_sf(data = isles_sf, fill = "grey18", color = "black", alpha = 1) +
        geom_path(
          data = df_tail, 
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), alpha = alpha), 
          color = "white", linewidth = 1.2, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail, 
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame), alpha = alpha), 
          color = "white", size = 3.5, show.legend = FALSE
        ) +
        geom_point(
          data = df_tail %>% group_by(trajectory, current_frame) %>% slice_tail(n = 1) %>% ungroup(),
          aes(x = UTM.x, y = UTM.y, group = interaction(trajectory, current_frame)), 
          color = "white", size = 3.5
        ) +
        annotation_scale(
          location = "tr", width_hint = 0.25,  text_col = "white",
          text_cex = 1.3
        ) +
        theme_dark() +
        theme(
          axis.text = element_text(size = 20),
          axis.title = element_text(size = 23),
          plot.title = element_text(size = 24, face = "bold"),
          legend.text = element_text(size = 18),
          legend.title = element_text(size = 20),
          plot.margin = margin(20, 20, 20, 20)
        ) +
        labs(
          title = "",
          x = "Longitude", y = "Latitude"
        ) +
        transition_manual(frames = interaction(trajectory, current_frame)) +
        ease_aes('linear')
      
      # ---- ANIMATION ET EXPORT --
      gif_file <- "/Volumes/Extreme SSD/srkw_trajectory_all.gif"
      animate(p,
              duration = 1200,
              nframes = nrow(df_tail %>% group_by(trajectory, current_frame) %>% slice_tail(n = 1) %>% ungroup()),
              width = 1200, height = 1200,
              renderer = gifski_renderer(gif_file),
              fps = 20, 
              rewind = FALSE)
      
      # Pour mp4 :
      # mp4_file <- "/Volumes/Extreme SSD/srkw_trajectory.mp4"
      # animate(p,
      #         nframes = nrow(df_tail %>% group_by(trajectory, current_frame) %>% slice_tail(n = 1) %>% ungroup()),
      #         width = 900, height = 700,
      #         renderer = av_renderer(mp4_file),
      #         fps = 20,
      #         rewind = FALSE)
      
      
#############################################################################################################################                  
#other #####
      
      # 1. Définis les couleurs pour chaque zone à mettre en avant
      zone_colors <- c("Haro Strait" = "#2b6b86",
                       "Swanson Channel" = "#45385f",
                       "Boundary Pass" = "#7ecc98")
      
      background_fill <- "grey90" # ou "white"
      
      label_coords <- data.frame(
        name = c("Haro Strait", "Swanson Channel", "Boundary Pass", "Rum Island"),
        lon = c(-123.182143, -123.242426, -123.283872, -123.263345),
        lat = c(48.712649, 48.645314,48.739160, 48.698983),
        angle = c(10, 0, 320, 0)
      )
      
      # 2. Génére les cartes
      zones_to_plot <- c("Haro Strait", "Swanson Channel", "Boundary Pass")
      
      isobath_levels <- seq(0, 350, by = 50)
      n_classes <- length(isobath_levels) - 1
      couleurs_degrade <- scales::colour_ramp(c("grey82", "gray12"))(seq(0, 1, length.out = n_classes))
      
      traj_plots <- lapply(seq_along(zones_to_plot), function(i) {
        this_zone <- zones_to_plot[i]
        # On crée une colonne pour le remplissage selon la carte
        study_areas$fill_this <- ifelse(study_areas$name == this_zone & study_areas$name != "Rum Island",
                                        zone_colors[this_zone], background_fill)
        study_areas$alpha_this <- ifelse(study_areas$name == this_zone & study_areas$name != "Rum Island", 0.65, 0)
        # On retire les trajectoires
        p <- ggplot() +
          geom_contour_filled(data = interp_df, aes(x = lon, y = lat, z = bath), 
                              breaks = isobath_levels, alpha = 0.7) +
          #scale_fill_viridis_d(name = "Depth (m)", direction = -1) +
          scale_fill_manual(
            values = couleurs_degrade,
            name = "Profondeur (m)"
          ) +
          ggnewscale::new_scale_fill()+
          geom_sf(data = study_areas, aes(fill = fill_this, alpha = alpha_this), color = "black", size = 1.2, show.legend = FALSE) +
          scale_fill_identity() +
          scale_alpha_identity() +
          geom_sf(data = isles_sf, fill = "grey20", color = "black", alpha = 1, size = 0.6) +
          labs(
            x = "Longitude", y = "Latitude",
            title = paste0("Direction : ", this_zone)
          ) +
          annotation_scale(
            location = "tr",
            width_hint = 0.22,
            bar_cols = c("grey60", "white"),
            text_col = "black",
            pad_y = unit(0.7, "cm"),
            pad_x = unit(0.8, "cm")
          ) +
          coord_sf(
            xlim = c(463.7317 ,510.9824),
            ylim = c(5360.881 ,5421.908),
            expand = FALSE
          ) +
          geom_text(
            data = label_coords,
            aes(x = lon, y = lat, label = name, angle = angle),
            fontface = "bold", color = "White", size = 4, check_overlap = TRUE
          ) +
          theme(
            legend.position = "none",
            text = element_text(family = "Arial", color = "black", size = 12),
            plot.background = element_rect(fill = "white", color = NA),
            panel.background = element_rect(fill = "white", color = NA),
            panel.border = element_rect(color = "black", fill = NA, size = 0.8),
            axis.title = element_text(size = 13, face = "bold"),
            axis.text = element_text(size = 10, color = "black"),
            axis.ticks = element_line(color = "black", size = 0.4),
            axis.ticks.length = unit(0.18, "cm"),
            legend.background = element_rect(fill = "white", color = "black", size = 0.3),
            legend.key = element_rect(fill = "white", color = NA),
            legend.title = element_text(size = 12, face = "bold"),
            legend.text = element_text(size = 10),
            legend.key.size = unit(0.7, "cm"),
            panel.grid.major = element_line(color = "grey94", size = 0.15),
            panel.grid.minor = element_blank(),
            plot.margin = margin(8, 8, 8, 8),
            plot.title = element_text(
              hjust = 0.5, face = "bold", size = 16, margin = margin(b = 5)
            ),
            plot.title.position = "plot"
          )
        if (i != 1) {
          p <- p + theme(axis.ticks.y = element_blank(),axis.title.y = element_blank(), axis.text.y = element_blank())
        }
        p
      })
      
      traj_grid <- traj_plots[[1]] + traj_plots[[2]] + traj_plots[[3]] + patchwork::plot_layout(ncol = 3)
      
      traj_grid
      
      
      ggsave(
        filename = "/Volumes/Extreme SSD/Habitat use results/direction.jpg",
        plot = traj_grid,
        width = 16,    # 3 x 9 pour garder le ratio
        height = 7,
        dpi = 300
      )
      
      