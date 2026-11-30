################################################################################
#### 00_map_features.R -- map layers shared by the map figures
################################################################################
#
# Defines eez_sa (South African EEZ), sa_provinces (+ labels), MPA, sa_coast,
# sa_coastal_cities and city_placement (ggplot layers for city labels).
# Sourced by figure_1_map.R and figures_10_11_S4_S5_maps.R; needs R/00_config.R.
# Provinces, coastline and cities come from Natural Earth (rnaturalearth).
################################################################################

library(rnaturalearth)
library(rnaturalearthdata)
library(sf)
library(ggplot2)
library(patchwork)
sf_use_s2(TRUE)

# eez
eez_sa = reference("eez")
eez_sa = st_read(eez_sa)

# South Africa provinces
sa_provinces <- ne_states(
  country = "South Africa",
  returnclass = "sf"
)

# match projection to EEZ
sa_provinces <- st_transform(sa_provinces, st_crs(eez_sa))
sa_provinces <- st_crop(sa_provinces, st_bbox(eez_sa))

# crop to EEZ bounding box 
sa_provinces = sa_provinces[,c("name")]
sa_provinces$name_abb = c("NC","KZN","FS","EC","NW","MP","WC")
sa_province_labels <- sa_provinces %>%
  st_point_on_surface()%>%
  filter(name_abb %in% c("NC","KZN","EC","WC"))

# south african MPAs
MPA = st_read(reference("mpas"))
#plot(MPA,max.plot = 1)
#st_crs(MPA)
#st_crs(eez_sa)
MPA = st_transform(MPA,st_crs(eez_sa))
MPA <- st_crop(MPA, st_bbox(eez_sa))

# Get South Africa coastline (country polygon)
sa_coast <- ne_countries(
  country = "South Africa",
  scale = "large",
  returnclass = "sf"
)
sa_coast <- st_crop(sa_coast, st_bbox(eez_sa))

# Get populated places
sa_cities <- ne_download(
  scale = "large",
  type = "populated_places",
  category = "cultural",
  returnclass = "sf"
)

# Keep South African cities only
sa_cities <- sa_cities[sa_cities$ADM0NAME == "South Africa", ]

coastal_cities <- c(
  "Cape Town",
  "Port Elizabeth",     # Gqeberha (updated name)
  "East London",
  "Durban",
  "Richards Bay",
  "Saldanha",
  "Mossel Bay"
)

sa_coastal_cities <- sa_cities[sa_cities$NAME %in% coastal_cities, ]

sa_coastal_cities$NAME[which(sa_coastal_cities$NAME == "Port Elizabeth")] = "Gqeberha"

sa_coastal_cities$NAME[which(sa_coastal_cities$NAME == "Mossel Bay")] = "Mossel\nBay"

# CITY PLACEMENT 1 ####
text_size = 4
city_placement = 
  list(geom_sf(
    data = sa_coastal_cities,
    colour = "black",
    size = 1
  ) ,
  # cape town and saldanha
  geom_text(
    data = sa_coastal_cities[c(1,6),],
    aes(
      x = st_coordinates(geometry)[,1],
      y = st_coordinates(geometry)[,2],
      label = NAME
    ),
    size = text_size,
    hjust = -0.1,
    vjust = 0.5,
    colour = "black"
  ),
  # EL, DURBAN
  #geom_text(
  #  data = sa_coastal_cities[c(3,5),],
  #  aes(
  #    x = st_coordinates(geometry)[,1],
  #    y = st_coordinates(geometry)[,2],
  #    label = NAME
   # ),
  #  size = text_size,
  #  hjust = 1.1,
  #  vjust = 0.5,
  #  colour = "black"
  #),
  # Mossel bay
  geom_text(
    data = sa_coastal_cities[c(2),],
    aes(
      x = st_coordinates(geometry)[,1],
      y = st_coordinates(geometry)[,2],
      label = NAME
    ),
    size = text_size,
    hjust = 1,
    vjust = -0.3,
    colour = "black"
  ),
  # Gqeberha
  geom_text(
    data = sa_coastal_cities[c(4),],
    aes(
      x = st_coordinates(geometry)[,1],
      y = st_coordinates(geometry)[,2],
      label = NAME
    ),
    size = text_size,
    hjust = 1,
    vjust = -0.7,
    colour = "black"
  ))
# CITY PLACEMENT 1 ####
