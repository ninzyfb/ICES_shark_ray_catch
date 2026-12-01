################################################################################
#### Figure 1 -- fishing grounds
################################################################################
#
# Map of the inshore and offshore trawl footprint and the commercial grid.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_1_fishing_grounds.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")
library(dplyr)
library(ggplot2)
library(sf)

# Map layers: EEZ (eez_sa), provinces (sa_provinces) and city labels (city_placement)
source("R/00_map_features.R")
inshore  <- st_read(reference("inshore_ringfence"),  quiet = TRUE)   # trawl footprint, inshore
offshore <- st_read(reference("offshore_ringfence"), quiet = TRUE)   # trawl footprint, offshore
grid_sf  <- st_read(reference("commercial_grid"),    quiet = TRUE)   # 20 x 20 nm commercial grid


ggplot() +
 # geom_sf(aes(fill = mean_catch,colour = mean_catch)) +
  #scale_fill_brewer(palette = "BuGn",name = "Catch (mt)")+
  #scale_colour_brewer(palette = "BuGn",name = "Catch (mt)")+
  geom_sf(data = eez_sa, fill = NA, colour = "black", linewidth = 0.1) +
  geom_sf(data = sa_provinces, fill = "grey", colour = "black", linewidth = 0.1,alpha =0.3) +
  geom_sf(data = inshore, fill = "#457b9d", colour = "#457b9d", lwd = 0.1,alpha =0.7) +
  geom_sf(data = offshore, fill = "#03045e", colour = "#03045e", lwd = 0.1,alpha =0.7) +
  geom_sf(data = grid_sf, fill = "transparent", colour = "black", linewidth = 0.1) +
  city_placement +
  theme_minimal(base_size = 14) +
  coord_sf(xlim = c(13.6, 27.7), ylim = c(-37.4, -29.5), expand = FALSE)+
  #coord_sf(
  #  xlim = c(15, 28),   # your desired longitude range
  #  ylim = c(-38, -28), # your desired latitude range
  #  expand = FALSE       # set TRUE if you want a small buffer around the limits
  #) +
  theme(axis.title = element_blank(),
        axis.text = element_text(size = 13,colour = "black"),
        legend.text = element_text(size = 7),
        legend.position = "bottom")

ggsave(file.path(dirs$figures, "Figure_1_fishing_grounds.png"),
       width = 170, height = 110, units = "mm", dpi = 600)
