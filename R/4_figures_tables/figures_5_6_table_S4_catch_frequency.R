################################################################################
#### Figures 5-6 and Table S4 -- catch frequency in logbook vs observer records
################################################################################
#
# Fig 5: % of hauls with each taxon; Fig 6: % of trips with smoothhound and soupfin; Table S4: annual haul catch frequency.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_5*.png, Figure_6*.png; OUTPUTS/paper_tables/Table_S4_catch_frequency.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")
source("R/00_plot_theme.R")
library(dplyr)
library(tidyr)
library(ggplot2)

# Data (cleaned logbook and observer records, all observer sampling strategies)
commercial      <- read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
observer        <- read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
landing_catches <- read.csv(raw_commercial("landing_catches"))   # trip-level logbook catch (Figure 6)

# Sector of each logbook trip = sector of most of its drags ("Both" if 50/50)
triptype = commercial %>%
  # number of drags per trip (land id)
  group_by(land_ID)%>%
  mutate(totaldrags = n_distinct(drag_ID))%>%
  # number of inshore and offshore drags per trip
  group_by(land_ID,totaldrags,fishery_depthtarget)%>%
  summarise(triptype = n_distinct(drag_ID))%>%
  # percentage of inshore/offshore for trip
  group_by(land_ID,fishery_depthtarget)%>%
  mutate(perc = triptype/totaldrags)%>%
  # assign trip based on dominant drag type
  group_by(land_ID)%>%
  filter(perc == max(perc))%>%
  # assign to both if equal
  mutate(fishery_depthtarget = ifelse(perc == 0.5,"Both",fishery_depthtarget))%>%
  group_by(land_ID,fishery_depthtarget)%>%
  summarise()%>%
  ungroup()

# combine, aggregate species, and compute % of trawls
trawl_freq_all <- bind_rows(
  commercial %>% mutate(type = "Logbook"),
  observer   %>% mutate(type = "Observer")
) %>%
  group_by(type, year,fishery_depthtarget) %>%
  mutate(alldrags = n_distinct(drag_ID)) %>%
  ungroup() %>%
  mutate(species_code = if_else(species_code %in% c("HNSH", "DGSH", "SFSH"), "SHRK", species_code)) %>%
  filter(species_code %in% c("SHRK", "SJSH", "RAJIDE")) %>%
  group_by(type, species_code, year, fishery_depthtarget, alldrags) %>%
  summarise(n_drags = n_distinct(drag_ID), .groups = "drop") %>%
  mutate(perc_drags = 100 * n_drags / alldrags) %>%
  # fill missing year/species/depth/type combos with 0, not NA
  complete(type, species_code, year, fishery_depthtarget,
           fill = list(n_drags = 0, perc_drags = 0))


# readable labels
species_labels <- c(SHRK = "Sharks",RAJIDE = "Skates & rays", SJSH = "St. Joseph")
depth_labels   <- c(inshore_trawl = "Inshore", offshore_trawl = "Offshore")  # adjust to your actual levels

# reorder factors
trawl_freq_all <- trawl_freq_all %>%
  mutate(
    species_label = factor(species_labels[species_code], levels = species_labels),
    depth_label   = factor(depth_labels[fishery_depthtarget], levels = depth_labels)
  ) %>%
  filter(year>2004)%>%
  filter(year >= 2018 & fishery_depthtarget == "inshore_trawl" & type == "Observer" | 
             year >= 2008 & fishery_depthtarget == "offshore_trawl" & type == "Observer"| 
             type == "Logbook")
 
avg_lines <- trawl_freq_all %>%
  group_by(type, depth_label, species_label) %>%
  summarise(avg_perc = mean(perc_drags), .groups = "drop")

ggplot(trawl_freq_all, aes(x = year, y = perc_drags, fill = type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_hline(
    data = avg_lines,
    aes(yintercept = avg_perc, color = type),
    linetype = "dashed",
    linewidth = 0.5,
    show.legend = FALSE
  ) +
  facet_grid(depth_label ~ species_label) +
  scale_fill_manual(values = c(Logbook = "grey60", Observer = "#2166AC"), name = NULL) +
  scale_color_manual(values = c(Logbook = "grey60", Observer = "#08306B")) +
  labs(x = NULL, y = "Reported catch frequency (% of all trawls)") +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold",size = 15),
    axis.title  = element_text(size = 15, colour = "black"),
    axis.text.y = element_text(size = 10, colour = "black"),
    axis.text.x = element_text(angle = 90, hjust = 0)
  )+
  scale_y_continuous(breaks = seq(0,80,10),minor_breaks = seq(0,80,5))+
  scale_x_continuous(breaks = seq(2005,2024,2))

ggsave(file.path(dirs$figures, "Figure_5_haul_catch_frequency.png"),  width = 10, height = 5, dpi = 600, units = "in", bg = "white", limitsize = FALSE)

# Table S4 -- annual catch frequency (% of hauls) per taxon, sector and record type
table_S4 <- trawl_freq_all %>%
  filter(!is.na(depth_label)) %>%
  select(year, sector = depth_label, species_label, type, perc_drags, alldrags) %>%
  pivot_wider(names_from = type, values_from = c(perc_drags, alldrags),
              names_glue = "{.value}_{type}") %>%
  rename(`Catch frequency (Logbook)`  = perc_drags_Logbook,
         `Catch frequency (Observer)` = perc_drags_Observer,
         `Number trawls (Logbook)`    = alldrags_Logbook,
         `Number trawls (Observer)`   = alldrags_Observer) %>%
  arrange(sector, species_label, year)
save_csv(table_S4, dirs$tables, "Table_S4_catch_frequency.csv")

# Average catch frequency per taxon, sector and record type (quoted in the text)
trawl_freq_all %>%
  group_by(species_code,type,fishery_depthtarget)%>%
  summarise(mean(perc_drags))


# now plot by trip
species_list <- c("SHRK", "HNSH", "DGSH", "SFSH")

# --- Observer ---
trips_total_obs <- observer %>%
  distinct(year, fishery_depthtarget, Trip_ID) %>%
  group_by(year, fishery_depthtarget) %>%
  summarise(alltrips = n_distinct(Trip_ID), .groups = "drop")

full_grid_obs <- trips_total_obs %>%
  select(year, fishery_depthtarget) %>%
  expand_grid(species_code = species_list)


frequ_trips_obs <- observer %>%
  filter(species_code %in% species_list) %>%
  group_by(species_code, year, fishery_depthtarget) %>%
  summarise(n_trips = n_distinct(Trip_ID), .groups = "drop") %>%
  right_join(full_grid_obs, by = c("species_code", "year", "fishery_depthtarget")) %>%
  mutate(n_trips = replace_na(n_trips, 0)) %>%
  left_join(trips_total_obs, by = c("year", "fishery_depthtarget")) %>%
  mutate(perc_trips = 100 * n_trips / alltrips,
         type = "observer")

# --- Logbook ---
landing_catches <- landing_catches %>% left_join(triptype)

trips_total_log <- landing_catches %>%
  distinct(docking_date_yy, fishery_depthtarget, land_ID) %>%
  group_by(docking_date_yy, fishery_depthtarget) %>%
  summarise(alltrips = n_distinct(land_ID), .groups = "drop") %>%
  rename(year = docking_date_yy)

full_grid_log <- trips_total_log %>%
  select(year, fishery_depthtarget) %>%
  expand_grid(species_code = species_list)

frequ_trips_log <- landing_catches %>%
  filter(species_code %in% species_list) %>%
  group_by(species_code, docking_date_yy, fishery_depthtarget) %>%
  summarise(n_trips = n_distinct(land_ID), .groups = "drop") %>%
  rename(year = docking_date_yy) %>%
  right_join(full_grid_log, by = c("species_code", "year", "fishery_depthtarget")) %>%
  mutate(n_trips = replace_na(n_trips, 0)) %>%
  left_join(trips_total_log, by = c("year", "fishery_depthtarget")) %>%
  mutate(perc_trips = 100 * n_trips / alltrips,
         type = "logbook")


# reorder factors
trip_freq_all <- bind_rows(frequ_trips_obs, frequ_trips_log)

# readable labels
species_labels <- c(SHRK = "Sharks",HNSH = "Mustelus spp.",SFSH = "Galeorhinus galeus",DGSH = "Squaliformes")
depth_labels   <- c(inshore_trawl = "Inshore", offshore_trawl = "Offshore")  # adjust to your actual levels

trip_freq_all = trip_freq_all %>%
  filter(fishery_depthtarget %in% c("inshore_trawl","offshore_trawl"))%>%
  filter(year>2004)%>%
  filter(year >= 2018 & fishery_depthtarget == "inshore_trawl" & type == "observer" | 
           year >= 2008 & fishery_depthtarget == "offshore_trawl" & type == "observer"| 
           type == "logbook")%>%
  filter(year<2023)%>%
  mutate(
    species_label = factor(species_labels[species_code], levels = species_labels),
    depth_label   = factor(depth_labels[fishery_depthtarget], levels = depth_labels)
  )%>%
  filter(species_code %in% c("SFSH","HNSH"))

avg_lines <- trip_freq_all %>%
  group_by(type, depth_label, species_label) %>%
  summarise(avg_perc = mean(perc_trips), .groups = "drop")

trip_freq_all%>%
  ggplot(aes(x = year, y = perc_trips, fill = type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_hline(
    data = avg_lines,
    aes(yintercept = avg_perc, color = type),
    linetype = "dashed",
    linewidth = 0.5,
    show.legend = FALSE
  )+
  facet_grid(depth_label ~ species_label) +
  scale_fill_manual(values = c(logbook = "grey60", observer = "#2166AC"), name = NULL) +
  scale_color_manual(values = c(logbook = "grey60", observer = "#08306B")) +
  labs(x = NULL, y = "Reported catch frequency (% of all trawls)") +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold",size = 15),
    axis.title  = element_text(size = 15, colour = "black"),
    axis.text.y = element_text(size = 10, colour = "black"),
    axis.text.x = element_text(angle = 90, hjust = 0)
  )+
  scale_y_continuous(breaks = seq(0,80,10),minor_breaks = seq(0,80,5))+
  scale_x_continuous(breaks = seq(2005,2024,2))
ggsave(file.path(dirs$figures, "Figure_6_trip_catch_frequency.png"),  width = 10, height = 5, dpi = 600, units = "in", bg = "white", limitsize = FALSE)


avg_lines %>%
  pivot_wider(names_from = depth_label,values_from = avg_perc)


