################################################################################
#### Figure 4 -- retained catch reported in logbooks
################################################################################
#
# Annual retained catch of sharks, rays and St Joseph per sector.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_4_retained_catch.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

#### FIGURE 4: Retained logbook landings of sharks, rays and chimaeras ####
#
# Builds the whole figure from TWO plots instead of one plot per panel:
#   - Top block:    Sharks (all) | Skates & rays | St Joseph            (rows = Inshore / Offshore)
#   - Bottom block: Sharks (unidentified) | Soupfin | Smoothhound       (rows = Inshore / Offshore)
# Each block is ONE facet_grid(sector ~ group); patchwork stacks the two blocks.
# The two blocks are separate plots because they need different y-axis ranges (0-600 vs 0-130).
#
# Bars  = whole weight, stacked: light grey = reported per drag, dark grey = reported per trip only
# Line  = dressed (processed) weight, from trip-level landings
#
# NEEDS: triptype (made in the main script), and your custom_theme()

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)

source("R/00_plot_theme.R")   # your custom_theme()


#### 1. DATA (same as before) ####
commercial      <- read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
landing_catches <- read.csv(raw_commercial("landing_catches"))
# dragsnoeffort = catch that is in the landings but NOT in any drag record (i.e. reported per trip only)
dragsnoeffort   <- read.csv(raw_commercial("drags_no_effort"))

# keep only trips that are in the cleaned commercial data
retained_trips        <- unique(commercial$land_ID)
landingsfiltered      <- landing_catches %>% filter(land_ID %in% retained_trips)
dragsnoeffortfiltered <- dragsnoeffort   %>% filter(land_ID %in% retained_trips)
rm(landing_catches, dragsnoeffort)

# the logbook species codes used in this figure
codes <- c("SHRK", "DGSH", "SFSH", "HNSH", "RAJIDE", "SJSH")

# trip type for landings data ####
# this assigns the kind of trip
# important as landing data doesn't have trip type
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
# trip type for landings data ####


#### 2. One table of WHOLE weight: drag-level + trip-level ####

# whole weight reported per drag (from the drag records)
whole_drag <- commercial %>%
  filter(species_code %in% codes, fishery_depthtarget != "Both") %>%
  group_by(year, species_code, fishery_depthtarget) %>%
  summarise(total_catch = sum(weight) / 1000, .groups = "drop") %>%          # kg -> tonnes
  mutate(catchrecord = "drag")

# whole weight reported per trip only (in landings but not in any drag)
whole_trip <- dragsnoeffortfiltered %>%
  rename(year = docking_date_yy) %>%
  filter(species_code %in% codes) %>%
  left_join(triptype, by = "land_ID") %>%                                    # gives each trip its sector
  filter(!is.na(fishery_depthtarget), fishery_depthtarget != "Both") %>%
  group_by(year, species_code, fishery_depthtarget) %>%
  summarise(total_catch = sum(total_nominal_mass) / 1000, .groups = "drop") %>%
  mutate(catchrecord = "trip")

# stack them into one table, from 2005 onwards
whole <- bind_rows(whole_drag, whole_trip) %>%
  filter(year > 2004)


#### 3. One table of DRESSED weight (trip-level landings) ####
dressed <- landingsfiltered %>%
  rename(year = docking_date_yy) %>%
  filter(species_code %in% codes) %>%
  left_join(triptype, by = "land_ID") %>%
  filter(!is.na(fishery_depthtarget), fishery_depthtarget != "Both", year > 2004) %>%
  group_by(year, species_code, fishery_depthtarget) %>%
  summarise(total_catch = sum(total_landed_mass) / 1000, .groups = "drop")


#### 4. Give every species code a group name for each block ####

# TOP block: all shark codes together as "Sharks"
top_groups <- c(SHRK = "Sharks", DGSH = "Sharks", SFSH = "Sharks", HNSH = "Sharks",
                RAJIDE = "Rays", SJSH = "St Joseph")

# BOTTOM block: sharks only, at the finest level in the logbooks.
# DGSH (dogfish) is merged into unidentified sharks (Reviewer 3, comment D).
# These names are written as R "plotmath" so the Latin names can be in italics:
#   atop(a, b)  = put a on one line and b on the line below
#   italic(...) = italics;  ~ = a space
bottom_groups <- c(SHRK   = "atop(Sharks, (unidentified))",
                   DGSH   = "atop(Sharks, (unidentified))",
                   SFSH   = "atop(Soupfin~shark, (italic('Galeorhinus galeus')))",
                   HNSH   = "atop(Smoothhound~shark, (italic('Mustelus')~spp.))")

bottom_groups <- c(SHRK = "atop(bold('Sharks'), bold('(unidentified)'))",
                   DGSH = "atop(bold('Sharks'), bold('(unidentified)'))",
                   SFSH = "atop(bold('Soupfin shark'), bold('(')*bolditalic('Galeorhinus galeus')*bold(')'))",
                   HNSH = "atop(bold('Smoothhound shark'), bold('(')*bolditalic('Mustelus')~bold('spp.)'))")

# Sector names for the row labels on the right of each block
sector_names <- c(inshore_trawl = "Inshore", offshore_trawl = "Offshore")

# Order of the columns in each block
top_order    <- c("Sharks", "Rays", "St Joseph")
bottom_order <- unique(bottom_groups)   # the three bottom-block names, in the order above

# Add the group + sector names, then sum within each group
# (e.g. the four shark codes add up to one "Sharks" bar in the top block)
whole_top <- whole %>%
  mutate(group  = factor(top_groups[species_code], levels = top_order),
         sector = sector_names[fishery_depthtarget]) %>%
  group_by(year, group, sector, catchrecord) %>%
  summarise(total_catch = sum(total_catch), .groups = "drop")

dressed_top <- dressed %>%
  mutate(group  = factor(top_groups[species_code], levels = top_order),
         sector = sector_names[fishery_depthtarget]) %>%
  group_by(year, group, sector) %>%
  summarise(total_catch = sum(total_catch), .groups = "drop")

whole_bottom <- whole %>%
  filter(species_code %in% names(bottom_groups)) %>%                         # sharks only
  mutate(group  = factor(bottom_groups[species_code], levels = bottom_order),
         sector = sector_names[fishery_depthtarget]) %>%
  group_by(year, group, sector, catchrecord) %>%
  summarise(total_catch = sum(total_catch), .groups = "drop")

dressed_bottom <- dressed %>%
  filter(species_code %in% names(bottom_groups)) %>%
  mutate(group  = factor(bottom_groups[species_code], levels = bottom_order),
         sector = sector_names[fishery_depthtarget]) %>%
  group_by(year, group, sector) %>%
  summarise(total_catch = sum(total_catch), .groups = "drop")


#### 5. Panel letters (A-F top block, G-L bottom block) ####
# One letter per panel, read left to right, top to bottom.
# expand.grid makes every group x sector combination; arrange puts Inshore row first.
letters_top <- expand.grid(group = factor(top_order, levels = top_order),
                           sector = c("Inshore", "Offshore")) %>%
  arrange(sector, group) %>%
  mutate(label = LETTERS[1:6])

letters_bottom <- expand.grid(group = factor(bottom_order, levels = bottom_order),
                              sector = c("Inshore", "Offshore")) %>%
  arrange(sector, group) %>%
  mutate(label = LETTERS[7:12])


#### 6. Layers shared by both blocks ####
# A list of ggplot pieces; adding the list to a plot adds all of them at once,
# so both blocks look identical without copying the code twice.
# (facet_grid is added separately to each block below, because only the bottom block
#  needs its column titles read as plotmath for the italics)
shared_layers <- list(
  scale_fill_manual(values = c(drag = "lightgrey", trip = "grey40"),
                    labels = c(drag = "Whole weight (reported per drag)",
                               trip = "Whole weight (reported per trip only)"),
                    name = NULL),
  scale_colour_manual(values = c("Dressed weight" = "red"), name = NULL),
  scale_x_continuous(breaks = seq(2005, 2020, 5)),
  labs(x = NULL, y = "Catch (tonnes)"),
  custom_theme(),
  theme(legend.position = "top",
        strip.text = element_text(face = "bold", size = 12),        # column titles on top, sector labels on the right
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8))
)


#### 7. The two blocks ####

p_top <- ggplot(whole_top, aes(x = year, y = total_catch)) +
  geom_col(aes(fill = catchrecord), colour = "black", linewidth = 0.3) +            # stacked bars (drag + trip)
  geom_line(data = dressed_top, aes(colour = "Dressed weight"), linewidth = 0.8) +  # red dressed-weight line
  #geom_point(data = dressed_top, aes(colour = "Dressed weight"), size = 0.8) +
  geom_text(data = letters_top, aes(x = -Inf, y = Inf, label = label),              # panel letter, top-left corner
            hjust = -0.3, vjust = 1.3, fontface = "bold", size = 6, inherit.aes = FALSE) +
  facet_grid(sector ~ group) +                                                      # rows = sector (labels on right), columns = group
  shared_layers

p_bottom <- ggplot(whole_bottom, aes(x = year, y = total_catch)) +
  geom_col(aes(fill = catchrecord), colour = "black", linewidth = 0.3) +
  geom_line(data = dressed_bottom, aes(colour = "Dressed weight"), linewidth = 0.8) +
  #geom_point(data = dressed_bottom, aes(colour = "Dressed weight"), size = 0.8) +
  geom_text(data = letters_bottom, aes(x = -Inf, y = Inf, label = label),
            hjust = -0.3, vjust = 1.3, fontface = "bold", size = 6, inherit.aes = FALSE) +
  facet_grid(sector ~ group,
             labeller = labeller(group = label_parsed)) +     # read the column titles as plotmath -> italic Latin names
  shared_layers +
  labs(subtitle = "Sharks at the highest taxonomic resolution available in logbooks:")


#### 8. Stack the blocks and save ####
# guides = "collect" merges the identical legends of both blocks into one at the top
fig4 <- p_top / p_bottom + plot_layout(guides = "collect") &
  theme(legend.position = "none")+
  theme(text        = element_text(size = 10),
        axis.text   = element_text(size = 7),
        axis.title  = element_text(size = 10),
        strip.text  = element_text(size = 10, face = "bold"),
        legend.text = element_text(size = 8))

fig4
ggsave(file.path(dirs$figures, "Figure_4_retained_catch.png"), fig4,
       width = 170, height = 150, units = "mm", dpi = 600, bg = "white")
