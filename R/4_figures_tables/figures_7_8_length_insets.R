################################################################################
#### Figures 7-8 -- length distribution insets
################################################################################
#
# Density of lengths in the small vs large discard samples:
#   Figure 7 inset = soupfin shark (observer SpecID 9); Figure 8 inset = all skates and rays.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_7_inset_soupfin_lengths.png, Figure_8_inset_ray_lengths.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(egg)   # theme_article()

observer <- read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
LB <- read.csv(raw_observer("obs_large_bycatch"))   # large discards: one row per measured specimen
UD <- read.csv(raw_observer("obs_length_freq"))     # small discards: counts per 1-cm length class

# Observer species IDs of all skates and rays
skate_ids <- observer %>%
  filter(species_code == "RAJIDE") %>%
  distinct(Species_ID) %>%
  pull(Species_ID)

length_inset <- function(spec_ids, file_name) {
  lb <- LB %>%
    filter(SpecID %in% spec_ids) %>%
    transmute(length = Length_CM, type = "largebycatch")
  ud <- UD %>%
    filter(SpecID %in% spec_ids) %>%
    pivot_longer(X5c:X145c, values_to = "presence", names_to = "length") %>%
    filter(presence > 0) %>%
    mutate(length = as.numeric(str_remove_all(length, "X|c"))) %>%
    select(length, presence) %>%
    uncount(weights = presence) %>%
    mutate(type = "unsorted_discards")

  bind_rows(ud, lb) %>%
    filter(length < 1000) %>%
    ggplot() +
    geom_density(aes(x = length, colour = type), lwd = 2) +
    theme_article() +
    scale_color_manual(values = c("#8d1588", "#c95b13")) +
    theme(legend.position = "none",
          axis.text.x = element_text(size = 20, colour = "black"),
          axis.title.x = element_text(size = 20)) +
    xlab("Length (cm)") +
    scale_x_continuous(breaks = seq(0, 200, 20), minor_breaks = seq(0, 200, 10))

  ggsave(file.path(dirs$figures, file_name), width = 10, height = 5, dpi = 600,
         units = "in", bg = "white", limitsize = FALSE)
}

length_inset(9,         "Figure_7_inset_soupfin_lengths.png")   # SpecID 9 = soupfin shark
length_inset(skate_ids, "Figure_8_inset_ray_lengths.png")
