################################################################################
#### Figure S2 -- effect of removing shark/ray-only hauls
################################################################################
#
# Nominal CPUE with and without the 36 hauls in which only sharks and rays were recorded.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_S2_shark_ray_only_hauls.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

#### Figure S2 -- nominal CPUE before and after removing shark/ray-only drags ####
library(dplyr)
library(tidyr)
library(ggplot2)

# Observer CPUE (kg/h), one row per drag, one column per species code
cpue_all <- read.csv(file.path(dirs$prep, "cpue_all.csv"))

obs <- cpue_all |>
  filter(record_type == "O") |>
  select(drag_ID, year, species_code, cpuekgh) |>
  pivot_wider(names_from = species_code, values_from = cpuekgh, values_fill = 0)

# Drags where sharks + rays are 100% of the sampled catch
species_cols <- setdiff(names(obs), c("drag_ID", "year"))
obs <- obs |>
  mutate(total  = rowSums(across(all_of(species_cols))),
         elasmo = SHRK + RAJIDE,
         elasmo_only = total > 0 & elasmo == total)

# Check: should be 36 drags
message("Shark/ray-only drags removed: ", sum(obs$elasmo_only))

# Annual mean CPUE, original vs processed
plot_data <- bind_rows(
  obs |> group_by(year) |>
    summarise(Sharks = mean(SHRK), `Skates and rays` = mean(RAJIDE)) |>
    mutate(data = "Original data"),
  obs |> filter(!elasmo_only) |> group_by(year) |>
    summarise(Sharks = mean(SHRK), `Skates and rays` = mean(RAJIDE)) |>
    mutate(data = "Processed data")
) |>
  pivot_longer(c(Sharks, `Skates and rays`), names_to = "taxon", values_to = "cpue") |>
  filter(year >= 2008)

ggplot(plot_data, aes(year, cpue, colour = data)) +
  geom_path() +
  facet_grid(~ taxon) +
  scale_colour_manual(name = NULL, values = c("Original data" = "red", "Processed data" = "black")) +
  scale_x_continuous(breaks = seq(2008, 2024, 2), limits = c(2008, 2024)) +
  scale_y_continuous(breaks = seq(0, 40, 10), limits = c(0, 40)) +
  labs(x = NULL, y = "CPUE (kg/h)") +
  theme_bw() +
  theme(legend.position = "none",
        strip.text   = element_blank(),
        axis.text    = element_text(size = 12),
        axis.title.y = element_text(size = 18))

ggsave(file.path(dirs$figures, "Figure_S2_shark_ray_only_hauls.png"), width = 10, height = 5, dpi = 300)
