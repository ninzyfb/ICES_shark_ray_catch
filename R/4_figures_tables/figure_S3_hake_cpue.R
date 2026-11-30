################################################################################
#### Figure S3 -- nominal hake CPUE
################################################################################
#
# Logbook vs observer nominal CPUE of Cape hakes.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_S3_hake_cpue.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

#### Figure S3 -- nominal hake CPUE, logbook vs observer, by sector ####
library(dplyr)
library(ggplot2)

# ---- Data --------------------------------------------------------------------
cpue_all   <- read.csv(file.path(dirs$prep, "cpue_all.csv"))
commercial <- read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
observer   <- read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))

# Sector per drag: same rule as the logbook cleaning (offshore if west of 20°E or deeper than 110 m)
sector_rule <- function(d) {
  d |>
    distinct(drag_ID, start_longitude, mean_depth) |>
    mutate(sector = ifelse(start_longitude < 20 | mean_depth > 110, "Offshore sector", "Inshore sector")) |>
    select(drag_ID, sector)
}
sectors <- bind_rows(sector_rule(commercial), sector_rule(observer)) |> distinct(drag_ID, .keep_all = TRUE)

# ---- Mean annual hake CPUE and standard error -------------------------------
hake <- cpue_all |>
  filter(species_code == "HAKE", weight != -1) |>        # -1 = not recorded
  left_join(sectors, by = "drag_ID") |>
  filter(!is.na(sector)) |>
  mutate(source = ifelse(record_type == "F", "Logbook", "Observer")) |>
  mutate(source = ifelse(record_type == "F", "Logbook", "Observer")) |>
  filter(source == "Logbook" & year >= 2005 |
           source == "Observer" & sector == "Offshore sector" & year >= 2005 |
           source == "Observer" & sector == "Inshore sector"  & year >= 2016) |>
  group_by(sector, source, year) |>
  summarise(mean = mean(cpuekgh),
            se   = sd(cpuekgh) / sqrt(n()),
            n    = n(), .groups = "drop")

# ---- Plot --------------------------------------------------------------------
ggplot(hake, aes(year, mean, colour = source, fill = source)) +
  geom_ribbon(aes(ymin = mean - se, ymax = mean + se), alpha = 0.3, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  facet_wrap(~ sector, scales = "free_y") +
  scale_colour_manual(values = c("Logbook" = "grey50", "Observer" = "darkorange"), name = NULL) +
  scale_fill_manual(values   = c("Logbook" = "grey50", "Observer" = "darkorange"), name = NULL) +
  scale_x_continuous(breaks = seq(2005, 2025, 5),limits = c(2005,2025)) +
  labs(x = "Year", y = expression("Mean annual CPUE (kg h"^-1*")")) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))

ggsave(file.path(dirs$figures, "Figure_S3_hake_cpue.png"), width = 12, height = 5, dpi = 300, bg = "white")
