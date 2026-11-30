################################################################################
#### Figure 9 -- annual estimated total catch vs retained catch              ####
################################################################################
#
# Draws Figure 9 from the saved results of R/3_models (nothing is refitted):
#   annual estimated total catch (Delta-gamma, 95% bootstrap CI) vs retained catch.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_9_catch_estimates.png
################################################################################

source("R/00_config.R")
source("R/00_functions.R")

prep             <- readRDS(file.path(dirs$data, "prepared_data.rds"))
landings         <- prep$landings
annual_estimates <- read_csv(file.path(dirs$boot, "annual_estimates.csv"), show_col_types = FALSE)

theme_paper <- theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "grey95"),
        legend.position  = "bottom",
        axis.text        = element_text(colour = "black"))

save_fig <- function(p, name, width = 10, height = 7) {
  path <- file.path(dirs$figures, name)
  ggsave(path, p, dpi = 300, width = width, height = height)
  message("  saved: ", path)
}


#### Figure 9 -- annual catch estimates vs retained catch ######################
say("Figure 9")

fig9_est <- annual_estimates |>
  filter(framework == main_framework) |>
  mutate(sector = factor(sector_labels[fishery_depthtarget], levels = sector_labels))

fig9_ret <- landings |>
  filter(year >= min(first_year), year <= last_logbook_year,
         fishery_depthtarget %in% names(sector_labels)) |>
  mutate(sector = factor(sector_labels[fishery_depthtarget], levels = sector_labels))

fig9 <- ggplot() +
  geom_ribbon(data = fig9_est, aes(year, ymin = lower, ymax = upper),
              fill = "steelblue", alpha = 0.2) +
  geom_line(data = fig9_est, aes(year, mean, colour = "Estimated total catch (95% CI)"),
            linewidth = 0.8) +
  #geom_line(data = fig9_est, aes(year, corrected_mean, colour = "Bias-corrected estimate"),
  #          linewidth = 0.6, linetype = "dashed") +
  geom_line(data = fig9_ret, aes(year, retained_t, colour = "Retained catch (logbooks)"),
            linewidth = 0.8) +
  facet_grid(taxon ~ sector) +
  scale_colour_manual(values = c("Estimated total catch (95% CI)" = "steelblue",
                                 "Bias-corrected estimate"        = "grey30",
                                 "Retained catch (logbooks)"      = "darkgreen")) +
  scale_x_continuous(breaks = seq(min(first_year), last_logbook_year, 2)) +
  scale_y_continuous(breaks = seq(0,1500,200),minor_breaks = seq(0,1500,100)) +
  labs(x = NULL, y = "Catch (mt)", colour = NULL) +
  theme_paper+
  theme(strip.text = element_blank(),
        panel.grid.minor.y = element_line(colour = "grey92", linewidth = 0.3))
save_fig(fig9, "Figure_9_catch_estimates.png")


