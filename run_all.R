################################################################################
#### run_all.R -- runs the whole analysis, from raw data to paper            ####
################################################################################
#
# Open ICES_catch_paper.Rproj (so this folder is the working directory), check
# the data paths in R/00_config.R, then run this file.
#
# Every step saves its results to OUTPUTS/, so you can also run the scripts one
# at a time, or switch a step off below once it has finished (TRUE = run).
#
# The cleaning steps are OFF by default: steps 1.01 and 1.03 include a manual
# QGIS step (depth and grid cell along each drag; see README), so they cannot
# run unattended from start to finish.
#
#   Stage                                   Rough run time
#   1  cleaning (raw data -> cleaned data)  tens of minutes, plus the QGIS step
#   2  data preparation                     minutes
#   3  models: fits, CV, bootstrap          many hours (bootstrap is resumable)
#   4  figures and tables                   minutes
################################################################################

steps <- c(
  # 1. Cleaning -------------------------------------------------------------
  "R/1_cleaning/01_commercial_cleaning_part1.R"   = FALSE,
  "R/1_cleaning/02_commercial_cleaning_part2.R"   = FALSE,
  "R/1_cleaning/03_observer_cleaning_part1.R"     = FALSE,
  "R/1_cleaning/04_observer_cleaning_part2.R"     = FALSE,
  "R/1_cleaning/05_assign_sector.R"               = FALSE,
  "R/1_cleaning/06_large_bycatch_weights.R"       = FALSE,
  "R/1_cleaning/07_vessel_matching.R"             = FALSE,
  # 2. Data preparation -----------------------------------------------------
  "R/2_data_prep/01_observer_extrapolation.R"     = FALSE,
  "R/2_data_prep/02_nominal_cpue.R"               = FALSE,
  "R/2_data_prep/03_modelling_data.R"             = FALSE,
  # 3. Models ---------------------------------------------------------------
  "R/3_models/01_data_prep.R"                     = FALSE,
  "R/3_models/02_fit_models.R"                    = FALSE,
  "R/3_models/03_cross_validation.R"              = FALSE,
  "R/3_models/04_bootstrap.R"                     = FALSE,
  "R/3_models/05_summarise_bootstrap.R"           = FALSE,
  # 4. Figures and tables ---------------------------------------------------
  "R/4_figures_tables/figure_1_map.R"                         = TRUE,
  "R/4_figures_tables/table_S3_species_figure_3.R"            = TRUE,
  "R/4_figures_tables/figure_4_retained_catch.R"              = TRUE,
  "R/4_figures_tables/figures_5_6_table_S4_catch_frequency.R" = TRUE,
  "R/4_figures_tables/figures_7_8_sampling_strategies.R"      = TRUE,
  "R/4_figures_tables/figures_7_8_length_insets.R"            = TRUE,
  "R/4_figures_tables/figure_9_catch_estimates.R"             = TRUE,
  "R/4_figures_tables/figures_10_11_S4_S5_maps.R"             = TRUE,
  "R/4_figures_tables/tables_1-3_S1_S5_S6.R"                  = TRUE,
  "R/4_figures_tables/table_S2_hauls_per_vessel.R"            = TRUE,
  "R/4_figures_tables/figure_S1_observer_coverage.R"          = TRUE,
  "R/4_figures_tables/figure_S2_shark_ray_only_hauls.R"       = TRUE,
  "R/4_figures_tables/figure_S3_hake_cpue.R"                  = TRUE
)

for (script in names(steps)[steps]) {
  message("\n########## Running ", script, " ##########")
  t0 <- Sys.time()
  source(script, echo = FALSE)
  message("########## Finished ", script, " in ",
          round(difftime(Sys.time(), t0, units = "mins"), 1), " min ##########")
  rm(list = setdiff(ls(), c("steps", "script")))   # start each step clean
}

# Record the R and package versions used
source("R/00_config.R")
writeLines(capture.output(sessionInfo()), file.path(out_root, "sessionInfo.txt"))
