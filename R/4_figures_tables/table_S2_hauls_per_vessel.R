################################################################################
#### Table S2 -- observer hauls sampled per vessel and year
################################################################################
#
# Number of hauls per vessel and year in the observer unsorted-sample data used
# to fit the CPUE models (2014-2024).
#
# OUTPUT: OUTPUTS/paper_tables/Table_S2_hauls_per_vessel.csv
#   NOTE: this table contains vessel names, so it stays in OUTPUTS (never in
#   the repository). Anonymise the names before publishing if required.
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

model_vessel <- readRDS(file.path(dirs$data, "prepared_data.rds"))$model_vessel

table_S2 <- model_vessel %>%
  group_by(Vessel_Name, year) %>%
  summarise(count = n_distinct(drag_ID), .groups = "drop") %>%
  arrange(year) %>%
  pivot_wider(names_from = year, values_from = count)

save_csv(table_S2, dirs$tables, "Table_S2_hauls_per_vessel.csv")
