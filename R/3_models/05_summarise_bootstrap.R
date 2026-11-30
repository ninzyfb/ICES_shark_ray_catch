################################################################################
#### 05_summarise_bootstrap.R -- catch estimates and CIs from the bootstrap  ####
################################################################################
#
# WHAT THIS SCRIPT DOES
#   Turns the 1,000 bootstrap replicates into the numbers reported in the paper:
#     1. Annual catch per taxon and sector: mean and 95% CI
#     2. Average annual catch per taxon and sector (2014-2022 offshore,
#        2018-2022 inshore): mean and 95% CI, uncorrected and bias-corrected
#     3. Fishery-wide average annual catch, 2018-2022 (both sectors modelled)
#     4. Catch per planning unit (for the maps, main framework only)
#
# HOW THE AVERAGE AND ITS CI ARE CALCULATED
#   Within EACH replicate, the annual totals are averaged first; the mean and
#   2.5% / 97.5% percentiles are then taken across the 1,000 replicate averages.
#   (Averaging the annual CIs would be wrong: CIs cannot be added or averaged.)
#
# HOW THE BIAS CORRECTION IS APPLIED
#   corrected catch = catch x correction factor (pooled, from 03_cross_validation)
#   One factor per framework x taxon x sector, applied to every replicate. The
#   corrected CI therefore reflects bootstrap uncertainty only, not uncertainty
#   in the correction factor itself.
#
# OUTPUT (OUTPUTS/03_bootstrap/)
#   annual_by_boot.csv          every replicate's annual totals
#   annual_estimates.csv        annual mean + 95% CI (+ corrected)
#   average_estimates.csv       average annual catch per taxon x sector (+ corrected)
#   fishery_total_2018_2022.csv fishery-wide totals (+ corrected)
#   grid_average.csv            mean, CI and CV of average annual catch per planning unit
#   grid_annual.csv             mean annual catch per planning unit and year
#   OUTPUTS/diagnostics/05_bootstrap_replicates.csv   replicates that worked/failed
################################################################################

source("R/00_config.R")
source("R/00_functions.R")

# Pooled correction factors from the cross-validation
cf <- read_csv(file.path(dirs$cv, "bias_pooled.csv"), show_col_types = FALSE) |>
  select(framework, taxon, fishery_depthtarget, correction_factor)

# Number of years averaged over in each sector (offshore 2014-2022, inshore 2018-2022)
n_years <- last_logbook_year - first_year + 1


#### 1. Read the replicate batches #############################################
say("1. Reading bootstrap batches")

annual_by_boot <- list(); boot_log <- list(); grid_avg_boot <- list(); grid_annual_parts <- list()

for (fw in frameworks) {
  fw_dir <- file.path(dirs$boot, "replicates", gsub("[^A-Za-z]", "", tolower(fw)))
  files  <- list.files(fw_dir, pattern = "^batch_.*\\.rds$", full.names = TRUE)
  if (length(files) == 0) stop("No bootstrap batches found for ", fw, " -- run 04_bootstrap.R first.")
  message("  ", fw, ": ", length(files), " batch files")

  for (f in files) {
    b <- readRDS(f)
    annual_by_boot[[f]] <- b$year |> mutate(framework = fw)
    boot_log[[f]]       <- b$log  |> mutate(framework = fw)

    # Grid outputs are reduced batch by batch to keep memory use low
    if (nrow(b$grid) > 0) {
      # average annual catch per planning unit, per replicate
      grid_avg_boot[[f]] <- b$grid |>
        group_by(boot_id, taxon, pu_id, fishery_depthtarget) |>
        summarise(catch_t = sum(catch_t), .groups = "drop") |>
        mutate(avg_annual_t = catch_t / n_years[fishery_depthtarget]) |>
        group_by(boot_id, taxon, pu_id) |>
        summarise(avg_annual_t = sum(avg_annual_t), .groups = "drop") |>
        mutate(framework = fw)
      # running sums for the mean per planning unit and year
      grid_annual_parts[[f]] <- b$grid |>
        group_by(taxon, pu_id, year) |>
        summarise(sum_t = sum(catch_t), n_boot = n_distinct(boot_id), .groups = "drop") |>
        mutate(framework = fw)
    }
  }
}
annual_by_boot <- bind_rows(annual_by_boot)
boot_log       <- bind_rows(boot_log)
save_csv(annual_by_boot, dirs$boot, "annual_by_boot.csv")


#### 2. Which replicates worked ################################################
say("2. Replicate check")

diag_boot <- boot_log |>
  group_by(framework, taxon) |>
  summarise(n_ok             = sum(status == "ok"),
            n_fit_failed     = sum(status == "fit failed"),
            n_predict_failed = sum(status == "predict failed"),
            max_drags_na     = max(n_drags_na, na.rm = TRUE),
            mean_pct_drags_avg_vessel = round(mean(pct_drags_avg_vessel, na.rm = TRUE), 1),
            .groups = "drop")
save_csv(diag_boot, dirs$diag, "05_bootstrap_replicates.csv")
print(diag_boot)
if (any(diag_boot$n_ok < n_boot)) {
  warning("Some replicates failed; estimates use the successful ones only. ",
          "Report the number used. Failure messages: see the log in the batch files.")
}
if (any(diag_boot$max_drags_na > 0)) {
  warning("Some logbook drags could not be predicted in some replicates (NA catch). Check!")
}


#### 3. Annual estimates #######################################################
say("3. Annual estimates")

annual_estimates <- annual_by_boot |>
  group_by(framework, taxon, fishery_depthtarget, year) |>
  summarise(mean = mean(total_t),
            lower = quantile(total_t, 0.025),
            upper = quantile(total_t, 0.975),
            n_boot = n(), .groups = "drop") |>
  left_join(cf, by = c("framework", "taxon", "fishery_depthtarget")) |>
  mutate(corrected_mean  = mean  * correction_factor,
         corrected_lower = lower * correction_factor,
         corrected_upper = upper * correction_factor)
save_csv(annual_estimates, dirs$boot, "annual_estimates.csv")


#### 4. Average annual catch per taxon and sector ##############################
say("4. Average annual catch per taxon and sector")

average_estimates <- annual_by_boot |>
  group_by(framework, taxon, fishery_depthtarget, boot_id) |>
  summarise(avg_t = mean(total_t), .groups = "drop") |>          # average WITHIN each replicate
  left_join(cf, by = c("framework", "taxon", "fishery_depthtarget")) |>
  mutate(avg_corrected_t = avg_t * correction_factor) |>
  group_by(framework, taxon, fishery_depthtarget, correction_factor) |>
  summarise(mean  = mean(avg_t),
            lower = quantile(avg_t, 0.025),
            upper = quantile(avg_t, 0.975),
            corrected_mean  = mean(avg_corrected_t),
            corrected_lower = quantile(avg_corrected_t, 0.025),
            corrected_upper = quantile(avg_corrected_t, 0.975),
            n_boot = n(), .groups = "drop") |>
  mutate(years = paste0(first_year[fishery_depthtarget], "-", last_logbook_year))
save_csv(average_estimates, dirs$boot, "average_estimates.csv")
print(average_estimates |> select(framework, taxon, fishery_depthtarget, mean, lower, upper, corrected_mean))


#### 5. Fishery-wide average annual catch, 2018-2022 ###########################
# Only 2018-2022 has estimates for BOTH sectors, so the fishery-wide total is
# given for that period. Summed per replicate and year first, then averaged.
say("5. Fishery-wide totals, 2018-2022")

both_years <- max(first_year):last_logbook_year
annual_by_boot <- read_csv(file.path(dirs$boot, "annual_by_boot.csv"), show_col_types = FALSE)

fishery_by_boot <- annual_by_boot |>
  filter(year %in% both_years) |>
  left_join(cf, by = c("framework", "taxon", "fishery_depthtarget")) |>
  mutate(total_corrected_t = total_t * correction_factor)

summarise_total <- function(d, ...) {
  d |>
    group_by(framework, boot_id, year, ...) |>
    summarise(t = sum(total_t), tc = sum(total_corrected_t), .groups = "drop") |>
    group_by(framework, boot_id, ...) |>
    summarise(t = mean(t), tc = mean(tc), .groups = "drop") |>
    group_by(framework, ...) |>
    summarise(mean = mean(t), lower = quantile(t, 0.025), upper = quantile(t, 0.975),
              corrected_mean  = mean(tc),
              corrected_lower = quantile(tc, 0.025),
              corrected_upper = quantile(tc, 0.975),
              n_boot = n(), .groups = "drop")
}

fishery_total <- bind_rows(
  summarise_total(fishery_by_boot) |> mutate(taxon = "Sharks, skates and rays"),
  summarise_total(fishery_by_boot, taxon)
) |>
  mutate(years = paste0(min(both_years), "-", max(both_years))) |>
  relocate(framework, taxon)
save_csv(fishery_total, dirs$boot, "fishery_total_2018_2022.csv")
print(fishery_total)


#### 6. Grid (planning-unit) summaries for the maps ############################
say("6. Planning-unit summaries")

if (length(grid_avg_boot) > 0) {
  # Average annual catch per planning unit: mean, 95% CI and coefficient of
  # variation (CV = SD / mean) across replicates -- Figures 10-11.
  grid_average <- bind_rows(grid_avg_boot) |>
    group_by(framework, taxon, pu_id) |>
    summarise(mean_t  = mean(avg_annual_t),
              sd_t    = sd(avg_annual_t),
              lower_t = quantile(avg_annual_t, 0.025),
              upper_t = quantile(avg_annual_t, 0.975),
              .groups = "drop") |>
    mutate(cv = ifelse(mean_t > 0, sd_t / mean_t, NA_real_))
  save_csv(grid_average, dirs$boot, "grid_average.csv")

  # Mean catch per planning unit and year across replicates -- Figures S4-S5
  grid_annual <- bind_rows(grid_annual_parts) |>
    group_by(framework, taxon, pu_id, year) |>
    summarise(mean_t = sum(sum_t) / sum(n_boot), .groups = "drop")
  save_csv(grid_annual, dirs$boot, "grid_annual.csv")
} else {
  message("  no grid outputs saved (see save_grid_for in 00_config.R)")
}
