################################################################################
#### 04_bootstrap.R -- vessel-block bootstrap and projection onto logbooks   ####
################################################################################
#
# WHAT THIS SCRIPT DOES
#   For each of the 1,000 bootstrap replicates, and for each framework:
#     1. Resample whole VESSELS from the observer data, with replacement.
#     2. Refit the model(s) to that resampled data.
#     3. Predict CPUE for every logbook drag, and turn it into catch:
#          catch (kg) = predicted CPUE (kg/h) x drag duration (h)
#     4. Sum the catch by year and sector (and by planning unit, for the maps).
#   The spread of the 1,000 totals gives the 95% confidence intervals.
#
# WHY RESAMPLE VESSELS
#   Drags from the same vessel are more alike than drags from different vessels.
#   Resampling whole vessels keeps all of a vessel's drags together, so the
#   confidence intervals include the uncertainty from having observed only some
#   vessels. Refitting the model each time carries the parameter uncertainty
#   through to the catch estimates.
#   Note: a vessel drawn twice keeps its name, so the model treats it as one
#   vessel with twice the data. This is kept so that each logbook vessel can
#   still be matched to its own vessel effect when predicting.
#
# HOW VESSELS ARE HANDLED WHEN PREDICTING (see predict_component in 00_functions.R)
#   - logbook vessel present in the resampled data: its own vessel effect is used
#   - logbook vessel not drawn in this replicate, never observed, or without a
#     matched name: predicted as an "average" vessel (vessel effect = 0)
#   Previously, drags without a matched vessel name could be given NA and dropped
#   from the totals without warning; now every drag gets a prediction.
#
# RUN TIME AND RESUMING
#   This is the slow step. Replicates are run in batches of 100 and each batch is
#   saved as soon as it finishes. If R stops part-way, run the script again: it
#   skips the batches that are already saved.
#   If you change the model formula or the bootstrap settings, the old batches
#   are no longer valid -- the script will stop and ask you to delete them.
#
# OUTPUT
#   OUTPUTS/03_bootstrap/replicates/<framework>/batch_XXX.rds
#     year : catch per replicate x taxon x year x sector (tonnes)
#     grid : catch per replicate x taxon x planning unit x year (main framework only)
#     log  : which replicates worked, failed, and how many drags were unpredictable
################################################################################

source("R/00_config.R")
source("R/00_functions.R")

prep <- readRDS(file.path(dirs$data, "prepared_data.rds"))
model_vessel   <- prep$model_vessel
project_vessel <- prep$project_vessel |>
  select(drag_ID, year, year_f, month_f, depth_calc, start_latitude, start_longitude,
         Vessel_Name, fishery_depthtarget, fishing_duration_min, pu_id)


#### 1. Vessel resampling ######################################################
# Split the observer data by vessel ONCE; each replicate then just picks vessels.
data_by_vessel <- split(model_vessel, as.character(model_vessel$Vessel_Name))
vessel_ids     <- names(data_by_vessel)
message("Observer vessels available for resampling: ", length(vessel_ids))

resample_by_vessel <- function() {
  draws <- sample(vessel_ids, size = length(vessel_ids), replace = TRUE)
  bind_rows(data_by_vessel[draws])
}


#### 2. One bootstrap replicate ################################################
# set.seed(b) makes replicate b draw the SAME vessels for both frameworks, so the
# Tweedie and delta-gamma results are directly comparable replicate by replicate.

boot_one <- function(b, framework, save_grid) {
  set.seed(b)
  obs <- resample_by_vessel()

  out_year <- list(); out_grid <- list(); out_log <- list()

  for (tx in names(taxa)) {
    # (a) refit the model to the resampled data
    fit <- tryCatch(
      fit_framework(framework, taxa[[tx]], obs,
                    gamma_discrete = gamma_discrete_boot, rhs = formula_rhs),
      error = function(e) e)
    if (inherits(fit, "error")) {
      out_log[[tx]] <- tibble(boot_id = b, taxon = tx, status = "fit failed",
                              message = conditionMessage(fit))
      next
    }

    # (b) predict CPUE for every logbook drag
    p <- tryCatch(predict_cpue(fit, project_vessel, drop_unseen = FALSE),
                  error = function(e) e)
    if (inherits(p, "error")) {
      out_log[[tx]] <- tibble(boot_id = b, taxon = tx, status = "predict failed",
                              message = conditionMessage(p))
      next
    }

    # (c) catch per drag (kg) = CPUE (kg/h) x duration (h)
    drag_catch <- project_vessel |>
      transmute(year, fishery_depthtarget, pu_id,
                catch_kg = p$cpue * fishing_duration_min / 60)

    # (d) totals per year and sector (tonnes)
    out_year[[tx]] <- drag_catch |>
      group_by(year, fishery_depthtarget) |>
      summarise(total_t    = sum(catch_kg, na.rm = TRUE) / 1000,
                n_drags_na = sum(is.na(catch_kg)),
                .groups = "drop") |>
      mutate(boot_id = b, taxon = tx)

    # (e) totals per planning unit and year (for the maps)
    if (save_grid) {
      out_grid[[tx]] <- drag_catch |>
        group_by(pu_id, year, fishery_depthtarget) |>
        summarise(catch_t = sum(catch_kg, na.rm = TRUE) / 1000, .groups = "drop") |>
        mutate(boot_id = b, taxon = tx)
    }

    out_log[[tx]] <- tibble(boot_id = b, taxon = tx, status = "ok", message = NA_character_,
                            n_drags_na = sum(is.na(drag_catch$catch_kg)),
                            pct_drags_avg_vessel = mean(!p$known_vessel) * 100)
  }

  list(year = bind_rows(out_year), grid = bind_rows(out_grid), log = bind_rows(out_log))
}


#### 3. Run all replicates, in batches, in parallel ############################
plan(multisession, workers = n_cores)
message("Running on ", n_cores, " cores")

# The settings that make a set of saved batches valid
settings_stamp <- list(formula_rhs = formula_rhs, n_boot = n_boot,
                       boot_batch_size = boot_batch_size,
                       gamma_discrete_boot = gamma_discrete_boot,
                       n_logbook_drags = nrow(project_vessel),
                       n_observer_drags = nrow(model_vessel))

batches <- split(seq_len(n_boot), ceiling(seq_len(n_boot) / boot_batch_size))

for (fw in frameworks) {
  say("Bootstrap: ", fw)
  fw_dir <- file.path(dirs$boot, "replicates", gsub("[^A-Za-z]", "", tolower(fw)))
  dir.create(fw_dir, recursive = TRUE, showWarnings = FALSE)

  # Stop if saved batches were made with different settings
  stamp_file <- file.path(fw_dir, "settings.rds")
  if (file.exists(stamp_file) && !identical(readRDS(stamp_file), settings_stamp)) {
    stop("The batches in ", fw_dir, " were made with different settings (e.g. an older ",
         "formula). Delete that folder and run this script again.")
  }
  saveRDS(settings_stamp, stamp_file)

  for (i in seq_along(batches)) {
    batch_file <- file.path(fw_dir, sprintf("batch_%03d.rds", i))
    if (file.exists(batch_file)) {
      message("  batch ", i, " of ", length(batches), " already done - skipping")
      next
    }
    t0 <- Sys.time()
    res <- future_map(batches[[i]], boot_one,
                      framework = fw, save_grid = fw %in% save_grid_for,
                      .progress = TRUE,
                      .options = furrr_options(seed = TRUE,
                                               packages = c("mgcv", "dplyr", "tibble")))
    saveRDS(list(year = bind_rows(map(res, "year")),
                 grid = bind_rows(map(res, "grid")),
                 log  = bind_rows(map(res, "log"))),
            batch_file)
    message("  batch ", i, " of ", length(batches), " saved (",
            round(difftime(Sys.time(), t0, units = "mins"), 1), " min)")
    rm(res); gc()
  }
}

plan(sequential)
say("Bootstrap finished -- now run 05_summarise_bootstrap.R")
