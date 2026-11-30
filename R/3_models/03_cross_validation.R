################################################################################
#### 03_cross_validation.R -- trip-blocked 10-fold cross-validation          ####
################################################################################
#
# WHAT THIS SCRIPT DOES
#   Tests how well each framework predicts CPUE for data it has NOT been fitted
#   on, and estimates its bias. The bias is later used to correct the catch
#   estimates (correction factor = 1 + relative bias / 100).
#
# HOW THE DATA ARE SPLIT
#   Whole TRIPS (not single drags) are assigned to 10 folds, so all drags from a
#   trip are either in the training data or in the test data, never both.
#   Inshore and offshore trips are dealt out separately, so both sectors are
#   spread evenly over the folds. Each fold is held out in turn: the model is
#   fitted on the other 9 folds and predicts the held-out trips.
#
# WHY TRIPS AND NOT VESSELS
#   The logbook drags we predict onto are NEW TRIPS by vessels that ARE in the
#   observer data. The CV should copy that situation (Roberts et al. 2017), so
#   whole trips are held out and the model KEEPS each vessel's random effect
#   when predicting, because the vessel is still known from its other trips.
#   A vessel with ALL its trips in the test fold is predicted as an "average"
#   vessel (vessel effect = 0); how often this happens is saved as a diagnostic.
#
# OUTPUT
#   OUTPUTS/02_cross_validation/cv_results.rds         every test drag: observed, predicted, error
#   OUTPUTS/02_cross_validation/bias_by_year.csv       annual bias (Tables 2-3)
#   OUTPUTS/02_cross_validation/bias_pooled.csv        pooled bias + correction factors (Table S6)
#   OUTPUTS/diagnostics/03_*.csv                       fold balance, unknown vessels, dropped drags
################################################################################

source("R/00_config.R")
source("R/00_functions.R")

prep <- readRDS(file.path(dirs$data, "prepared_data.rds"))
model_vessel <- prep$model_vessel


#### 1. Assign each trip to one of 10 folds ####################################
say("1. Assigning trips to folds")
set.seed(seed)

# One row per trip, with the sector most of its drags were in
trip_table <- model_vessel |>
  filter(!is.na(Trip_ID)) |>
  count(Trip_ID, fishery_depthtarget) |>
  group_by(Trip_ID) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(fold_trip = NA_integer_)

# Within each sector: shuffle the trips, then deal them out 1, 2, ..., 10, 1, 2, ...
for (s in unique(trip_table$fishery_depthtarget)) {
  rows <- which(trip_table$fishery_depthtarget == s)
  rows <- rows[sample(length(rows))]
  trip_table$fold_trip[rows] <- rep(seq_len(k_folds), length.out = length(rows))
}

# Every drag gets its trip's fold. Drags with no trip ID get NA and are left out.
model_vessel <- model_vessel |>
  left_join(trip_table |> select(Trip_ID, fold_trip), by = "Trip_ID")

# CHECK: every trip is in exactly one fold
stopifnot(model_vessel |> filter(!is.na(Trip_ID)) |>
            group_by(Trip_ID) |> summarise(k = n_distinct(fold_trip)) |>
            pull(k) |> max() == 1)

# Fold balance: drags, trips and vessels per fold and sector
fold_balance <- model_vessel |>
  filter(!is.na(fold_trip)) |>
  group_by(fold_trip, fishery_depthtarget) |>
  summarise(n_drags = n(), n_trips = n_distinct(Trip_ID),
            n_vessels = n_distinct(Vessel_Name), .groups = "drop")
save_csv(fold_balance, dirs$diag, "03_cv_fold_balance.csv")


#### 2. One CV fold ############################################################
# Fits the framework on 9 folds and predicts the held-out fold. Test drags whose
# year, month or depth bin is missing from the training data are not predicted
# (the model has no information for that category); they are counted instead.

run_cv_fold <- function(fold_i, framework, taxon, data) {
  response <- taxa[[taxon]]
  train <- data |> filter(fold_trip != fold_i)   # filter() also drops NA folds
  test  <- data |> filter(fold_trip == fold_i)

  fit <- tryCatch(fit_framework(framework, response, train),
                  error = function(e) {
                    message("    ", framework, " ", taxon, " fold ", fold_i, ": fit failed - ", e$message)
                    NULL })
  if (is.null(fit)) return(NULL)

  p <- tryCatch(predict_cpue(fit, test, drop_unseen = TRUE),
                error = function(e) {
                  message("    ", framework, " ", taxon, " fold ", fold_i, ": predict failed - ", e$message)
                  NULL })
  if (is.null(p)) return(NULL)

  test |>
    mutate(framework      = framework,
           taxon          = taxon,
           fold           = fold_i,
           pred_prob      = p$pred_prob,        # delta-gamma only: P(caught)
           pred_magnitude = p$pred_magnitude,   # delta-gamma only: CPUE when caught
           predicted      = p$cpue,
           observed       = .data[[response]],
           error          = observed - predicted,   # positive = model under-estimated
           vessel_known   = p$known_vessel,
           category_seen  = p$seen) |>
    select(framework, taxon, fold, drag_ID, Trip_ID, Vessel_Name, year, fishery_depthtarget,
           observed, predicted, pred_prob, pred_magnitude, error, vessel_known, category_seen)
}


#### 3. Run the CV for every framework and taxon ###############################
say("3. Running the cross-validation (2 frameworks x 2 taxa x 10 folds)")

cv_all <- list()
for (fw in frameworks) for (tx in names(taxa)) {
  message("  ", fw, " - ", tx)
  cv_all[[paste(fw, tx)]] <- map_dfr(seq_len(k_folds), run_cv_fold,
                                     framework = fw, taxon = tx, data = model_vessel)
}
cv_all <- bind_rows(cv_all)
saveRDS(cv_all, file.path(dirs$cv, "cv_results.rds"))

# CHECK: every fold came back for every framework x taxon (should all be 10)
folds_returned <- cv_all |> group_by(framework, taxon) |> summarise(n_folds = n_distinct(fold), .groups = "drop")
print(folds_returned)
if (any(folds_returned$n_folds < k_folds)) warning("Some CV folds failed -- see messages above.")


#### 4. Bias: annual and pooled ################################################
say("4. Bias summaries")

cv_used <- cv_all |> filter(category_seen)   # drags that were actually predicted

bias_by_year <- summarise_bias(cv_used, year)   # one value per year (SM table / figure)
bias_pooled  <- summarise_bias(cv_used)         # all years together (Table S6; used for correction)

save_csv(bias_by_year, dirs$cv, "bias_by_year.csv")
save_csv(bias_pooled,  dirs$cv, "bias_pooled.csv")
print(bias_pooled |> select(framework, taxon, fishery_depthtarget, relative_bias_pct,
                            correction_factor, RMSE, n_drags))


#### 5. Diagnostics to report in the Methods ###################################
say("5. Diagnostics")

# (a) Test drags from a vessel the training data did not contain (predicted as an
#     average vessel), and (b) test drags not predicted because their year, month
#     or depth bin was missing from the training data.
diag_cv <- cv_all |>
  group_by(framework, taxon, fishery_depthtarget) |>
  summarise(n_test_drags            = n(),
            n_not_predicted_unseen  = sum(!category_seen),
            n_vessel_unknown        = sum(!vessel_known & category_seen),
            pct_vessel_unknown      = round(n_vessel_unknown / sum(category_seen) * 100, 1),
            .groups = "drop")
save_csv(diag_cv, dirs$diag, "03_cv_unknown_vessels_and_dropped_drags.csv")
print(diag_cv)

# (c) Drags with no trip ID, left out of the CV entirely
n_no_trip <- sum(is.na(model_vessel$fold_trip))
message("  Observer drags with no trip ID (not in the CV): ", n_no_trip)
