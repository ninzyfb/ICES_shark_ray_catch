################################################################################
#### 00_functions.R -- functions shared by the modelling scripts             ####
################################################################################
#
# Sourced by 02, 03 and 04. Nothing here runs on its own; it only DEFINES the
# functions for fitting, predicting and summarising the models.
################################################################################


#### 1. Fitting one model component ############################################
# All three wrap the same bam() call, so every model uses:
#   - the shared formula `formula_rhs` (set in 00_config.R)
#   - select = TRUE: extra shrinkage, so a smooth can be penalised to zero
#   - method = "fREML": fast REML for bam()
#   - discrete = TRUE: faster fitting by discretising covariates

fit_tweedie <- function(response, data, discrete = TRUE, rhs = formula_rhs) {
  f <- as.formula(paste(response, "~", rhs))
  bam(f, family = tw(), select = TRUE, method = "fREML", discrete = discrete, data = data)
}

fit_binomial <- function(response_binary, data, discrete = TRUE, rhs = formula_rhs) {
  f <- as.formula(paste(response_binary, "~", rhs))
  bam(f, family = binomial(link = "logit"), select = TRUE, method = "fREML",
      discrete = discrete, data = data)
}

fit_gamma <- function(response, data, discrete = TRUE, rhs = formula_rhs) {
  f <- as.formula(paste(response, "~", rhs))
  bam(f, family = Gamma(link = "log"), select = TRUE, method = "fREML",
      discrete = discrete, data = data)
}


#### 2. Fitting a whole framework ##############################################
# Returns a list holding the fitted model(s) for one framework and one taxon:
#   Tweedie:     list(framework, tweedie)
#   Delta-gamma: list(framework, binomial, gamma)
# In the delta-gamma model:
#   - the binomial part models the probability that the taxon is caught at all
#   - the gamma part models CPUE when it IS caught (fitted on positive drags only)
#   - expected CPUE = P(caught) x CPUE when caught

fit_framework <- function(framework, response, data,
                          gamma_discrete = TRUE, rhs = formula_rhs) {
  if (framework == "Tweedie") {
    list(framework = framework,
         tweedie   = fit_tweedie(response, data, rhs = rhs))

  } else if (framework == "Delta-gamma") {
    binary   <- paste0(response, "_binary")
    positive <- data[data[[binary]] > 0, ]
    list(framework = framework,
         binomial  = fit_binomial(binary, data, rhs = rhs),
         gamma     = fit_gamma(response, positive, discrete = gamma_discrete, rhs = rhs))

  } else {
    stop('framework must be "Tweedie" or "Delta-gamma"')
  }
}


#### 3. Predicting one model component #########################################
# Predicts CPUE for new drags, handling the vessel random effect carefully:
#
#   KNOWN vessel (the vessel has data in the fitting data):
#     normal prediction, INCLUDING that vessel's own effect.
#   UNKNOWN vessel (no data in the fitting data, or no matched vessel name):
#     prediction for an "average" vessel, i.e. the vessel effect set to zero
#     (exclude = "s(Vessel_Name)"). predict() still needs a valid vessel name to
#     run, so a placeholder is given, but it has no influence on the result.
#
# drop_unseen = TRUE (used in cross-validation): drags whose year, month or depth
#   bin does not occur in the fitting data are NOT predicted (returned as NA and
#   flagged), because the model has no information for that category.
# drop_unseen = FALSE (used for the logbook projections): all drags are predicted.
#
# Returns a list:
#   pred          predicted CPUE (kg/h), one value per row of newdata
#   known_vessel  TRUE if that drag's vessel was known to the model
#   seen          TRUE if that drag's year, month and depth bin were in the fitting data

predict_component <- function(mod, newdata, drop_unseen = FALSE) {
  mf <- mod$model                                    # the data the model was fitted on
  vessel_levels  <- levels(mf$Vessel_Name)           # every vessel level the model has
  vessels_w_data <- unique(as.character(mf$Vessel_Name))  # vessels that actually had data

  known <- as.character(newdata$Vessel_Name) %in% vessels_w_data
  seen  <- as.character(newdata$year_f)     %in% as.character(mf$year_f) &
           as.character(newdata$month_f)    %in% as.character(mf$month_f) &
           as.character(newdata$depth_calc) %in% as.character(mf$depth_calc)
  use   <- if (drop_unseen) seen else rep(TRUE, nrow(newdata))

  pred <- rep(NA_real_, nrow(newdata))

  # 1) known vessels: include the vessel effect
  idx <- which(use & known)
  if (length(idx) > 0) {
    nd <- newdata[idx, , drop = FALSE]
    nd$Vessel_Name <- factor(as.character(nd$Vessel_Name), levels = vessel_levels)
    pred[idx] <- as.numeric(predict(mod, newdata = nd, type = "response"))
  }

  # 2) unknown vessels: average vessel (vessel effect excluded)
  idx <- which(use & !known)
  if (length(idx) > 0) {
    nd <- newdata[idx, , drop = FALSE]
    nd$Vessel_Name <- factor(vessel_levels[1], levels = vessel_levels)   # placeholder only
    pred[idx] <- as.numeric(predict(mod, newdata = nd, type = "response",
                                    exclude = "s(Vessel_Name)"))
  }

  list(pred = pred, known_vessel = known, seen = seen)
}


#### 4. Predicting a whole framework ###########################################
# Combines the component predictions into expected CPUE (kg/h).
# For delta-gamma, a drag counts as "known vessel" only if BOTH parts knew it
# (the gamma part is fitted on positive drags only, so it may know fewer vessels).

predict_cpue <- function(fit, newdata, drop_unseen = FALSE) {
  if (fit$framework == "Tweedie") {
    p <- predict_component(fit$tweedie, newdata, drop_unseen)
    list(cpue = p$pred, pred_prob = NA_real_, pred_magnitude = NA_real_,
         known_vessel = p$known_vessel, seen = p$seen)
  } else {
    pb <- predict_component(fit$binomial, newdata, drop_unseen)
    pg <- predict_component(fit$gamma,    newdata, drop_unseen)
    list(cpue           = pb$pred * pg$pred,
         pred_prob      = pb$pred,
         pred_magnitude = pg$pred,
         known_vessel   = pb$known_vessel & pg$known_vessel,
         seen           = pb$seen & pg$seen)
  }
}


#### 5. Summarising cross-validation errors ####################################
# error = observed - predicted  (positive = the model UNDER-estimated)
# relative bias (%) = mean error / mean PREDICTED CPUE x 100
# correction factor = 1 + relative bias / 100
#   -> multiply a catch estimate by this to correct it for the bias
# RMSE = sqrt(mean(error^2)), the typical size of an error (lower = better)
#
# `...` = the grouping columns, e.g. year, or none for the pooled (all-years) value

summarise_bias <- function(cv_results, ...) {
  cv_results |>
    group_by(framework, taxon, fishery_depthtarget, ...) |>
    summarise(
      ME                = mean(error, na.rm = TRUE),
      mean_predicted    = mean(predicted, na.rm = TRUE),
      relative_bias_pct = ME / mean_predicted * 100,
      correction_factor = 1 + relative_bias_pct / 100,
      RMSE              = sqrt(mean(error^2, na.rm = TRUE)),
      n_drags           = n(),
      n_trips           = n_distinct(Trip_ID),
      n_vessels         = n_distinct(Vessel_Name),
      .groups = "drop"
    )
}


#### 6. Formatting helpers for tables ##########################################
# "116 (61-225)" from a mean and its CI; blank if there is no estimate
fmt_ci <- function(m, lo, hi, digits = 0) {
  ifelse(is.na(m), "",
         paste0(round(m, digits), " (", round(lo, digits), "-", round(hi, digits), ")"))
}

# Number to text with fixed decimals; blank if missing
fmt_num <- function(x, digits = 0) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
}

