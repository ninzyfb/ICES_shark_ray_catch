################################################################################
#### 02_fit_models.R -- main model fits, checks and model selection          ####
################################################################################
#
# WHAT THIS SCRIPT DOES
#   1. Fits the final models to ALL the observer data, for both frameworks
#      (Delta-gamma = main model, Tweedie = sensitivity) and both taxa.
#   2. Saves model summaries and basis-size checks (k-index) for the Methods/SM.
#   3. Model selection for the delta-gamma components (Table S5):
#        - % deviance explained by each covariate on its own
#        - delta-AIC when each covariate is dropped from the full model
#
# The catch ESTIMATES do not come from these single fits -- they come from the
# bootstrap (04). These fits are for describing the model and its terms.
#
# OUTPUT
#   OUTPUTS/01_models/main_fits.rds             the fitted models
#   OUTPUTS/01_models/model_summaries.txt       summary() of every model
#   OUTPUTS/01_models/k_check.csv               basis-size check for each smooth
#   OUTPUTS/01_models/model_selection.csv       raw numbers for Table S5
################################################################################

source("R/00_config.R")
source("R/00_functions.R")

prep <- readRDS(file.path(dirs$data, "prepared_data.rds"))
model_vessel <- prep$model_vessel

say("Model formula used throughout")
message("  CPUE ~ ", formula_rhs)


#### 1. Main fits ##############################################################
say("1. Fitting the main models")

# One entry per framework x taxon, e.g. main_fits[["Delta-gamma"]][["Sharks"]]
main_fits <- list()
for (fw in frameworks) {
  for (tx in names(taxa)) {
    message("  ", fw, " - ", tx)
    main_fits[[fw]][[tx]] <- fit_framework(fw, taxa[[tx]], model_vessel)
  }
}
saveRDS(main_fits, file.path(dirs$models, "main_fits.rds"))


#### 2. Summaries and basis-size checks ########################################
say("2. Model summaries and k-index checks")

# Flattens main_fits into a named list of single models, e.g. "Delta-gamma - Sharks - gamma"
components <- list()
for (fw in names(main_fits)) for (tx in names(main_fits[[fw]])) {
  fit <- main_fits[[fw]][[tx]]
  for (part in setdiff(names(fit), "framework")) {
    components[[paste(fw, tx, part, sep = " - ")]] <- fit[[part]]
  }
}

# Full summary() of every model in one text file
summary_file <- file.path(dirs$models, "model_summaries.txt")
sink(summary_file)
cat("Model formula: CPUE ~", formula_rhs, "\n\n")
for (nm in names(components)) {
  cat("\n\n################", nm, "################\n")
  print(summary(components[[nm]]))
  cat("AIC:", AIC(components[[nm]]), "\n")
}
sink()
message("  saved: ", summary_file)

# Basis-size check (the table part of gam.check). Warning sign for a smooth:
# edf close to k' AND k-index well below 1 AND a small p-value -> increase k.
# (The p-values come from a randomisation test, so they vary slightly between runs.)
set.seed(seed)
k_check_table <- imap_dfr(components, function(mod, nm) {
  kc <- k.check(mod)
  tibble(model   = nm,
         term    = rownames(kc),
         k_max   = kc[, "k'"],
         edf     = round(kc[, "edf"], 1),
         k_index = round(kc[, "k-index"], 2),
         p_value = round(kc[, "p-value"], 3))
})
save_csv(k_check_table, dirs$models, "k_check.csv")
print(k_check_table |> filter(grepl("start_lat", term)))


#### 3. Model selection for the delta-gamma components (Table S5) #############
say("3. Model selection (Table S5)")
#
# These fits use gam() with method = "ML" rather than bam() with fREML:
#   - AIC should only be compared between models with different FIXED effects
#     (year, month, depth) when they are fitted by maximum likelihood (ML), not
#     REML; REML likelihoods are not comparable across fixed-effect structures.
#   - gam() also handles the single-covariate models that have no smooth term.
# The final models (section 1) keep bam() + fREML, which is the better choice
# for estimating the smooths themselves.

fit_ms <- function(response, rhs, data, family) {
  gam(as.formula(paste(response, "~", rhs)), family = family,
      method = "ML", select = TRUE, data = data)
}
dev_expl <- function(m) (m$null.deviance - m$deviance) / m$null.deviance * 100

ms_setups <- list()
for (tx in names(taxa)) {
  resp <- taxa[[tx]]
  ms_setups[[length(ms_setups) + 1]] <- list(taxon = tx, component = "binomial",
    response = paste0(resp, "_binary"), family = binomial(link = "logit"),
    data = model_vessel)
  ms_setups[[length(ms_setups) + 1]] <- list(taxon = tx, component = "gamma",
    response = resp, family = Gamma(link = "log"),
    data = model_vessel[model_vessel[[paste0(resp, "_binary")]] > 0, ])
}

model_selection <- map_dfr(ms_setups, function(s) {
  message("  ", s$taxon, " - ", s$component)
  full     <- fit_ms(s$response, paste(model_terms, collapse = " + "), s$data, s$family)
  full_aic <- AIC(full)

  map_dfr(names(model_terms), function(term) {
    single  <- fit_ms(s$response, model_terms[[term]], s$data, s$family)
    dropped <- fit_ms(s$response, paste(model_terms[names(model_terms) != term], collapse = " + "),
                      s$data, s$family)
    tibble(taxon     = s$taxon,
           component = s$component,
           term      = term,
           dev_expl_single_pct = round(dev_expl(single), 1),   # this covariate on its own
           delta_AIC_dropped   = round(AIC(dropped) - full_aic, 1),  # > 0: dropping it makes the model worse
           dev_expl_full_pct   = round(dev_expl(full), 1))
  })
})
save_csv(model_selection, dirs$models, "model_selection.csv")
print(model_selection)
