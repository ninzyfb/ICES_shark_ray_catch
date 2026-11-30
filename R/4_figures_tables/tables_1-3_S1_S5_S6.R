################################################################################
#### Tables 1-3, S1, S5 and S6 -- tables built from the model outputs           ####
################################################################################
#
# WHAT THIS SCRIPT DOES
#   Builds the tables from the saved outputs of R/3_models. It does NOT refit
#   anything, so it runs in seconds.
#
#   Main text
#     Table 1   Fishery-wide average annual retained and estimated catch, 2018-2022
#     Table 2   Sharks: retained vs Delta-gamma estimates per year, annual bias,
#               bias-corrected estimates
#     Table 3   Skates and rays: same layout
#   Supplementary material
#     Table S1  Logbook hauls removed by data cleaning
#     Table S5  Model selection for the Delta-gamma components
#     Table S6  Pooled bias and correction factors (both models)
#   Not in the paper (Tweedie sensitivity analysis, kept for reference)
#     Sharks / skates and rays: Tweedie and Delta-gamma estimates side by side
#
# THE BIAS CORRECTION IN TABLES 2-3
#   Each year shows its OWN relative bias from the cross-validation, but the
#   corrected estimate uses the POOLED correction factor for that taxon and
#   sector (Table S6) in every year. Annual bias values -- especially inshore --
#   are based on very few test drags and are unstable (e.g. -100% when no sharks
#   happened to be in that year's test drags), so they are shown but not used.
#
# OUTPUT (OUTPUTS/paper_tables/)
#   paper_tables.docx   all tables, formatted, with draft captions
#   Table_*.csv         the same tables as csv
#   key_numbers.txt     headline numbers for the abstract, Results and Discussion
################################################################################

source("R/00_config.R")
source("R/00_functions.R")


#### 1. Read the saved outputs #################################################
prep              <- readRDS(file.path(dirs$data, "prepared_data.rds"))
landings          <- prep$landings
cleaning_loss     <- prep$cleaning_loss
bias_by_year      <- read_csv(file.path(dirs$cv,     "bias_by_year.csv"),            show_col_types = FALSE)
bias_pooled       <- read_csv(file.path(dirs$cv,     "bias_pooled.csv"),             show_col_types = FALSE)
annual_estimates  <- read_csv(file.path(dirs$boot,   "annual_estimates.csv"),        show_col_types = FALSE)
average_estimates <- read_csv(file.path(dirs$boot,   "average_estimates.csv"),       show_col_types = FALSE)
fishery_total     <- read_csv(file.path(dirs$boot,   "fishery_total_2018_2022.csv"), show_col_types = FALSE)
model_selection   <- read_csv(file.path(dirs$models, "model_selection.csv"),         show_col_types = FALSE)

table_years <- min(first_year):last_logbook_year
sectors     <- names(sector_labels)
fw_short    <- c("Delta-gamma" = "DG", "Tweedie" = "Twe")

# Years with modelled estimates in a sector (used for the retained-catch average)
modelled_years <- function(sector) first_year[[sector]]:last_logbook_year


#### 2. Catch tables (Tables 2-3 and the Tweedie comparison) ##################################
# One function builds both versions:
#   fws = "Delta-gamma"               -> main-text table
#   fws = c("Tweedie", "Delta-gamma") -> SM sensitivity table

build_catch_table <- function(tx, fws) {

  # -- one row per year --
  yearly <- expand_grid(year = table_years, fishery_depthtarget = sectors) |>
    left_join(landings |> filter(taxon == tx), by = c("year", "fishery_depthtarget")) |>
    mutate(key = paste(fishery_depthtarget, "Retained"), value = fmt_num(retained_t)) |>
    select(year, key, value)

  for (fw in fws) {
    est <- annual_estimates |>
      filter(taxon == tx, framework == fw) |>
      left_join(bias_by_year |> filter(taxon == tx, framework == fw) |>
                  select(fishery_depthtarget, year, relative_bias_pct),
                by = c("fishery_depthtarget", "year"))
    yearly <- bind_rows(
      yearly,
      est |> transmute(year, key = paste(fishery_depthtarget, fw, "Estimate"),  value = fmt_ci(mean, lower, upper)),
      est |> transmute(year, key = paste(fishery_depthtarget, fw, "Bias"),      value = fmt_num(relative_bias_pct, 1)),
      est |> transmute(year, key = paste(fishery_depthtarget, fw, "Corrected"), value = fmt_num(corrected_mean))
    )
  }
  yearly <- yearly |> mutate(row = as.character(year)) |> select(row, key, value)

  # -- the "Average" row --
  avg_retained <- map_dfr(sectors, function(s) {
    landings |>
      filter(taxon == tx, fishery_depthtarget == s, year %in% modelled_years(s)) |>
      summarise(value = fmt_num(mean(retained_t))) |>
      mutate(key = paste(s, "Retained"))
  })
  avg_rows <- list(avg_retained)
  for (fw in fws) {
    avg <- average_estimates |>
      filter(taxon == tx, framework == fw) |>
      left_join(bias_pooled |> filter(taxon == tx, framework == fw) |>
                  select(fishery_depthtarget, relative_bias_pct),
                by = "fishery_depthtarget")
    avg_rows <- c(avg_rows, list(
      avg |> transmute(key = paste(fishery_depthtarget, fw, "Estimate"),  value = fmt_ci(mean, lower, upper)),
      avg |> transmute(key = paste(fishery_depthtarget, fw, "Bias"),      value = fmt_num(relative_bias_pct, 1)),
      avg |> transmute(key = paste(fishery_depthtarget, fw, "Corrected"),
                       value = fmt_ci(corrected_mean, corrected_lower, corrected_upper))
    ))
  }
  average <- bind_rows(avg_rows) |> mutate(row = "Average")

  # -- wide layout: Year | Inshore columns | Offshore columns --
  per_sector <- c("Retained", as.vector(t(outer(fws, c("Estimate", "Bias", "Corrected"), paste))))
  col_order  <- c("row", as.vector(t(outer(sectors, per_sector, paste))))

  wide <- bind_rows(yearly, average) |>
    pivot_wider(names_from = key, values_from = value) |>
    mutate(across(everything(), ~ ifelse(is.na(.x), "", .x)))
  for (cc in setdiff(col_order, names(wide))) wide[[cc]] <- ""   # e.g. no inshore estimates before 2018
  wide <- wide[, col_order]

  # Column labels (with the model named only when more than one model is shown)
  lab <- function(fw, what) {
    m <- if (length(fws) > 1) paste0(", ", fw_short[[fw]]) else ""
    switch(what,
           Estimate  = paste0("Estimate", m, " (95% CI)"),
           Bias      = paste0("Rel. bias", m, " (%)"),
           Corrected = paste0("Corrected", m))
  }
  labels <- c(row = "Year")
  for (s in sectors) {
    labels[paste(s, "Retained")] <- "Retained"
    for (fw in fws) for (w in c("Estimate", "Bias", "Corrected")) {
      labels[paste(s, fw, w)] <- lab(fw, w)
    }
  }

  list(data = wide, labels = labels[col_order], n_per_sector = length(per_sector))
}

tables <- list(
  T1   = build_catch_table("Sharks",          main_framework),
  T2   = build_catch_table("Skates and rays", main_framework),
  SM7  = build_catch_table("Sharks",          c("Tweedie", "Delta-gamma")),
  SM8  = build_catch_table("Skates and rays", c("Tweedie", "Delta-gamma"))
)


#### 3. Supplementary tables ###################################################

# Table S1 -- logbook drags removed by cleaning
sm1 <- cleaning_loss |>
  transmute(Year = as.character(year),
            Sector = sector_labels[fishery_depthtarget],
            `Original drags` = fmt_num(original_drags),
            `Retained drags` = fmt_num(retained_drags),
            `% removed` = fmt_num(pct_removed))

# Table S6 -- pooled bias and correction factors
sm3 <- bias_pooled |>
  arrange(match(framework, frameworks), taxon, fishery_depthtarget) |>
  transmute(Model  = framework,
            Taxon  = taxon,
            Sector = sector_labels[fishery_depthtarget],
            `ME (kg/h)`             = fmt_num(ME, 2),
            `Mean predicted (kg/h)` = fmt_num(mean_predicted, 2),
            `Relative bias (%)`     = fmt_num(relative_bias_pct, 2),
            `Correction factor`     = fmt_num(correction_factor, 2),
            `RMSE (kg/h)`           = fmt_num(RMSE, 2),
            `Drags` = fmt_num(n_drags), `Trips` = fmt_num(n_trips), `Vessels` = fmt_num(n_vessels))

# Table S5 -- model selection (delta-gamma components)
term_labels <- c(year = "Year", month = "Month", depth = "Depth bin",
                 space = "Space (lat, lon)", vessel = "Vessel (random effect)")
sm6 <- model_selection |>
  transmute(Taxon = taxon,
            Component = ifelse(component == "binomial", "Binomial (presence)", "Gamma (positive catch)"),
            Term = term_labels[term],
            `Deviance explained, term alone (%)` = fmt_num(dev_expl_single_pct, 1),
            `Delta AIC when term dropped`             = fmt_num(delta_AIC_dropped, 1),
            `Deviance explained, full model (%)` = fmt_num(dev_expl_full_pct, 1))

# Fishery-wide totals 2018-2022, with retained catch for the same years
retained_total <- landings |>
  filter(year %in% max(first_year):last_logbook_year, fishery_depthtarget %in% sectors)
retained_by_taxon <- retained_total |>
  group_by(taxon, year) |> summarise(t = sum(retained_t), .groups = "drop") |>
  group_by(taxon) |> summarise(retained = mean(t))
retained_all <- retained_total |>
  group_by(year) |> summarise(t = sum(retained_t)) |> summarise(retained = mean(t)) |>
  mutate(taxon = "Sharks, skates and rays")

totals <- fishery_total |>
  filter(framework == main_framework) |>
  left_join(bind_rows(retained_by_taxon, retained_all), by = "taxon") |>
  mutate(order = match(taxon, c("Sharks", "Skates and rays", "Sharks, skates and rays"))) |>
  arrange(order) |>
  transmute(Taxon = taxon,
            `Retained (mt/yr)`              = fmt_num(retained),
            `Estimated total catch (95% CI)` = fmt_ci(mean, lower, upper),
            `Bias-corrected (95% CI)`        = fmt_ci(corrected_mean, corrected_lower, corrected_upper),
            `Retained as % of estimate`      = fmt_num(retained / mean * 100))


#### 4. Draft captions #########################################################
catch_caption <- function(num, taxon_text, sm = FALSE) {
  models <- if (sm) {
    "from the Tweedie (Twe) and Delta-gamma (DG) models"
  } else {
    "from the Delta-gamma model"
  }
  paste0(
    "Table ", num, ". ", taxon_text, " retained catch (logbooks) and estimated total catch ", models,
    " (metric tonnes, mt) in the inshore and offshore sectors of the South African hake trawl fishery. ",
    "Numbers in brackets are the 2.5% and 97.5% percentiles of 1,000 vessel-block bootstrap replicates. ",
    "Rel. bias is the annual relative bias from trip-blocked 10-fold cross-validation (mean error as a ",
    "percentage of mean predicted CPUE); annual inshore values are based on few test drags and are unstable. ",
    "Corrected estimates apply the pooled correction factor for each sector (Table S6) to every year; ",
    "the annual bias values are shown for information only. Averages cover 2014-2022 offshore and ",
    "2018-2022 inshore; the retained average uses the same years. The average CI is calculated from ",
    "the average of each bootstrap replicate."
  )
}
captions <- list(
  T1  = catch_caption("2", "Shark"),
  T2  = catch_caption("3", "Skate and ray"),
  SM7 = catch_caption("(not in paper)", "Shark", sm = TRUE),
  SM8 = catch_caption("(not in paper)", "Skate and ray", sm = TRUE),
  SM1 = paste("Table S1. Number of logbook drags per year in the inshore and offshore sectors of the",
              "South African hake trawl fishery before and after data cleaning, and the percentage removed."),
  SM3 = paste("Table S6. Pooled bias from trip-blocked 10-fold cross-validation for the Delta-gamma and",
              "Tweedie models. ME: mean error (observed - predicted CPUE); relative bias: ME / mean predicted",
              "CPUE x 100; correction factor: 1 + relative bias / 100, applied to catch estimates; RMSE: root",
              "mean squared error. Drags, trips and vessels: sample sizes of the test data."),
  SM6 = paste("Table S5. Model selection for the binomial (presence/absence) and gamma (positive catch)",
              "components of the Delta-gamma model, fitted by maximum likelihood. Deviance explained by each",
              "term on its own, and the change in AIC when the term is dropped from the full model",
              "(positive values: the model without the term is worse)."),
  TOT = paste("Table 1. Fishery-wide average annual retained and estimated total catch (mt per year), 2018-2022,",
              "the period with estimates for both sectors (Delta-gamma model).")
)


#### 5. Save csv files #########################################################
say("Saving tables")

csv_out <- function(tb, name) {
  d <- tb$data
  names(d) <- make.unique(trimws(paste(c("", rep(sector_labels, each = tb$n_per_sector)), tb$labels)))
  save_csv(d, dirs$tables, name)
}
csv_out(tables$T1,  "Table_2_sharks.csv")
csv_out(tables$T2,  "Table_3_skates_rays.csv")
csv_out(tables$SM7, "extra_sharks_Tweedie_vs_DG.csv")
csv_out(tables$SM8, "extra_skates_rays_Tweedie_vs_DG.csv")
save_csv(sm1,    dirs$tables, "Table_S1_cleaning_loss.csv")
save_csv(sm3,    dirs$tables, "Table_S6_pooled_bias.csv")
save_csv(sm6,    dirs$tables, "Table_S5_model_selection.csv")
save_csv(totals, dirs$tables, "Table_1_fishery_totals_2018_2022.csv")


#### 6. Word document with all tables ##########################################
style_ft <- function(ft) {
  ft |>
    fontsize(size = 8, part = "all") |>
    font(fontname = "Arial", part = "all") |>
    bold(part = "header") |>
    align(align = "center", part = "all") |>
    align(j = 1, align = "left", part = "all") |>
    border_outer(border = officer::fp_border(width = 1)) |>
    border_inner(border = officer::fp_border(width = 0.5, color = "grey60")) |>
    autofit()
}

catch_ft <- function(tb) {
  ft <- flextable(tb$data) |>
    set_header_labels(values = as.list(tb$labels)) |>
    add_header_row(values = c("", sector_labels), colwidths = c(1, tb$n_per_sector, tb$n_per_sector))
  ft <- style_ft(ft)
  bold(ft, i = nrow(tb$data), part = "body") |>
    bg(i = nrow(tb$data), bg = "#FFF5D6", part = "body")
}

doc <- read_docx() |>
  body_set_default_section(prop_section(page_size = page_size(orient = "landscape")))

add_table <- function(doc, caption, ft) {
  doc |>
    body_add_par(caption, style = "Normal") |>
    body_add_flextable(ft) |>
    body_add_break()
}

doc <- doc |>
  add_table(captions$TOT, style_ft(flextable(totals))) |>
  add_table(captions$T1,  catch_ft(tables$T1)) |>
  add_table(captions$T2,  catch_ft(tables$T2)) |>
  add_table(captions$SM1, style_ft(flextable(sm1))) |>
  add_table(captions$SM6, style_ft(flextable(sm6))) |>
  add_table(captions$SM3, style_ft(flextable(sm3))) |>
  add_table(captions$SM7, catch_ft(tables$SM7)) |>
  add_table(captions$SM8, catch_ft(tables$SM8))

docx_path <- file.path(dirs$tables, "paper_tables.docx")
print(doc, target = docx_path)
message("  saved: ", docx_path)


#### 7. Key numbers for the text ###############################################
# A plain-text list of the numbers quoted in the abstract, Results and
# Discussion, so they can be checked against the manuscript in one place.
dg_avg <- average_estimates |> filter(framework == main_framework)
dg_tot <- fishery_total     |> filter(framework == main_framework)
dg_cf  <- bias_pooled       |> filter(framework == main_framework)

lines <- c(
  paste("KEY NUMBERS -- generated", Sys.Date()),
  paste("Model formula: CPUE ~", formula_rhs),
  "",
  "Average annual catch, Delta-gamma (mt/yr): estimate (95% CI) -> bias-corrected",
  sprintf("  %-16s %-9s %s (%s-%s) -> %s   [correction factor %.2f, relative bias %.1f%%]",
          dg_avg$taxon, sector_labels[dg_avg$fishery_depthtarget],
          round(dg_avg$mean), round(dg_avg$lower), round(dg_avg$upper), round(dg_avg$corrected_mean),
          dg_cf$correction_factor[match(paste(dg_avg$taxon, dg_avg$fishery_depthtarget),
                                        paste(dg_cf$taxon, dg_cf$fishery_depthtarget))],
          dg_cf$relative_bias_pct[match(paste(dg_avg$taxon, dg_avg$fishery_depthtarget),
                                        paste(dg_cf$taxon, dg_cf$fishery_depthtarget))]),
  "",
  "Average annual RETAINED catch over the same years (mt/yr)",
  map_chr(seq_len(nrow(dg_avg)), function(i) {
    s <- dg_avg$fishery_depthtarget[i]; tx <- dg_avg$taxon[i]
    r <- landings |> filter(taxon == tx, fishery_depthtarget == s, year %in% modelled_years(s)) |>
      pull(retained_t) |> mean()
    sprintf("  %-16s %-9s %.0f", tx, sector_labels[[s]], r)
  }),
  "",
  "Fishery-wide, 2018-2022 (mt/yr): estimate (95% CI) | corrected | retained | retained as % of estimate",
  sprintf("  %-24s %s | %s | %s | %s%%", totals$Taxon, totals$`Estimated total catch (95% CI)`,
          totals$`Bias-corrected (95% CI)`, totals$`Retained (mt/yr)`, totals$`Retained as % of estimate`),
  "",
  "Bootstrap replicates used (per framework x taxon): see OUTPUTS/diagnostics/05_bootstrap_replicates.csv"
)
writeLines(lines, file.path(dirs$tables, "key_numbers.txt"))
cat(lines, sep = "\n")
