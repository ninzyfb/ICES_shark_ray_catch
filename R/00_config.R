################################################################################
#### 00_config.R -- settings shared by every script                          ####
################################################################################
#
# Every setting you might want to change lives in THIS file. All the other
# scripts start by sourcing it, so a change here (e.g. the model formula or the
# number of bootstrap replicates) carries through the whole analysis.
#
# Run every script with THIS repository (ICES_catch_paper) as the working
# directory (open ICES_catch_paper.Rproj).
#
# Paper: Estimation of total shark and ray catch in South Africa's hake trawl
#        fishery from comparing logbook and observer catch records
#        (ICES Journal of Marine Science, ICES-2026-436)
################################################################################


#### 1. Packages ##############################################################
pkgs <- c(
  "mgcv",                      # GAMs: bam(), smooths, random effects
  "dplyr", "tidyr", "purrr",   # data handling
  "readr", "tibble",           # reading/writing csv, tidy tables
  "ggplot2",                   # figures
  "future", "furrr",           # running the bootstrap in parallel
  "sf", "terra",               # spatial data (footprint, planning-unit grid)
  "flextable", "officer"       # formatted Word tables for the paper
)
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) {
  stop("Please install these packages first: ", paste(missing_pkgs, collapse = ", "))
}
invisible(lapply(pkgs, library, character.only = TRUE))


#### 2. Where the INPUT data live ##############################################
# The data are confidential and are NOT part of this repository (see README).
# Every script expects this layout on your computer:
#
#   <data folder>/                 <- set `data_dir` to this folder
#     RAWDATA/Raw_trawldataset_tables/
#       Commercial_tables/         raw logbook tables (drags.csv, landings.csv, ...)
#       Observer_tables/           raw observer tables (Trawl_Trawl.csv, ...)
#     reference_data/              shapefiles, rasters and look-up tables
#     OUTPUTS/                     everything the scripts write (made automatically)
#     ICES_catch_paper/            <- this repository
#
# By default the repository sits inside the data folder, so data_dir = "..".
data_dir <- ".."

raw_dir            <- file.path(data_dir, "RAWDATA", "Raw_trawldataset_tables")
commercial_raw_dir <- file.path(raw_dir, "Commercial_tables")
observer_raw_dir   <- file.path(raw_dir, "Observer_tables")
reference_dir      <- file.path(data_dir, "reference_data")

# File names of the inputs that do not come from an earlier script
input_files <- list(
  # raw logbook tables (Commercial_tables/)
  drags              = "drags.csv",                          # logbook drags
  drag_catches       = "drag_catches_species.csv",           # catch per drag and species
  drags_no_effort    = "drag_no_effort_species.csv",         # catch reported at trip level only
  landings           = "landings.csv",                       # logbook landings (vessel numbers)
  landing_catches    = "landing_catches_species.csv",        # catch per landing and species
  species_codes      = "species_codes.csv",                  # logbook species codes
  door_width         = "2024-06-10 door width of commercial vessels.xlsx",
  # raw observer tables (Observer_tables/)
  obs_trawl          = "Trawl_Trawl.csv",                    # observed drags
  obs_species        = "Trawl_Spec_Comp.csv",                # unsorted + small discard samples
  obs_large_bycatch  = "Trawl_Large_Bycatch.csv",            # large discard sample
  obs_length_freq    = "Trawl_LF.csv",                       # length frequencies (small discards)
  obs_gear           = "Trawl_gear.csv",                     # gear (mesh size)
  obs_vessels        = "Vessel_Trip.csv",                    # observer trips and vessel names
  obs_species_codes  = "zref_Species.csv",                   # observer species codes
  # reference data (reference_data/)
  commercial_grid    = "Trawl_Comm_Grid_ZA.shp",             # 20 x 20 nm commercial grid
  inshore_ringfence  = "inshore_ringfence_v2.shp",           # trawl footprint, inshore
  offshore_ringfence = "offshore_ringfence_v2.shp",          # trawl footprint, offshore
  pu_template        = "template_10km.tif",                  # 10 km planning-unit raster
  mpas               = "SAMPAZ_OR_2021_Q3.shp",              # marine protected areas
  length_weight      = "Length-weight_sharks.xlsx",          # length-weight parameters
  species_master     = "data_summary_master.xlsx",           # species list: order, IUCN status
  eez                = "saeez.shp",                          # South African EEZ (for maps)
  manual_vessel_matches   = "manual_vessel_matches.csv",       # two vessels matched by hand (private)
  manual_fixes_commercial = "manual_fixes_commercial.R",       # record-level logbook fixes (private)
  manual_fixes_observer   = "manual_fixes_observer.R"          # record-level observer fixes (private)
)

# Finds a file by name in `folder` (and its sub-folders). Stops with a clear
# message if it is missing, and if more than one file matches.
find_file <- function(name, folder) {
  hits <- list.files(folder, pattern = paste0("^", gsub("([.()+])", "\\\\\\1", name), "$"),
                     recursive = TRUE, full.names = TRUE)
  if (length(hits) == 0) stop("Input file not found: ", name, " (searched in ", folder, ")")
  if (length(hits) > 1) stop("Several files called '", name, "' in ", folder, ":\n  ",
                             paste(hits, collapse = "\n  "))
  hits
}


#### 3. Where the OUTPUTS go ###################################################
# Everything the scripts write goes into ONE folder, OUTPUTS/, inside the data
# folder -- never into this repository, so no data can end up on GitHub.
#
#   OUTPUTS/
#     1_cleaning/           cleaned logbook and observer data (R/1_cleaning)
#       qgis/               depth and grid cell per drag, made in QGIS (see README)
#     2_data_prep/          observer catch estimates, nominal CPUE, modelling data
#     00_data/              prepared data for the models (R/3_models/01)
#     01_models/            main model fits + model selection (02)
#     02_cross_validation/  trip-blocked CV results and bias tables (03)
#     03_bootstrap/         bootstrap replicate outputs + summaries (04, 05)
#     diagnostics/          checks to look at, and numbers to quote in the Methods
#     paper_tables/         FINAL tables for the paper and supplementary material
#     paper_figures/        FINAL figures for the paper and supplementary material
out_root <- file.path(data_dir, "OUTPUTS")
dirs <- list(
  cleaning = file.path(out_root, "1_cleaning"),
  qgis     = file.path(out_root, "1_cleaning", "qgis"),
  prep     = file.path(out_root, "2_data_prep"),
  data     = file.path(out_root, "00_data"),
  models   = file.path(out_root, "01_models"),
  cv       = file.path(out_root, "02_cross_validation"),
  boot     = file.path(out_root, "03_bootstrap"),
  diag     = file.path(out_root, "diagnostics"),
  tables   = file.path(out_root, "paper_tables"),
  figures  = file.path(out_root, "paper_figures")
)
invisible(lapply(dirs, dir.create, recursive = TRUE, showWarnings = FALSE))

# Shortcuts for reading inputs
raw_commercial <- function(name) find_file(input_files[[name]], commercial_raw_dir)
raw_observer   <- function(name) find_file(input_files[[name]], observer_raw_dir)
reference      <- function(name) find_file(input_files[[name]], reference_dir)


#### 4. Study design ###########################################################
# First year modelled in each sector (observer shark/ray sampling with vessel
# identity starts in 2014 offshore and 2018 inshore), and last logbook year.
first_year <- c(offshore_trawl = 2014, inshore_trawl = 2018)
last_logbook_year <- 2022

# Labels used in tables and figures
sector_labels <- c(inshore_trawl = "Inshore", offshore_trawl = "Offshore")

# The two taxa modelled: name used in tables -> column name of CPUE in the data
taxa <- c("Sharks" = "SHRK", "Skates and rays" = "RAJIDE")

# Logbook species codes that make up each taxon. Soupfin (SFSH), smoothhound
# (HNSH) and dogfish (DGSH) are merged into sharks (SHRK).
logbook_codes <- list(
  "Sharks"          = c("SHRK", "SFSH", "HNSH", "DGSH"),
  "Skates and rays" = c("RAJIDE")
)

# The two modelling frameworks. Delta-gamma is the main model in the paper;
# Tweedie is kept as a sensitivity analysis (Supplementary material).
frameworks <- c("Delta-gamma", "Tweedie")
main_framework <- "Delta-gamma"


#### 5. Model formula ##########################################################
# The SAME right-hand side is used for every model: main fits, every CV fold
# and every bootstrap replicate.
#
#   year_f      year (factor)
#   month_f     month (factor)
#   depth_calc  depth bin (factor)
#   s(lat, lon) bivariate thin-plate regression spline for space
#   s(Vessel_Name, bs = "re")  vessel random effect
#
# CHANGE FROM THE PREVIOUS VERSION: the spatial term was ti(lat, lon), which
# fits only the lat x lon INTERACTION and leaves out the separate lat and lon
# effects (see ?mgcv::te). It is now a single thin-plate smooth s(lat, lon),
# which had the lowest AIC for all six models (model-selection test).
#
# spatial_k: number of basis functions for the spatial smooth.
#   NA = mgcv default (k = 30 for a 2-D thin-plate spline).
#   Set to 50 if the k = 50 test showed a clearly better fit.
spatial_k <- NA

spatial_term <- if (is.na(spatial_k)) {
  's(start_latitude, start_longitude, bs = "tp")'
} else {
  sprintf('s(start_latitude, start_longitude, bs = "tp", k = %d)', spatial_k)
}

formula_rhs <- paste(
  "year_f + month_f + depth_calc +", spatial_term, '+ s(Vessel_Name, bs = "re")'
)

# The individual terms, named -- used for the model-selection table (Table SM6)
model_terms <- c(
  year   = "year_f",
  month  = "month_f",
  depth  = "depth_calc",
  space  = spatial_term,
  vessel = 's(Vessel_Name, bs = "re")'
)


#### 6. Cross-validation and bootstrap #########################################
seed     <- 123     # random seed for the CV fold assignment
k_folds  <- 10      # number of CV folds (whole TRIPS are assigned to folds)
n_boot   <- 1000    # number of bootstrap replicates
boot_batch_size <- 100   # replicates saved to disk per batch (lets a long run resume)

# The gamma part of the delta-gamma model is refitted with discrete = FALSE in
# the bootstrap: the discrete algorithm did not converge on some of the small,
# resampled positive-only data sets.
gamma_discrete_boot <- FALSE

# Save per-grid-cell catch for each bootstrap replicate (needed for the maps).
# This file is large, so by default it is only kept for the main framework.
save_grid_for <- c("Delta-gamma")

# Cores for the bootstrap (leaves 3 free for other work)
n_cores <- max(1, parallel::detectCores() - 3)


#### 7. Small helpers used everywhere ##########################################
# Prints a clearly visible heading in the console
say <- function(...) message("\n==== ", ..., " ====")

# Writes a csv into one of the output folders and reports where it went
save_csv <- function(x, folder, name) {
  path <- file.path(folder, name)
  readr::write_csv(x, path)
  message("  saved: ", path)
  invisible(path)
}
