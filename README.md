# Total shark and ray catch in South Africa's hake trawl fishery

R code for:

> Faure-Beaulieu N, Dulvy NK, Horton M, Lombard AT. *Estimation of total shark and ray catch in South Africa's hake trawl fishery from comparing logbook and observer catch records.* ICES Journal of Marine Science (ICES-2026-436).

The code runs the whole analysis, from the raw logbook and observer tables to every figure and table in the paper and supplementary material.

## Data

The data are **not** included. Logbook data are available from South Africa's Department of Forestry, Fisheries and the Environment (DFFE) via the Promotion of Access to Information Act (PAIA). Access to observer data is restricted and may be requested from CapMarine (Pty) Ltd.

The scripts expect this folder layout:

```
<data folder>/
  RAWDATA/Raw_trawldataset_tables/
    Commercial_tables/     logbook tables: drags.csv, drag_catches_species.csv,
                           drag_no_effort_species.csv, landings.csv,
                           landing_catches_species.csv, species_codes.csv, ...
    Observer_tables/       observer tables: Trawl_Trawl.csv, Trawl_Spec_Comp.csv,
                           Trawl_Large_Bycatch.csv, Trawl_LF.csv, Trawl_gear.csv,
                           Vessel_Trip.csv, zref_Species.csv
  reference_data/          shapefiles, rasters and look-up tables (see R/00_config.R)
  OUTPUTS/                 created by the scripts
  ICES_catch_paper/        <- this repository
```

All file names and paths are set in one place, `R/00_config.R` (section 2). Every output is written to `OUTPUTS/` in the data folder, never into this repository.

## How to run

1. Put this repository inside the data folder (or change `data_dir` in `R/00_config.R`).
2. Open `ICES_catch_paper.Rproj` in RStudio, so the repository is the working directory.
3. Run `run_all.R`, or run the scripts one at a time in the order below.

Each script saves its results, so later steps can be rerun without repeating earlier ones. The bootstrap (`R/3_models/04_bootstrap.R`) takes many hours. It saves batches as it goes and picks up where it stopped.

## The scripts

**Shared**

| Script | What it does |
|---|---|
| `R/00_config.R` | All settings: paths, years, model formula, number of folds and bootstrap replicates. Sourced by every script. |
| `R/00_functions.R` | Functions for fitting, predicting and summarising the models. |
| `R/00_plot_theme.R` | ggplot2 theme used by the descriptive figures. |
| `R/00_map_features.R` | Map layers (EEZ, provinces, MPAs, coastal cities) for the map figures. |

**1. Cleaning** (raw tables → cleaned data, `OUTPUTS/1_cleaning/`)

| Script | What it does |
|---|---|
| `01_commercial_cleaning_part1.R` | Cleans logbook drags; exports drag lines for the QGIS step; adds depth and grid cell. |
| `02_commercial_cleaning_part2.R` | Adds catches, species codes and vessel door widths. |
| `03_observer_cleaning_part1.R` | Cleans observed drags; exports drag lines for the QGIS step; adds species samples, large bycatch and gear. |
| `04_observer_cleaning_part2.R` | Filters observed drags, combines the sampling strategies, adds vessel names. |
| `05_assign_sector.R` | Assigns every drag to the inshore or offshore sector (west of 20°E or deeper than 110 m = offshore). |
| `06_large_bycatch_weights.R` | Estimates weights of large-discard specimens from length-weight relationships. |
| `07_vessel_matching.R` | Links logbook vessel numbers to observer vessel names. |

**QGIS step.** Scripts 01 and 03 export the drag lines as shapefiles. In QGIS (3.22), GEBCO depth and the commercial grid cell were sampled at points along each drag line. The point tables were then read back in to give the mean depth and the main grid cell for each drag. This step was done by hand and is not scripted. Its outputs belong in `OUTPUTS/1_cleaning/qgis/`.

**2. Data preparation** (`OUTPUTS/2_data_prep/`)

| Script | What it does |
|---|---|
| `01_observer_extrapolation.R` | Raises observer unsorted-sample weights to whole-haul catch. |
| `02_nominal_cpue.R` | Nominal CPUE (kg h⁻¹) per drag for logbook and observer records. |
| `03_modelling_data.R` | Builds the modelling data: observer drags with vessel identity and covariates. Removes hauls in which only sharks and rays were recorded. |

**3. Models**

| Script | What it does |
|---|---|
| `01_data_prep.R` | Observer data for fitting, logbook data for prediction, retained landings, data checks. |
| `02_fit_models.R` | Final model fits, summaries, basis-size checks, model selection. |
| `03_cross_validation.R` | Trip-blocked 10-fold cross-validation: annual and pooled bias, correction factors. |
| `04_bootstrap.R` | 1,000 vessel-block bootstrap replicates per model, projected onto the logbooks. |
| `05_summarise_bootstrap.R` | Annual and average catch with 95% CIs, bias-corrected estimates, fishery totals, grid-cell summaries. |

Each taxon (sharks; skates and rays) is modelled with a Delta-gamma model (main) and a Tweedie model (sensitivity analysis), fitted with `mgcv::bam()`:

```
CPUE ~ year + month + depth bin + s(latitude, longitude, bs = "tp") + s(vessel, bs = "re")
```

**4. Figures and tables** (`OUTPUTS/paper_figures/`, `OUTPUTS/paper_tables/`)

| Paper item | Script |
|---|---|
| Figure 1 | `figure_1_map.R` |
| Figure 2 | Diagram, no code |
| Figure 3 | Drawn from `OUTPUTS/paper_tables/Figure_3_order_frequency.csv`, made by `table_S3_species_figure_3.R` |
| Figure 4 | `figure_4_retained_catch.R` |
| Figures 5–6, Table S4 | `figures_5_6_table_S4_catch_frequency.R` |
| Figures 7–8 | `figures_7_8_sampling_strategies.R` (bars), `figures_7_8_length_insets.R` (insets) |
| Figure 9 | `figure_9_catch_estimates.R` |
| Figures 10–11, S4–S5 | `figures_10_11_S4_S5_maps.R` |
| Tables 1–3, S1, S5, S6 | `tables_1-3_S1_S5_S6.R` |
| Table S2 | `table_S2_hauls_per_vessel.R` |
| Table S3 | `table_S3_species_figure_3.R` |
| Figure S1 | `figure_S1_observer_coverage.R` |
| Figure S2 | `figure_S2_shark_ray_only_hauls.R` |
| Figure S3 | `figure_S3_hake_cpue.R` |

Figures 3, 5–8 and S1 were finished (labels, icons, insets) in a graphics program after being drawn in R.

## Software

R (≥ 4.2). Main packages: mgcv, dplyr, tidyr, purrr, readr, ggplot2, sf, terra, future, furrr, flextable, officer, gt, patchwork, egg, rnaturalearth. `run_all.R` writes the exact R and package versions used to `OUTPUTS/sessionInfo.txt`.

## Licence

Code released under the MIT licence (see `LICENSE`).

## Contact

Nina Faure-Beaulieu, Nelson Mandela University (nina-fb@outlook.com)
