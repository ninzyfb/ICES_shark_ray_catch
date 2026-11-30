################################################################################
#### 01_data_prep.R -- prepare the observer, logbook and landings data       ####
################################################################################
#
# WHAT THIS SCRIPT DOES
#   1. Observer data (model_vessel): the drags the CPUE models are FITTED on.
#   2. Logbook data (project_vessel): the drags the models PREDICT onto, to
#      estimate total catch for the whole fishery.
#   3. Logbook landings: the RETAINED catch reported by the fishery, which the
#      modelled total catch is compared against.
#   4. Checks (saved to OUTPUTS/diagnostics/) on things that could quietly change
#      the results: unmatched vessels, duplicated drags, excluded catch.
#
# OUTPUT
#   OUTPUTS/00_data/prepared_data.rds   everything the later scripts need
#   OUTPUTS/00_data/spatial_layers.rds  footprint + planning-unit grid (for maps)
#   OUTPUTS/diagnostics/01_*.csv        checks (see the end of the script)
################################################################################

source("R/00_config.R")


#### 1. Spatial layers #########################################################
say("1. Spatial layers")

# Commercial trawl grid -- only used here for its coordinate reference system
grid_sf <- st_read(reference("commercial_grid"), quiet = TRUE)

# Fishery footprint ("ringfence"): the fixed area the fishery has been limited
# to since 2008. Logbook drags outside it are removed before prediction.
footprint <- rbind(
  st_read(reference("inshore_ringfence"), quiet = TRUE),
  st_read(reference("offshore_ringfence"), quiet = TRUE)
)

# Planning units (PUs): a 10 x 10 km grid used to map catch (Figures 10-11).
# Built from a template raster and turned into polygons, each with an ID.
pu <- rast(reference("pu_template"))
values(pu) <- 1:ncell(pu)
pu_polys <- st_as_sf(as.polygons(pu))
names(pu_polys)[1] <- "pu_id"
pu_polys <- pu_polys |> select(pu_id)


#### 2. Observer data (what the models are fitted on) ##########################
say("2. Observer data")

model_vessel <- readRDS(file.path(dirs$prep, "model_vessels.RDS"))
observer     <- read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))

# Add the sector (inshore/offshore) to each observed drag, then keep only the
# years modelled in each sector (offshore from 2014, inshore from 2018).
model_vessel <- model_vessel |>
  left_join(distinct(observer[, c("drag_ID", "fishery_depthtarget")]), by = "drag_ID") |>
  filter(!is.na(fishery_depthtarget),
         year >= first_year[fishery_depthtarget])

# Presence/absence columns for the binomial part of the delta-gamma model
model_vessel <- model_vessel |>
  mutate(SHRK_binary   = as.integer(SHRK   > 0),
         RAJIDE_binary = as.integer(RAJIDE > 0),
         Vessel_Name   = factor(Vessel_Name))

# Stop early if a column the models need is missing
needed <- c("SHRK", "RAJIDE", "year", "year_f", "month_f", "depth_calc",
            "start_latitude", "start_longitude", "Vessel_Name", "Trip_ID", "drag_ID")
stopifnot("Columns missing from model_vessel" = all(needed %in% names(model_vessel)))

# One observed drag should appear once only
if (anyDuplicated(model_vessel$drag_ID)) {
  warning(sum(duplicated(model_vessel$drag_ID)), " duplicated drag_IDs in the observer data -- check!")
}


#### 3. Logbook data (what the models predict onto) ############################
say("3. Logbook data")

commercial     <- read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
vessel_matches <- read.csv(file.path(dirs$cleaning, "matched_vessels.csv"))

# One row per logbook drag, with the covariates needed for prediction, for the
# same sector-specific years as the observer data, up to the last logbook year.
project_vessel <- commercial |>
  distinct(year, start_date_mm, start_longitude, start_latitude, vessel_number,
           drag_ID, fishery_depthtarget, fishing_duration_min, depth_calc, mean_depth) |>
  filter(fishery_depthtarget %in% names(first_year),
         year >= first_year[fishery_depthtarget],
         year <= last_logbook_year) |>
  mutate(month_f = factor(start_date_mm),
         year_f  = factor(year),
         # drags deeper than the deepest depth bin go into an open-ended ">600" bin
         depth_calc = ifelse(mean_depth > 600, ">600", depth_calc))

# Attach the matched observer vessel name (needed for the vessel random effect).
# The join must not create extra rows: if a logbook vessel matched two observer
# names, its drags would be counted twice.
join_cols <- intersect(names(project_vessel), names(vessel_matches))
message("  joining vessel names on: ", paste(join_cols, collapse = ", "))
n_before <- nrow(project_vessel)
project_vessel <- project_vessel |> left_join(vessel_matches, by = join_cols)
if (nrow(project_vessel) != n_before) {
  stop("Joining vessel_matches added ", nrow(project_vessel) - n_before,
       " rows: some logbook vessels match more than one observer vessel name.")
}

# Keep drags inside the fishery footprint, and give each its planning unit.
# (s2 is switched off: it caused intersection errors with this footprint file.)
sf_use_s2(FALSE)
pts <- st_as_sf(project_vessel, coords = c("start_longitude", "start_latitude"),
                crs = st_crs(grid_sf), remove = FALSE)
pts <- st_filter(pts, footprint, .predicate = st_intersects)
pts <- st_join(pts, pu_polys["pu_id"], join = st_intersects) |> st_drop_geometry()

# A drag that falls exactly on the border of two planning units is joined to
# both; keep it once so its catch is not counted twice.
n_dup <- sum(duplicated(pts$drag_ID))
if (n_dup > 0) message("  ", n_dup, " drags fell on a planning-unit border; kept once each")
project_vessel <- pts |> distinct(drag_ID, .keep_all = TRUE)


#### 4. Logbook drags removed by cleaning (Table S1) ##########################
say("4. Data loss through cleaning")

# Sector of each TRIP = the sector most of its drags were in.
# A trip split exactly 50/50 between sectors is labelled "Both".
triptype <- commercial |>
  group_by(land_ID) |>
  mutate(totaldrags = n_distinct(drag_ID)) |>
  group_by(land_ID, totaldrags, fishery_depthtarget) |>
  summarise(n_drags = n_distinct(drag_ID), .groups = "drop") |>
  mutate(perc = n_drags / totaldrags) |>
  group_by(land_ID) |>
  filter(perc == max(perc)) |>
  mutate(fishery_depthtarget = ifelse(perc == 0.5, "Both", fishery_depthtarget)) |>
  distinct(land_ID, fishery_depthtarget) |>
  ungroup()

drags <- read.csv(raw_commercial("drags"))
orig_drag_count <- drags |>
  left_join(triptype) |>
  group_by(year = docking_date_yy, fishery_depthtarget) |>
  summarise(original_drags = n_distinct(drag_ID), .groups = "drop")

cleaning_loss <- project_vessel |>
  group_by(year, fishery_depthtarget) |>
  summarise(retained_drags = n_distinct(drag_ID), .groups = "drop") |>
  left_join(orig_drag_count, by = c("year", "fishery_depthtarget")) |>
  mutate(pct_removed = (original_drags - retained_drags) / original_drags * 100) |>
  arrange(year, fishery_depthtarget)
rm(drags)


#### 5. Logbook landings (retained catch) ######################################
say("5. Logbook landings")

code_to_taxon <- function(code) {
  case_when(code %in% logbook_codes[["Sharks"]]          ~ "Sharks",
            code %in% logbook_codes[["Skates and rays"]] ~ "Skates and rays",
            TRUE ~ NA_character_)
}

# (a) catch reported against a drag
landings_drag <- commercial |>
  mutate(taxon = code_to_taxon(species_code)) |>
  filter(!is.na(taxon)) |>
  group_by(year, taxon, fishery_depthtarget) |>
  summarise(catch_t = sum(weight) / 1000, .groups = "drop")

# (b) catch reported only at trip level (no matching drag record). The trip's
# sector comes from `triptype`. Trips split 50/50 ("Both"), or with no drag
# records at all (no sector), cannot be given a sector and are excluded here --
# how much catch that is gets saved as a diagnostic below.
dragsnoeffort <- read.csv(raw_commercial("drags_no_effort"))
trip_level <- dragsnoeffort |>
  left_join(triptype, by = "land_ID") |>
  mutate(taxon = code_to_taxon(species_code), year = docking_date_yy) |>
  filter(!is.na(taxon))

landings_trip <- trip_level |>
  filter(fishery_depthtarget %in% names(first_year)) |>
  group_by(year, taxon, fishery_depthtarget) |>
  summarise(catch_t = sum(total_nominal_mass) / 1000, .groups = "drop")

landings <- bind_rows(landings_drag, landings_trip) |>
  group_by(year, taxon, fishery_depthtarget) |>
  summarise(retained_t = sum(catch_t), .groups = "drop")


#### 6. Diagnostics ############################################################
say("6. Diagnostics")

# (a) Logbook drags whose vessel has no matched observer vessel name, or whose
#     vessel was never observed. These are predicted for an "average" vessel
#     (vessel effect = 0), rather than dropped. Quote the % in the Methods.
diag_vessels <- project_vessel |>
  mutate(status = case_when(
    is.na(Vessel_Name) ~ "no matched vessel name",
    !as.character(Vessel_Name) %in% as.character(model_vessel$Vessel_Name) ~ "vessel never observed",
    TRUE ~ "vessel observed")) |>
  count(fishery_depthtarget, status, name = "n_drags") |>
  group_by(fishery_depthtarget) |>
  mutate(pct_of_sector = round(n_drags / sum(n_drags) * 100, 1)) |>
  ungroup()
save_csv(diag_vessels, dirs$diag, "01_logbook_vessel_matching.csv")
print(diag_vessels)

# (b) Trip-level retained catch that could not be given a sector and so is NOT in
#     the retained totals ("Both" = 50/50 trips; NA = trip has no drag records)
diag_excluded <- trip_level |>
  filter(!fishery_depthtarget %in% names(first_year)) |>
  mutate(reason = ifelse(is.na(fishery_depthtarget), "trip has no drag records", "trip split 50/50")) |>
  group_by(year, taxon, reason) |>
  summarise(excluded_t = sum(total_nominal_mass) / 1000, .groups = "drop") |>
  filter(year >= min(first_year), year <= last_logbook_year)
save_csv(diag_excluded, dirs$diag, "01_retained_catch_excluded_no_sector.csv")
print(diag_excluded |> group_by(taxon, reason) |> summarise(total_t = sum(excluded_t), .groups = "drop"))

# (c) Logbook depth bins, months or years that do not occur in the observer data.
#     The model cannot predict a category it has never seen; if any appear here,
#     the projection in 04_bootstrap.R will fail for those drags.
diag_categories <- bind_rows(
  tibble(variable = "depth_calc", value = setdiff(unique(as.character(project_vessel$depth_calc)),
                                                  unique(as.character(model_vessel$depth_calc)))),
  tibble(variable = "month_f",    value = setdiff(unique(as.character(project_vessel$month_f)),
                                                  unique(as.character(model_vessel$month_f)))),
  tibble(variable = "year_f",     value = setdiff(unique(as.character(project_vessel$year_f)),
                                                  unique(as.character(model_vessel$year_f))))
)
save_csv(diag_categories, dirs$diag, "01_logbook_categories_not_in_observer_data.csv")
if (nrow(diag_categories) > 0) warning("Some logbook categories are not in the observer data -- see diagnostics.")

# (d) Observer sample sizes per sector (for the Methods), and drags with no trip ID
#     (these are left out of the cross-validation)
diag_observer <- model_vessel |>
  group_by(fishery_depthtarget) |>
  summarise(n_drags   = n(),
            n_trips   = n_distinct(Trip_ID, na.rm = TRUE),
            n_vessels = n_distinct(Vessel_Name),
            n_drags_no_trip_id = sum(is.na(Trip_ID)),
            years     = paste(range(year), collapse = "-"),
            .groups = "drop")
save_csv(diag_observer, dirs$diag, "01_observer_sample_sizes.csv")
print(diag_observer)


#### 7. Save ###################################################################
say("7. Saving prepared data")

saveRDS(list(model_vessel   = model_vessel,
             project_vessel = project_vessel,
             landings       = landings,
             cleaning_loss  = cleaning_loss),
        file.path(dirs$data, "prepared_data.rds"))
saveRDS(list(footprint = footprint, pu_polys = pu_polys),
        file.path(dirs$data, "spatial_layers.rds"))
message("  saved: ", file.path(dirs$data, "prepared_data.rds"))
