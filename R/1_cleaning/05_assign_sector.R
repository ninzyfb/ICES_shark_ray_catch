################################################################################
#### Assign each drag to the inshore or offshore sector
################################################################################
#
# Same rule for logbook and observer drags: west of 20 degrees E or deeper than 110 m = offshore.
#
# OUTPUT: OUTPUTS/1_cleaning/commercialtrawl_cleaned_part3.csv, observertrawl_cleaned_part3.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# data required ####
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part2.csv"))
commercial = read.csv(file.path(dirs$cleaning, "commercial_cleaned_part2.csv"))
# data required ####

# Assign drags as inshore or offshore ####
# this is to standardise across observer and commercial dataset
table(commercial$fishery_type)

commercial$fishery_depthtarget = NA
observer$fishery_depthtarget = NA

commercial = commercial %>%
  # any fishing west of 20 degrees is offshore trawl, as well as fishing deeper than 110m
  mutate(fishery_depthtarget = ifelse(start_longitude <= 20 | end_longitude <= 20 | mean_depth > 110,"offshore_trawl","inshore_trawl"))
observer = observer %>%
  # any fishing west of 20 degrees is offshore trawl, as well as fishing deeper than 110m
  mutate(fishery_depthtarget = ifelse(start_longitude <= 20 | end_longitude <= 20 | mean_depth > 110,"offshore_trawl","inshore_trawl"))
# Assign drags as inshore or offshore ####

# aditional formatting
colnames(commercial)
colnames(commercial)[which(colnames(commercial)=="species_common_name")] = "common_name"
commercial$common_name = toupper(commercial$common_name)
colnames(commercial)[which(colnames(commercial)=="scientificname")] = "scientific_name"
colnames(commercial)[which(colnames(commercial)=="start_date_yy")] = "year"
colnames(commercial)[which(colnames(commercial)=="total_nominal_mass")] = "weight"
colnames(observer)[which(colnames(observer)=="date_mm")] = "month"

# adding depth_calc to commercial as forgot in earlier scripts
commercial$depth_calc <- cut(commercial$mean_depth, 
                                      breaks = seq(0, max(commercial$mean_depth, na.rm = TRUE) + 100, by = 100),
                                      labels = paste(seq(0, max(commercial$mean_depth, na.rm = TRUE), by = 100), 
                                                     seq(100, max(commercial$mean_depth, na.rm = TRUE) + 100, by = 100), 
                                                     sep = "-"))


# Save ####
write.csv(commercial,file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"),row.names = FALSE)
write.csv(observer,file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"),row.names = FALSE)
# Save ####
