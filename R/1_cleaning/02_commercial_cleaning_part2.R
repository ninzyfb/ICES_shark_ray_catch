################################################################################
#### Logbook (commercial) data cleaning, part 2
################################################################################
#
# Joins catches and species codes to the cleaned drags, adds vessel door widths.
#
# OUTPUT: OUTPUTS/1_cleaning/commercial_cleaned_part2.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

#### Packages
library(dplyr)
library(ggplot2)
library(terra)
library(sf)
library(lubridate)
library(xlsx)

options(scipen = 999) # remove scientific writing

#### load in cleaned commercial data
commercial = read.csv(file.path(dirs$cleaning, "commercial_cleaned_part1.csv"))
# load in raw data from the database
drag_catches = read.csv(raw_commercial("drag_catches"),header = T,sep = ",")
spp_codes = read.csv(raw_commercial("species_codes"))
drag_catches$X = NULL
commercial$X = NULL
spp_codes$X = NULL

#### GET SPECIES COMMON NAMES
drag_catches$species_code = toupper(drag_catches$species_code)
spp_codes$species_code = toupper(spp_codes$species_code)
# all species codes in drag catches are accounted for
table(unique(drag_catches$species_code)%in%unique(spp_codes$species_code))
# add scientific and english name to species catches
drag_catches = left_join(drag_catches, spp_codes)
rm(spp_codes)

#### REDUCE DRAG CATCHES TO ONLY RETAIN DRAG ID
# simplify drag catches
drag_catches = drag_catches[,c("drag_ID","species_code","total_nominal_mass","species_common_name","scientificname")]
# summarise over drag id to make sure there are no duplicates
# dont need to i checked and no duplicates

#### JOIN datasets
# make sure to only retain drag catches for cleaned commercial drags
toretain = unique(commercial$drag_ID)
drag_catches_v2 = drag_catches %>%
  filter(drag_ID %in% toretain )
commercial = left_join(commercial,drag_catches_v2)
rm(toretain)

#### Add vessel type
# important to note that vessel company combination must always come together
# door width for example varies by vessel depending on the company
vessels = read.xlsx(raw_commercial("door_width"),sheetIndex = 1)
# get freezer/wetfish per company/vessel
vessel_type = vessels %>%
  dplyr::select(country_code,company_number,vessel_number,wetfish_vessel,freezer_vessel,doorwidth_m)%>%
  tidyr::pivot_longer(cols = freezer_vessel:wetfish_vessel,names_to = "vessel_type")%>%
  filter(value!=0)%>%
  group_by(country_code,company_number,vessel_number,doorwidth_m)%>%
  mutate(n_vesseltypes = n_distinct(vessel_type))%>%
  mutate(vessel_type = ifelse(n_vesseltypes ==2,"both",vessel_type))%>%
  group_by(country_code,company_number,vessel_number,vessel_type,doorwidth_m)%>%
  summarise()
# get inshore and offshore per company/vessel
fishery_type = vessels %>%
  dplyr::select(country_code,company_number,vessel_number,inshore_vessel,offshore_vessel,doorwidth_m)%>%
  tidyr::pivot_longer(cols = inshore_vessel:offshore_vessel,names_to = "fishery_type")%>%
  filter(value!=0)%>%
  group_by(country_code,company_number,vessel_number,doorwidth_m)%>%
  mutate(n_fishery_types = n_distinct(fishery_type))%>%
  mutate(fishery_type = ifelse(n_fishery_types ==2,"both",fishery_type))%>%
  group_by(country_code,company_number,vessel_number,fishery_type,doorwidth_m)%>%
  summarise()

all = full_join(fishery_type,vessel_type)
rm(fishery_type,vessel_type)

# add to commercial data
commercial = left_join(commercial,all)
rm(all,vessels,drag_catches,drag_catches_simple)

# classify commercial trawls as offshore or inshore
# not really possible by gear_type as not verified
# target species works well
table(commercial$target_species_code)

# add to commercial dataset
# remove unecessary variables in the mean time as well
commercial$docking_date_dd = NULL
commercial$docking_date_mm = NULL
commercial$docking_date_yy = NULL
commercial$docking_date_hh = NULL
commercial$docking_date_mi = NULL
commercial$rpt_grid_code = NULL
commercial$fishing_depth = NULL
commercial$catch_volume = NULL
commercial$catch_prodution = NULL
commercial$towing_speed = NULL
commercial$distance_towed = NULL
commercial$calc_distance_towed = NULL

# save as cleaned drags
write.csv(commercial,file.path(dirs$cleaning, "commercial_cleaned_part2.csv"),row.names=FALSE)
