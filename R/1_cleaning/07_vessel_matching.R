################################################################################
#### Match vessels between logbook and observer records
################################################################################
#
# Links logbook vessel numbers to observer vessel names by matching drags in space and time.
#
# OUTPUT: OUTPUTS/1_cleaning/matched_vessels.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

library(dplyr)
library(stringr)
library(tidyr)
library(lubridate)

# dataset
commercial = read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
observer_raw = read.csv(raw_observer("obs_vessels"))
landings_raw = read.csv(raw_commercial("landings"))

# sailing and docking dates
landings_raw = landings_raw %>%
  group_by(land_ID,docking_date_dd,docking_date_mm,docking_date_yy,sailing_date_dd,sailing_date_mm,sailing_date_yy)%>%
  summarise()%>%
  ungroup()
observer_raw = observer_raw %>%
  group_by(Land_Date,Sail_Date,Trip_ID)%>%
  summarise()%>%
  ungroup()

# Convert to Date-Time format
observer_raw$Land_Date <- mdy_hms(observer_raw$Land_Date)
observer_raw$Sail_Date <- mdy_hms(observer_raw$Sail_Date)

# Extract components
observer_raw$docking_date_dd <- day(observer_raw$Land_Date)
observer_raw$docking_date_mm <- month(observer_raw$Land_Date)
observer_raw$docking_date_yy <- year(observer_raw$Land_Date)
observer_raw$sailing_date_dd <- day(observer_raw$Sail_Date)
observer_raw$sailing_date_mm <- month(observer_raw$Sail_Date)
observer_raw$sailing_date_yy <- year(observer_raw$Sail_Date)


# select variables of interest and add docking and sailing dates
comm_drags = commercial %>%
  group_by(drag_ID,land_ID,vessel_number,year,start_date_mm,start_date_dd,start_date_hh,start_latitude,start_longitude)%>%
  summarise()%>%
  ungroup()%>%
  filter(year>2013)
obs_drags= observer %>%
  group_by(Trip_ID,drag_ID,Vessel_Name,year,date_dd,month,start_latitude,start_longitude)%>%
  summarise()%>%
  ungroup()%>%
  filter(!is.na(Vessel_Name))%>%
  filter(year>2013)%>%
  filter(year<2023)

# add to data
obs_drags = left_join(obs_drags,observer_raw)
comm_drags = left_join(comm_drags,landings_raw)

range(obs_drags$year)
range(comm_drags$year)
colnames(obs_drags)[which(colnames(obs_drags)=="date_dd")]= "start_date_dd"
colnames(obs_drags)[which(colnames(obs_drags)=="month")]= "start_date_mm"

# remove drag id
obs_drags$drag_ID = NULL

# round start and end to 3 digits
obs_drags$start_latitude = round(obs_drags$start_latitude,digits = 3)
obs_drags$start_longitude = round(obs_drags$start_longitude,digits = 3)
comm_drags$start_latitude = round(comm_drags$start_latitude,digits = 3)
comm_drags$start_longitude = round(comm_drags$start_longitude,digits = 3)

# join
vesselmatching = left_join(comm_drags,obs_drags)

# remove unmatched drags
vesselmatching = vesselmatching %>% filter(!is.na(Vessel_Name))

# get matches by looking at number of drags per vessel number and name combination
# also compute the total number of vessel options by vessel name
vesselmatching2 = vesselmatching %>%
  group_by(vessel_number,Vessel_Name)%>%
  summarise(ndrags = n_distinct(drag_ID))%>%
  group_by(Vessel_Name)%>%
  mutate(matches = n_distinct(vessel_number))%>%
  ungroup()%>%
  # two vessels matched by hand (renamed vessels); the look-up is kept with the
  # private reference data (reference_data/manual_vessel_matches.csv)
  left_join(read.csv(reference("manual_vessel_matches")) |> rename(vessel_number_manual = vessel_number),
            by = "Vessel_Name") %>%
  mutate(vessel_number = ifelse(is.na(vessel_number_manual), vessel_number, vessel_number_manual)) %>%
  select(-vessel_number_manual)
# final list
vesselmatching3 = vesselmatching2%>%
  group_by(vessel_number,Vessel_Name)%>%
  summarise()%>%
  ungroup()

# how many unmatched vessels?
# 88% of observer drags covered (12232/13877)
# 82% of commercial drags covered (226316/274248) since 2014
observer%>%
  filter(year>2013)%>%
  filter(year<2023)%>%
  #filter(Vessel_Name %in% vesselmatching3$Vessel_Name)%>%
  group_by(drag_ID)%>%
  summarise()

# save
write.csv(vesselmatching3, file.path(dirs$cleaning, "matched_vessels.csv"),row.names = F)


observer %>%
  filter(year>2013)%>%
  left_join(vesselmatching3)%>%
  filter(is.na(vessel_number))%>%
  group_by(Vessel_Name)%>%
  summarise()
