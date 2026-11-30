################################################################################
#### Observer data cleaning, part 1
################################################################################
#
# Cleans observed drags and exports them as a shapefile for the QGIS step (depth and grid cell; see README), then joins species samples, large bycatch and gear.
#
# OUTPUT: OUTPUTS/1_cleaning/observer_cleaned_unfiltered.csv, observertrawl_species.csv, observertrawl_LB.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

options(scipen = 999) # remove scientific writing

# packages
library(dplyr)
library(stringr)
library(sf)
library(geosphere)

# these are the 8 observer table files from the access database
observer_tables = list.files(observer_raw_dir, pattern = "\\.csv$", full.names = TRUE)

# trawl info (everything but catch)
trawl = read.csv(observer_tables[which(str_detect(observer_tables,"Trawl_Trawl.csv"))])
# add row ID
trawl$rowID = seq(1,nrow(trawl))
# Manual corrections found during data exploration: wrong dates, times and one
# latitude in individual drags, and the rowIDs of drags whose end date is one
# day too late (`add1day`). These record-level fixes are kept with the private
# data (reference_data/manual_fixes_observer.R) and applied here.
source(reference("manual_fixes_observer"))

# fix end date for some trawls where net on deck was day after
# affects trawl duration so remove one day to end date
# doesn't change anything important
trawl[which(trawl$rowID %in% add1day),"DateEnd"]
newends = as.POSIXct(trawl[which(trawl$rowID %in% add1day),"DateEnd"],format = "%m/%d/%y")-1
newends = as.character(format(newends,"%m/%d/%y"))
trawl[which(trawl$rowID %in% add1day),"DateEnd"] = newends

# how many trips -> 1558 trips
length(unique(trawl$Trip_ID))

# how many drags per trip (21)
trawl %>%
  group_by(Trip_ID)%>%
  summarise(n_drags = n())%>%
  ggplot()+
  geom_boxplot(aes(y = n_drags))
trawl %>%
  group_by(Trip_ID)%>%
  summarise(n_drags = n())%>%
  group_by()%>%
  summarise(mean(n_drags))

rm(add1day,newends)

## STEP 1 - Drag time ####
# start date/time and end date/time are important to clean well and get right
# these are used to calculate effort
# we also want to keep things as simple as possible
# extract variables separately
# have checked and date_startfishing is the same as date_start with more blanks so it will be ignored
date_start <- as.Date(trawl$Date_Start, format = "%m/%d/%y %H:%M:%S")
date_starthaul <- as.Date(trawl$Date_Start_Haul, format = "%m/%d/%y %H:%M:%S")
date_end <- as.Date(trawl$DateEnd, format = "%m/%d/%y %H:%M:%S")
time_net_deploy <- format(strptime(trawl$Time_net_deployed, format = "%m/%d/%y %H:%M:%S"), "%H:%M:%S")
time_net_bottom <- format(strptime(trawl$Time_net_on_bot, format = "%m/%d/%y %H:%M:%S"), "%H:%M:%S")
time_start_haul <- format(strptime(trawl$StartHaul, format = "%m/%d/%y %H:%M:%S"), "%H:%M:%S")
time_netboard <- format(strptime(trawl$NetOnBoard, format = "%m/%d/%y %H:%M:%S"), "%H:%M:%S")

# create date time variable
net_deploy = as.POSIXct(paste(date_start, time_net_deploy), format = "%Y-%m-%d %H:%M:%S")
net_bottom = as.POSIXct(paste(date_start, time_net_bottom), format = "%Y-%m-%d %H:%M:%S")
net_haul_1 = as.POSIXct(paste(date_end, time_start_haul), format = "%Y-%m-%d %H:%M:%S")
net_haul_2 = as.POSIXct(paste(date_starthaul, time_start_haul), format = "%Y-%m-%d %H:%M:%S")
net_haul_3 = as.POSIXct(paste(date_starthaul, time_netboard), format = "%Y-%m-%d %H:%M:%S")

# all times
fishing_times = data.frame(trawl$rowID)
colnames(fishing_times) = "rowID"
fishing_times$net_deploy = net_deploy
fishing_times$net_bottom = net_bottom
fishing_times$net_haul_1 = net_haul_1
fishing_times$net_haul_2 = net_haul_2
fishing_times$net_haul_3 = net_haul_3

# difference between deployment and bottom
# can be used if missing net on bottom times
fishing_times$time_deployment =  difftime(net_bottom, net_deploy,units ="mins")

# difference between net_haul1 and 2
# can be used if missing net on bottom times
fishing_times$diffhaul = fishing_times$net_haul_1 == fishing_times$net_haul_2

# drag time
fishing_times$fishing_duration_min1 =  difftime(net_haul_1, net_bottom,units ="mins")
fishing_times$fishing_duration_min2 =  difftime(net_haul_2, net_bottom,units ="mins")
fishing_times$fishing_duration_min3 =  difftime(net_haul_1, net_deploy,units ="mins")-20 # remove 20mins as that is time it takes for net to get to bottom

# cleaning fishing time
# for simplicity
# drag duration is kept, as well as date of start fishing
# make sure to take fishing time 2 or 3 if no value from fishing duration 1
fishing_times = fishing_times %>% mutate(fishing_duration_min= ifelse(is.na(fishing_duration_min1),fishing_duration_min2,fishing_duration_min1))
fishing_times = fishing_times %>% mutate(fishing_duration_min = ifelse(is.na(fishing_duration_min),fishing_duration_min3,fishing_duration_min))
# same for net on bottom, if date is absent take date date from net haul
fishing_times = fishing_times %>% mutate(date = case_when(!is.na(net_bottom) ~ net_bottom,
                                                          TRUE ~ net_haul_1))
# now keep simple date and time
fishing_times = fishing_times[,c("rowID","date","fishing_duration_min")]
fishing_times$date_yy = format(fishing_times$date,format = "%Y")
fishing_times$date_mm = format(fishing_times$date,format = "%m")
fishing_times$date_dd = format(fishing_times$date,format = "%d")

# add to trawl
trawl = left_join(trawl,fishing_times)
rm(fishing_times,date_end,date_start,date_startfishing,date_starthaul,net_bottom,net_bottom_1,net_bottom_2,net_haul_1,net_haul_2,net_haul_3)
rm(time_net_bottom,time_net_deploy,time_netboard,time_netboard,time_start_haul,net_deploy,drags_duration_min)

# all good, only 1% of data in weird times (>7h)
quantile(trawl$fishing_duration_min,seq(0,1,0.01),na.rm=T)

# save
trawl_times$rowID = NULL
## STEP 1 - Drag time ####


## STEP 2 - Coordinates ####
trawl_coordinates = trawl %>%
  select(Trip_ID,Trawl_No,StartLatDeg,StartLatMin,StartLongDeg,StartLongMin,EndLatDeg,EndLatMin,EndLongDeg,EndLongMin)
# get coordinates in decimal degrees
trawl_coordinates = trawl_coordinates %>%
  mutate(start_latitude = -(StartLatDeg+StartLatMin/60),
         start_longitude = StartLongDeg+StartLongMin/60,
         end_latitude = -(EndLatDeg+EndLatMin/60),
         end_longitude = EndLongDeg+EndLongMin/60)%>%
  filter(!is.na(start_latitude))%>%
  filter(!is.na(start_longitude))%>%
  filter(!is.na(end_latitude))%>%
  filter(!is.na(end_longitude))

# plot to check
trawl_coordinates_sf = st_as_sf(trawl_coordinates,coords = c("start_longitude","start_latitude"))
plot(trawl_coordinates_sf,max.plot = 1)  
rm(trawl_coordinates_sf)

# reduce size
trawl_coordinates = trawl_coordinates[,c("Trip_ID","Trawl_No","start_latitude","start_longitude","end_latitude","end_longitude")]
## STEP 2 - Coordinates ####


## STEP 3 - drag distance ####
# get distance
start_drags = trawl_coordinates[,c("start_longitude","start_latitude")]
end_drags = trawl_coordinates[,c("end_longitude","end_latitude")]
trawl_coordinates$drag_distance_km = distHaversine(start_drags,end_drags)/1000 # default is m
boxplot(trawl_coordinates$drag_distance)
quantile(trawl_coordinates$drag_distance,na.rm = T,seq(0,1,0.01))
# 99% of data less than 52km
# according to currie's paper, max realistic distance is ~54km (29 nm)

# add to trawl
trawl = left_join(trawl,trawl_coordinates)
rm(start_drags,end_drags)
## STEP 3 - drag distance ####


## STEP 4 - drag depth ####
# create linestring object for drags
# this will be used to calculate depth in QGIS
colnames(trawl_coordinates)[which(colnames(trawl_coordinates) %in% c("start_longitude","start_latitude"))] = c("Y","X")
colnames(trawl_coordinates)[which(colnames(trawl_coordinates) %in% c("end_longitude","end_latitude"))] = c("Y","X")
trawl_coordinates$drag_ID = paste0(trawl_coordinates$Trip_ID,"_",trawl_coordinates$Trawl_No)
drags_all = rbind(trawl_coordinates[,c(3:4,8)],trawl_coordinates[,c(5:6,8)])
drags_all = drags_all %>%
  #select(X,Y,drag_ID)%>%
  #mutate(drag_ID = as.character(drag_ID))%>%
  arrange(drag_ID)%>%
  filter(!is.na(X))%>%
  filter(!is.na(Y))
library(sfheaders)
drags_linestring = sfheaders::sf_linestring(
  obj = drags_all
  , x = "X"
  , y = "Y"
  , linestring_id = "drag_ID"
)

# save as shapefile for QGIS
st_crs(drags_linestring) = 4326
drags_linestring = unique(drags_linestring)
trawl$drag_ID = paste0(trawl$Trip_ID,"_",trawl$Trawl_No)
drags_linestring = left_join(drags_linestring,trawl[,c("drag_ID","start_latitude","start_longitude","end_latitude","end_longitude")])
drags_linestring <- st_transform(drags_linestring, crs = 22234)  # Replace with appropriate EPSG code
st_write(drags_linestring,file.path(dirs$qgis, "observer_trips.shp"),append = FALSE)
rm(end_drags,start_drags,drags_all,trawl_coordinates,drags_linestring)

# in qgis i extracted depth and grid id
# reread in afetr extracting depth from QGIS
trips_depths_grid = read.csv(file.path(dirs$qgis, "observer_trips_withdepthandgrid.csv"))

# get mean depth per trip
depths_along_line = trips_depths_grid %>%
  filter(depth_1<0)%>% # remove positive depths (on land)
  group_by(drag_ID)%>%
  summarise(mean_depth = (mean(depth_1,na.rm=T))*-1)%>% # and turn positive
  ungroup()

# classify depth into 100m breaks
depths_along_line$depth_calc <- cut(depths_along_line$mean_depth, 
                             breaks = seq(0, max(depths_along_line$mean_depth, na.rm = TRUE) + 100, by = 100),
                             labels = paste(seq(0, max(depths_along_line$mean_depth, na.rm = TRUE), by = 100), 
                                            seq(100, max(depths_along_line$mean_depth, na.rm = TRUE) + 100, by = 100), 
                                            sep = "-"))

# add to trawl
trawl = left_join(trawl,depths_along_line)
rm(end_drags,start_drags,drags_all,trawl_coordinates_sf,points_along_lines)
## STEP 4 - drag depth ####

## STEP 5 drag GRID ID ####
# get mean depth per trip
grid_along_line <- trips_depths_grid %>%
  group_by(drag_ID, GRID_ID) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(drag_ID) %>%
  mutate(total = sum(count), perc = count / total) %>%
  ungroup() %>%
  group_by(drag_ID) %>%
  filter(perc == max(perc)) %>%  # Keep rows with highest perc
  slice_sample(n = 1) %>%        # Randomly pick one if there's a tie
  ungroup()
grid_along_line$perc = NULL
grid_along_line$count = NULL
grid_along_line$total = NULL

# add to trawl
trawl = left_join(trawl,grid_along_line)
rm(trips_depths_grid,grid_along_line,depths_along_line)
## STEP 5 drag GRID ID ####

## STEP 5 - species ####
# this is the table with catch per trawl
species = read.csv(observer_tables[which(str_detect(observer_tables,"Trawl_Spec_Comp"))])
# remove (checked with melanie)
species$Trawl_SC_ID=NULL
species = unique(species)
species$DS = NULL
species$Entered_by = NULL
# species codes, Melanie specified to only use non archived codes
# however, in the species catches, some archived species id exist
# so in order to match them to a species i need to replace their code with an updated one
# i didnt update all other codes, only really relevant to 11 codes, so have kept archived in ones for now
# it wont affect anything and ensures all records have a name
species[which(species$Species_ID==32),"Species_ID"] = 34
species[which(species$Species_ID==411),"Species_ID"] = 339
species[which(species$Species_ID==317),"Species_ID"] = 194
# resummarise over species id
species = species %>%
  group_by(Trip_ID,Trawl_No,Sample_type,Species_ID)%>%
  summarise(Weight = sum(Weight,na.rm=T),
            Number = sum(Number,na.rm = T))

# large by catch species
large = read.csv(observer_tables[which(str_detect(observer_tables,"Trawl_Large_Bycatch"))])

# species codes
codes = read.csv(observer_tables[which(str_detect(observer_tables,"zref_Species"))])
colnames(codes)[1] = "Species_ID"
# reduce number of columns
codes = codes[,c("Species_ID","Genus","Specie","English","Class","Order","Family","Archived","MCM_code")]
# generate a scientific name
codes$species_scientific = toupper(paste(codes$Genus,codes$Specie))
codes$Specie = NULL
# specify if shark
unique(codes$Class)
# fix missing shark codes
# (not applicable now that archived codes removed) codes[which(codes$Species_ID == 261),"Class"] = "Elasmobranchii"
codes[which(codes$Species_ID == 761),"Class"] = "Elasmobranchii"
codes[which(codes$Species_ID == 261),"Class"] = "Elasmobranchii"
# specify if species is a chondrichthyan or not
codes$Class = toupper(codes$Class)
codes$chond = "no"
codes$chond[which(codes$Class %in% c("CHONDRICHTHYES","ELASMOBRANCHII","HOLOCEPHALI"))] = "yes"
# now only use non archived codes first (this removes 48 codes)
#codes_true = codes %>% filter(Archived==0)
# add to species dataset
species = left_join(species,codes)
# check which have a missing code
#missing = species %>% filter(is.na(Class)) %>% group_by(Species_ID)%>%summarise(count = n())
# look these up as most likely all archived
#missing_codes = codes %>% filter(Species_ID %in% missing$Species_ID)
# the above was used to change the appropriate shark and ray codes in the species sheet


# also add large bycatch
colnames(large)[4] = "Species_ID"
large = left_join(large,codes)

# save
write.csv(species,file.path(dirs$cleaning, "observertrawl_species.csv"),row.names = F)
write.csv(large,file.path(dirs$cleaning, "observertrawl_LB.csv"),row.names = F)

rm(species,large,large_summary,codes)
## STEP 5 - species ####


## STEP 6 - FISHERY TYPE (INSHORE/OFFSHORE) ####
gear = read.csv(raw_observer("obs_gear"))

# fix some obvious mesh size mistakes
sort(unique(gear$Mesh_size))
sort(table(gear$Mesh_size))
unique(gear$Name)
gear %>%
  group_by(Mesh_size,Name)%>%
  summarise(count = n())%>%
  ggplot(aes(x = as.factor(Mesh_size),y=count))+
  geom_col()+
  facet_grid(~Name)

gear = gear %>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.85000002,85,Mesh_size)) %>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.090000004,90,Mesh_size)) %>%
  mutate(Mesh_size = ifelse(Mesh_size == 11.5,115,Mesh_size)) %>%
  mutate(Mesh_size = ifelse(Mesh_size == 15,115,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 11,110,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 2500,250,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 11000,110,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 1600,160,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 1154,115,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 20,200,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 25,250,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 26,260,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 2.5,250,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 1100,110,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 1551,155,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 2008,200,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 8,80,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 8.5,85,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 10,110,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 16,160,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.09,90,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.11,110,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.12,120,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.16,160,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 0.85,85,Mesh_size))%>%
  mutate(Mesh_size = ifelse(Mesh_size == 1,100,Mesh_size))

# mesh size greater than 110mm is offshore trawl
gear = gear[,c("Trip_id","Net_no","Mesh_size")]
gear = unique(gear)
colnames(gear) = c("Trip_ID","Net_No","mesh_size")

# add to trawl
trawl = left_join(trawl,gear)
## STEP 6 - FISHERY TYPE (INSHORE/OFFSHORE) ####


# save to start filtering in step 2, this should have 33043 rows
write.csv(trawl,file.path(dirs$cleaning, "observer_cleaned_unfiltered.csv"),row.names = F)

