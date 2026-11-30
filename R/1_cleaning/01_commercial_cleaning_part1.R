################################################################################
#### Logbook (commercial) data cleaning, part 1
################################################################################
#
# Cleans logbook drags (dates, positions, duration) and exports the drag lines as shapefiles for the QGIS step (depth and grid cell per drag; see README). Then joins the QGIS results back on.
#
# OUTPUT: OUTPUTS/1_cleaning/commercial_cleaned_part1.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# packages
library(dplyr)
library(ggplot2)
library(terra)
library(sf)
library(lubridate)
library(geosphere)

#### DATA
# drags represent a line per trawl
drags = read.csv(raw_commercial("drags"))
total_catch = drags[,c("drag_ID","catch_volume")]
# catches per trawl
drag_catches = read.csv(raw_commercial("drag_catches"),header = T,sep = ",")
# commercial grid
grid_sf = st_read(reference("commercial_grid"))

# plotting function with custom theme
source("R/00_plot_theme.R")

#### ACTIVITY CODE
#### Only interested in bottom trawling as comparing to bottom trawling survey
#### That is activity code 1
table(drags$activity_code)
drags_v1 = drags%>%
  filter(activity_code == 1)

#### MANUAL FIX
#### fix these two dates, found during data exploration, end date should be 1998
# (kept with the private data: reference_data/manual_fixes_commercial.R)
source(reference("manual_fixes_commercial"))

#### COORDINATES
#### convert positive latitudes to negative and negative longitudes to positive
drags_v1 = drags_v1 %>%
  mutate(start_latitude = ifelse(start_latitude>0,start_latitude*-1,start_latitude))%>%
  mutate(end_latitude = ifelse(end_latitude>0,end_latitude*-1,end_latitude))%>%
  mutate(start_longitude = ifelse(start_longitude<0,start_longitude*-1,start_longitude))%>%
  mutate(end_longitude = ifelse(end_longitude<0,end_longitude*-1,end_longitude))

# remove 100 from longitudes with 100 added to them
drags_v1$start_longitude[which(drags_v1$start_longitude>100)] = drags_v1$start_longitude[which(drags_v1$start_longitude>100)]-100
drags_v1$end_longitude[which(drags_v1$end_longitude>100)] = drags_v1$end_longitude[which(drags_v1$end_longitude>100)]-100

#### GET TRAWL DURATION
#### convert all start and end info to a date time column to get more accurate start and end time (important for effort)
# first format start date and time to make more sense, not one value per column
# Combine all times
datetime_start = paste(drags_v1$start_date_yy,drags_v1$start_date_mm,drags_v1$start_date_dd,drags_v1$start_date_hh,drags_v1$start_date_mi, sep = "-")
# Convert to POSIXct format
datetime_start <- as.POSIXct(datetime_start, format = "%Y-%m-%d-%H-%M")
# Combine all times
datetime_end = paste(drags_v1$end_date_yy,drags_v1$end_date_mm,drags_v1$end_date_dd,drags_v1$end_date_hh,drags_v1$end_date_mi, sep = "-")
# Convert to POSIXct format
datetime_end <- as.POSIXct(datetime_end, format = "%Y-%m-%d-%H-%M")

# time of drags in minutes
drags_duration_min = difftime(datetime_end, datetime_start,units ="mins")
boxplot(drags_duration_min) # some negatives (<20) and one very long outlier
ids = which(drags_duration_min<0)

# fix negative drag durations using lubridate package
# add one day to end time
datetime_end[ids] = datetime_end[ids]+days(1)
# re run duration
drags_duration_min = difftime(datetime_end, datetime_start,units ="mins")
boxplot(drags_duration_min) # some negatives (<20) and one very long outlier

# add to dataset
drags_v1$fishing_duration_min = drags_duration_min
rm(datetime_end,datetime_start,drags_duration_min,ids)

# remove negative records and outlier records
boxplot(drags_v1$fishing_duration_min)
quantile(drags_v1$fishing_duration_min)
drags_v3 = drags_v1 %>% filter(fishing_duration_min <4000) # removes the outlier
drags_v3 = drags_v1 %>% filter(fishing_duration_min >0)

# remove drags longer than 8h or less than 45min
quantile(drags_v3$fishing_duration_min, seq(0,1,0.001))
boxplot(drags_v3$fishing_duration_min)
drags_v3 = drags_v3 %>% filter(fishing_duration_min <=480) %>% filter(fishing_duration_min >= 45)

# change to numeric
drags_v3$fishing_duration_min = as.numeric(drags_v3$fishing_duration_min)

# remove unecessary variables
drags_v3$magnetic_course = NULL
drags_v3$activity_code = NULL
drags_v3$true_course = NULL
drags_v3$valid_grid_code = NULL
drags_v3$bottom_temperature = NULL
drags_v3$surface_temperature = NULL
drags_v3$wind_direction = NULL
drags_v3$wind_force = NULL
drags_v3$valid_distance_towed = NULL
drags_v3$bird_scaring_line_code = NULL

# the next step will only keep records with valid start and end locations
# but for analyses that look by grid code, it could be interesting to retain older records
# so maybe save a copy of this for now to use later?
# what wont be possible is depth or habitat (grid code is too coarse) or distance trawled.
#drags_basic = drags_v3 %>%
#  dplyr::select(land_ID,drag_ID,grid_code,company_number,vessel_number,start_date_dd,start_date_mm,start_date_yy,start_date_hh,start_date_mi,end_date_dd,end_date_mm,end_date_yy,end_date_hh,end_date_mi,target_species_code,fishing_duration_min)
#write.csv(drags_basic,"commercial_clean_basic.csv")
#rm(drags_basic)

#### ONLY KEEP DATA WITH START AND END COORDINATES
# from 2004 onwards
drags_v4 =  drags_v3 %>%
  filter(!is.na(start_latitude))%>%
  filter(!is.na(start_longitude))%>%
  filter(!is.na(end_latitude))%>%
  filter(!is.na(end_longitude))%>%
  filter(start_latitude != 0)%>%
  filter(start_longitude != 0)%>%
  filter(end_latitude != 0)%>%
  filter(end_longitude != 0)

rm(drags_v2)

# properly started recording coordinates from 2004
range(drags_v4$start_date_yy)
table(drags_v4$start_date_yy)
ggplot(drags_v4)+
  geom_bar(aes(x = start_date_yy))+
  ggtitle("Number of drags with start and end coordinates",subtitle = "Hake bottom-trawl fishery, 1990 to 2022")+
  xlab("")+
  ylab("Number of drags")+
  theme_bw()+
  theme(axis.text = element_text(size = 20),
        axis.text.x  = element_text(angle = 90,vjust = 0.5),
        title = element_text(size = 30),
        axis.title.y = element_text(size = 25))+
  scale_x_continuous(breaks = seq(1990,2022,2))+
  scale_y_continuous(breaks = seq(0,55000,10000),minor_breaks = seq(0,55000,1000))


#### START AND END COORDINATES AT CORNERS OF GRID
# also issue of coordinates starting at corner of commercial grid blocks, need to remove those
drag_coords = drags_v4[,c("start_longitude","start_latitude","end_longitude","end_latitude")]

# start by matching start coords
colnames(drag_coords)[1:2] = c("X","Y")
# round to 5 decimal places
drag_coords$X = round(drag_coords$X,5)
drag_coords$Y = round(drag_coords$Y,5)

# extract coordinates from commercial grid
grid_coords = as.data.frame(st_coordinates(grid_sf))

# also round to 5 decimal places
grid_coords$X = round(grid_coords$X,5)
grid_coords$Y = round(grid_coords$Y,5)
grid_coords$match = 1
grid_coords$L1 = NULL
grid_coords$L2 = NULL
grid_coords = unique(grid_coords)

# join to drag coordinates
drag_coords = left_join(drag_coords,grid_coords)

# then repeat process for end coordinates end coords
colnames(drag_coords)[1:2] = c("start_longitude","start_latitude")
colnames(drag_coords)[3:4] = c("X","Y")
drag_coords$X = round(drag_coords$X,5)
drag_coords$Y = round(drag_coords$Y,5)
grid_coords$match2 = 1
grid_coords$match = NULL

# join to drag coordinates
drag_coords = left_join(drag_coords,grid_coords)

# fix colnames back
colnames(drag_coords)[3:4] = c("end_longitude","end_latitude")

# now identify drags with matching start and end
drag_coords$match[which(is.na(drag_coords$match))] = 0
drag_coords$match2[which(is.na(drag_coords$match2))] = 0

drag_coords$errortrawls = drag_coords$match + drag_coords$match2
table(drag_coords$errortrawls) # about 50000 records, time to check which dates
rm(grid_coords)

# add back to dataset
drags_v4 = cbind(drags_v4,drag_coords$errortrawls)
# rename column
colnames(drags_v4)[ncol(drags_v4)] = "errortrawls"
table(drags_v4$errortrawls,drags_v4$start_date_yy)
drags_v4 %>%
  filter(errortrawls == 2)%>%
  ggplot(aes(x = start_date_yy))+
  geom_bar()+
  custom_theme()+
  ggtitle("Trawls with start and end coordinates at corners of commercial grid")
drags_v4 %>%
  filter(start_date_yy>2003)%>%
  filter(errortrawls %in% c(1,2))%>%
  ggplot()+
  geom_segment(aes(x = start_longitude, y = start_latitude, xend = end_longitude, yend = end_latitude,color = start_date_yy)) +
  custom_theme()+
  ggtitle("Trawls with start and end coordinates at corners of commercial grid")

# remove from dataset
drags_v5 = drags_v4 %>%
  filter(errortrawls == 0)
drags_v5$errortrawls = NULL

### remove drags outside of EEZ
### keep drags that overlap with commercial grid essentially
drags_v5 = drags_v3 %>% filter(start_date_yy>2004) # simpler way to describe cleaning for methods, above is exploratory
drags_v5_sf = st_as_sf(drags_v5,coords = c("start_longitude","start_latitude"))
st_crs(drags_v5_sf) = st_crs(grid_sf)
drags_tokeep = st_intersects(drags_v5_sf,grid_sf)

drags_v6 = drags_v5[which(apply(drags_tokeep, 1, any) == TRUE),]
drags_v6_sf = st_as_sf(drags_v6,coords = c("end_longitude","end_latitude"))
st_crs(drags_v6_sf) = st_crs(grid_sf)
drags_tokeep = st_intersects(drags_v6_sf,grid_sf)
drags_v7 = drags_v6[which(apply(drags_tokeep, 1, any) == TRUE),]

rm(drags_v4,drags_v5,drags_v5_sf,drags_v6,drags_v6_sf)
drags_v7 %>%
  ggplot()+
  geom_segment(aes(x = start_longitude, y = start_latitude, xend = end_longitude, yend = end_latitude,color = start_date_yy)) +
  custom_theme()

# compute distance between trawls using start and end coordinates
start_drags = drags_v7[,c("start_longitude","start_latitude")]
end_drags = drags_v7[,c("end_longitude","end_latitude")]
drag_distance = distHaversine(start_drags,end_drags)*0.000539957 # convert to nautical miles to compare, default unit is m
boxplot(drag_distance)
quantile(drag_distance, seq(0,1,0.01))
# 90% of data less than 17 nautical miles which is ~31km
# according to currie's paper, max realistic distance is ~54km (29 nm)
# add to data
drags_v7$distance_towed_nm = drag_distance
# filter out drags more than 29nm and less than 1nm
drags_v8 = drags_v7 %>%
  filter(distance_towed_nm<=29)

rm(drags_v7,drag_coords,drags_tokeep)

#### visualise drags so far
drags_v8 %>%
  ggplot() +
  geom_segment(aes(x = start_longitude, y = start_latitude, xend = end_longitude, yend = end_latitude,color = distance_towed_nm)) +
  labs(x = "Longitude", y = "Latitude") +
  ggtitle("Trips (2004 - 2022)") +
  theme_minimal()

#### TARGET SPECIES
# change SOLE to ECSOLE
drags_v8$target_species_code[which(drags_v8$target_species_code == "SOLE")] = "ECSOLE"

# QGIS WILL NOW BE USED FOR THE FOLLOWING
# ASSIGNING DRAG MEAN DEPTH
# ASSIGNING DRAG PROMINENT GRID CODE

# first step is to create a linestring object ####
# create linestring object for drags
drags_start= drags_v8[,c("drag_ID","start_longitude","start_latitude")]
drags_end = drags_v8[,c("drag_ID","end_longitude","end_latitude")]
colnames(drags_start)[which(colnames(drags_start) %in% c("start_longitude","start_latitude"))] = c("X","Y")
colnames(drags_end)[which(colnames(drags_end) %in% c("end_longitude","end_latitude"))] = c("X","Y")
drags_all = rbind(drags_start,drags_end)
drags_all = drags_all %>%
  sort("drag_ID")
rm(drags_start,drags_end)
library(sfheaders)
drags_linestring = sfheaders::sf_linestring(
  obj = drags_all
  , x = "X"
  , y = "Y"
  , linestring_id = "drag_ID"
)
rm(drags_all)
# save as shapefile for QGIS
st_crs(drags_linestring) = st_crs(grid_sf)
drags_linestring <- st_transform(drags_linestring, crs = 22234)  # Replace with appropriate EPSG code
# do it in two gos as very heavy
st_write(drags_linestring[1:301122,],file.path(dirs$qgis, "commercial_trips_1.shp"),append = FALSE)
st_write(drags_linestring[301123:602244,],file.path(dirs$qgis, "commercial_trips_2.shp"),append = FALSE)
rm(drags_linestring,drags_v3,end_drags,start_drags,drag_distance)
# first step is to create a linestring object ####

# ---- QGIS step: depth and grid cell along each drag ---------------------------
# The two shapefiles above were opened in QGIS, where GEBCO depth (depth_1) and
# the commercial grid cell (GRID_ID) were sampled at points along every drag
# line (see README). This gave one point table per shapefile, saved as
# OUTPUTS/1_cleaning/qgis/part<1|2>_qgis_points.csv (columns drag_ID, GRID_ID, depth_1).
# The function below turns each point table into one row per drag:
#   part<n>_gridid.csv  the grid cell holding most of the drag's points
#   part<n>_depth.csv   mean depth along the drag (points on land removed)
summarise_qgis_points <- function(part) {
  pts <- read.csv(file.path(dirs$qgis, paste0("part", part, "_qgis_points.csv")))
  grid <- pts %>%
    group_by(drag_ID, GRID_ID) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(drag_ID) %>%
    mutate(total = sum(count), perc = count / total) %>%
    filter(perc == max(perc)) %>%   # grid cell with most of the drag
    slice_sample(n = 1) %>%         # random pick if there is a tie
    ungroup()
  depth <- pts %>%
    filter(depth_1 < 0) %>%         # remove points on land
    group_by(drag_ID) %>%
    summarise(mean = mean(depth_1) * -1)
  write.csv(grid,  file.path(dirs$qgis, paste0("part", part, "_gridid.csv")))
  write.csv(depth, file.path(dirs$qgis, paste0("part", part, "_depth.csv")))
}
# Only needed if the per-drag files do not exist yet
for (part in 1:2) {
  if (!file.exists(file.path(dirs$qgis, paste0("part", part, "_depth.csv")))) summarise_qgis_points(part)
}

# now get all in one dataframe
part1depth = read.csv(file.path(dirs$qgis, "part1_depth.csv"))
part2depth = read.csv(file.path(dirs$qgis, "part2_depth.csv"))
part1grid = read.csv(file.path(dirs$qgis, "part1_gridid.csv"))
part2grid = read.csv(file.path(dirs$qgis, "part2_gridid.csv"))

all = rbind(part1depth,part2depth)
all$X = NULL
gridids = rbind(part1grid,part2grid)
gridids = gridids[,c("drag_ID","GRID_ID")]
all = left_join(all,gridids)

rm(part1depth,part2depth,part1grid,part2grid,gridids)

# now add to trawl
drags_v8 = left_join(drags_v8,all)
colnames(drags_v8)[which(colnames(drags_v8) == "mean")] = "mean_depth"

# remove drags with no depth or grid
drags_v9 = drags_v8 %>%
  filter(!is.na(mean_depth))%>%
  filter(!is.na(GRID_ID))

# save as final clean dataset from this script
# very few rows removed so can save under the same name
drags_v9$X =NULL
drags_v9$docking_date_dd =NULL
drags_v9$docking_date_yy =NULL
drags_v9$docking_date_mm =NULL
drags_v9$docking_date_hh =NULL
drags_v9$docking_date_mi =NULL
drags_v9$rpt_grid_code =NULL
drags_v9$grid_code =NULL
drags_v9$catch_prodution =NULL
drags_v9$catch_volume = NULL
drags_v9$country_code = NULL

write.csv(drags_v9,file.path(dirs$cleaning, "commercial_cleaned_part1.csv"))
