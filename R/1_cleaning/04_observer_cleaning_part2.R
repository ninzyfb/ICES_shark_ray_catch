################################################################################
#### Observer data cleaning, part 2
################################################################################
#
# Filters observed drags and combines the sampling strategies; adds vessel names.
#
# OUTPUT: OUTPUTS/1_cleaning/observertrawl_cleaned_part2.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# script following on from observer script number 1
# the aim of this script is to get the same variables
# as the trawl data
# that way it will be comparable
# this script should more or less mimic the comparing dataset prep script

# packages
library(dplyr)
library(stringr)
library(sf)
library(geosphere)
library(ggplot2)

# load in cleaned data from part 1 (33043 rows)
trawl = read.csv(file.path(dirs$cleaning, "observer_cleaned_unfiltered.csv"))
species = read.csv(file.path(dirs$cleaning, "observertrawl_species.csv"))
lb = read.csv(file.path(dirs$cleaning, "observertrawl_LB.csv"))

# get drag ID
trawl$rowID = NULL

# remove annoying variables, very easy to get back if you really need them ####
trawl$DepthEnd = NULL
trawl$DepthStart = NULL
trawl$Barometer = NULL
trawl$WindDirection = NULL
trawl$Beaufort = NULL
trawl$Sea_Colour = NULL
trawl$WindDirection = NULL
trawl$Wind_Strength_Knots = NULL
trawl$Sea_Dir = NULL
trawl$Sea_heigth = NULL
trawl$Swell_Heigth = NULL
trawl$Swell_Dir = NULL
trawl$SST = NULL
trawl$Sea_Dir = NULL
trawl$Cloud.Cover = NULL
trawl$Echo_Profile_Retained = NULL
trawl$Tori_deployed = NULL
trawl$Bottom_Temp_Start = NULL
trawl$Bottom_Temp_End = NULL
trawl$Seal_Count_done = NULL
trawl$Seal_Count_number = NULL
trawl$Time_net_on_bot = NULL
trawl$Time_net_deployed = NULL
trawl$Date_Start = NULL
trawl$Date_Start_Fishing = NULL
trawl$NetOnBoard = NULL
trawl$Date_Start_Haul = NULL
trawl$StartLatDeg =NULL
trawl$StartLatMin = NULL
trawl$StartLongDeg = NULL
trawl$StartLongMin = NULL
trawl$EndLatMin = NULL
trawl$EndLongMin = NULL
trawl$EndLatDeg = NULL
trawl$EndLongDeg = NULL
trawl$M_F = NULL
trawl$StartHaul = NULL
# remove annoying variables, very easy to get back if you really need them ####

# need to remove erroneus trawls
# remove trawls with 0 observations to start
unique(species$Sample_type)
species$Sample_type = toupper(species$Sample_type)
species$Sample_type = trimws(species$Sample_type)
species = species %>% filter(Sample_type %in% c("U","S","D")) # remove two weird sample type records
sampled_drags = species %>%
  group_by(Trip_ID,Trawl_No,Sample_type)%>%
  summarise(Weight = sum(Weight,na.rm = T),
            Number = sum(Number,na.rm=T))%>%
  ungroup()
sampled_drags$drag_ID = paste0(sampled_drags$Trip_ID,"_",sampled_drags$Trawl_No)
sampled_drags2 = lb %>%
  group_by(Trip_ID,Trawl_No,Species_ID)%>%
  summarise()
sampled_drags2$drag_ID = paste0(sampled_drags2$Trip_ID,"_",sampled_drags2$Trawl_No)

# remove unsampled drags
trawl_v1 = trawl %>% filter(drag_ID %in% c(sampled_drags$drag_ID,sampled_drags2$drag_ID))
length(unique(trawl_v1$Trip_ID))
rm(sampled_drags,sampled_drags2)

# remove trips with no coordinates
trawl_v2 = trawl_v1 %>%
  filter(!is.na(start_latitude),
         !is.na(start_longitude),
         !is.na(end_latitude),
         !is.na(end_longitude))
length(unique(trawl_v2$Trip_ID))

# remove very erroneous trips based on length and time
boxplot(trawl_v2$drag_distance_km)
quantile(trawl_v2$drag_distance_km,na.rm=T,seq(0,1,0.001))
boxplot(trawl_v2$fishing_duration_min)
quantile(trawl_v2$fishing_duration_min,na.rm=T,seq(0,1,0.001))
trawl_v3 = trawl_v2 %>%
  filter(fishing_duration_min<=660)%>%
  filter(drag_distance_km<=60)
boxplot(trawl_v3$fishing_duration_min)
quantile(trawl_v3$fishing_duration_min,na.rm=T,seq(0,1,0.001))
boxplot(trawl_v3$drag_distance_km)
quantile(trawl_v3$drag_distance_km,na.rm=T,seq(0,1,0.001))
length(unique(trawl_v3$Trip_ID))
# remove very erroneous trips based on length and time


# remove trawls with no depth
trawl_v4 = trawl_v3 %>%
  filter(!is.na(mean_depth))
length(unique(trawl_v4$Trip_ID))

# add vessel
observer_tables = list.files(observer_raw_dir, pattern = "\\.csv$", full.names = TRUE)
vessels = read.csv(observer_tables[which(str_detect(observer_tables,"Vessel_Trip"))])
# shorten dataframe
vessels = vessels %>% 
  group_by(Vessel_Name,Trip_ID)%>%
  summarise()%>%
  ungroup()
# add to trawl_v4
trawl_v4 = left_join(trawl_v4,vessels)
trawl_v4$Vessel_Name = toupper(trawl_v4$Vessel_Name)

# add species
species$Archived = NULL
species$MCM_code = NULL
lb$Sample_type = "LB"
# summarise large bycatch for now
lb = lb %>%
  mutate(Number = 1)%>%
  group_by(Trip_ID,Trawl_No,Sample_type,Species_ID,English,Class,Order,Family,species_scientific)%>%
  summarise(Number = sum(Number))%>%
  ungroup()
species = full_join(species,lb)
# add to trawl
trawl_v4 = left_join(trawl_v4,species)
rm(lb,species)
#remove when large bycatch was not taken
trawl_v4 = trawl_v4 %>% filter(Species_ID != "774")
length(unique(trawl_v4$Trip_ID))

# Fix some species names that have missing orders
look = trawl_cleaned %>%
  filter(Class == "ELASMOBRANCHII")%>%
  group_by(Genus,English, Class ,Order,species_scientific)%>%
  summarise()
trawl_v4$species_scientific = toupper(trawl_v4$species_scientific)
trawl_v5 = trawl_v4 %>%
  mutate(Order = ifelse(species_scientific == "SKATE UNKNOWN SP.","Rajiformes",Order)) %>%
  mutate(Order = ifelse(species_scientific == "RAY MANTA UNKNOWN SP.","Myliobatiformes",Order))%>%
  mutate(Order = ifelse(species_scientific == "RAY EAGLE UNKNOWN SP.","Myliobatiformes",Order))%>%
  mutate(Order = ifelse(species_scientific == "HAPLOBLEPHARUS SP.","Carcharhiniformes",Order))%>%
  mutate(Order = ifelse(species_scientific == "BATHYRAJA SMITHII","Rajiformes",Order))

unique(trawl_v5$Class)
sort(unique(trawl_v5$Order))
trawl_v5$chond = NULL
trawl_v5$species_code = NA
trawl_v5 = trawl_v5 %>%
  mutate(species_code = ifelse(Class %in% c("ELASMOBRANCHII","CHONDRICHTHYES"),"SHRK",species_code))%>%
  mutate(species_code = ifelse(species_scientific =="CALLORHINCUS CAPENSIS","SJSH",species_code))%>%
  mutate(species_code = ifelse(Order %in% c("Chimaeriformes"),"SJSH",species_code))%>%
  mutate(species_code = ifelse(Order %in% c("Rajiformes","Torpediniformes","Myliobatiformes"),"RAJIDE",species_code))%>%
  mutate(species_code = ifelse(Order == "Squaliformes","DGSH",species_code))%>%
  mutate(species_code = ifelse(species_scientific %in% c("MUSTELUS MUSTELUS","MUSTELUS PALUMBES","MUSTELUS MOSIS","MUSTELUS SP"),"HNSH",species_code))%>%
  mutate(species_code = ifelse(species_scientific =="GALEORHINUS GALEUS","SFSH",species_code))

# make year in 4 digit numbers
colnames(trawl_v5)[which(colnames(trawl_v5) == "date_yy")] = "year"
unique(trawl_v5$year)

# make some name name adjustments to get IUCN statuses
# for the changes where its not sure, doesnt actually matter as doesn't concern threatened species
trawl_v5 = trawl_v5 %>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA ALBA","ROSTRORAJA ALBA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA CAUDASPINOSA","RAJELLA CAUDASPINOSA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA LEOPARDUS","RAJELLA LEOPARDA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA MIRALETUS","RAJA OCELLIFERA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA PULLOPUNCTATA","DIPTURUS PULLOPUNCTATUS",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA SPINACIDERMIS","MALACORAJA SPINACIDERMIS",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA SPRINGERI","DIPTURUS SPRINGERI",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RAJA WALLACEI","LEUCORAJA WALLACEI",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "CALLORHINCUS CAPENSIS","CALLORHINCHUS CAPENSIS",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "CENTROSCYMNUS CREPIDATER","CENTROSELACHUS CREPIDATER",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "DASYATIS MARMORATA","DASYATIS CHRYSONOTA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "DASYATIS VIOLACEA","PTEROPLATYTRYGON VIOLACEA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "ETMOPTERUS LUCIFER","ETMOPTERUS SCULPTUS",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "GALEOCERDO CUVIERI","GALEOCERDO CUVIER",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "HOLOHALAELURUS REGINI","HOLOHALAELURUS REGANI",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "RHINOBATOS ANNULATUS","ACROTERIOBATUS ANNULATUS",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "SCYMNORHINUS LICHA","DALATIAS LICHA",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "SQUALUS MEGALOPS","SQUALUS ACUTIPINNIS",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "SQUALUS MITSUKURII","SQUALUS BASSI",species_scientific))%>%
  mutate(species_scientific = ifelse(species_scientific == "TORPEDO NOBILIANA","TETRONARCE COWLEYI",species_scientific))


# calculate total estimated catch weight per trawl
weights = trawl_v5[,c("Trip_ID","Trawl_No","TotalCatch_skipper","TotalCatch_Observer","TotalCatch")]
weights = weights %>%
  pivot_longer(3:5)%>%
  filter(!is.na(value))%>%
  group_by(Trip_ID,Trawl_No)%>%
  summarise(TotalCatch_all_T = mean(value))
hist(weights$TotalCatch_all_T)

# add back to trawl_cleaned
trawl_v5 = left_join(trawl_v5,weights)
trawl_v5$TotalCatch_skipper = NULL
trawl_v5$TotalCatch_Observer = NULL
trawl_v5$TotalCatch = NULL
rm(weights)
# for peace of mind make i made sure they are in fact all the same per trawl

# save
write.csv(trawl_v5,file.path(dirs$cleaning, "observertrawl_cleaned_part2.csv"),row.names = FALSE)
