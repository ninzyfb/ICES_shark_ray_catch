################################################################################
#### Weights of large-bycatch (large discard) specimens
################################################################################
#
# Estimates the weight of individually measured large discards from length-weight relationships.
#
# OUTPUT: OUTPUTS/1_cleaning/lb_withweight.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

#### Packages
library(dplyr)
library(ggplot2)
library(sf)
library(tidyr)
library(stringr)
library(readxl)
options(scipen = 999) # remove scientific writing

# Length to weight parameters from the litterature
LF_litt =read_xlsx(reference("length_weight"),1)
LF_litt  = LF_litt %>% filter(!is.na(Sex))
LF_litt = LF_litt[,c(1:12)]

# Large bycatch observer data
observer_tables = list.files(observer_raw_dir, pattern = "\\.csv$", full.names = TRUE)
LB = read.csv(raw_observer("obs_large_bycatch"))
rm(observer_tables)

# extract shark species
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
sharkspecies = observer %>% 
  filter(Class %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  group_by(Species_ID,species_scientific,English)%>%
  summarise()%>%
  ungroup()
rm(observer)

# filter large bycatch data to only keep shark/ray species
colnames(sharkspecies)[1] = "SpecID"
LB = LB %>%
  filter(SpecID %in% sharkspecies$SpecID)%>%
  left_join(sharkspecies)%>%
  ungroup()
rm(sharkspecies)

# now to standardise measure types
unique(LB$Length_measure_type)
unique(LF_litt$Type)
LF_litt[which(LF_litt$Type == "DW"),"Type"] = "WS" # changed DW (disk width) to WS (wing span)

# now to standardise Sex type
unique(LB$Sex)
unique(LF_litt$Sex)
# all UNSEXED/MIXED in litterature changed to Unsexed
LF_litt[which(LF_litt$Sex == "UNSEXED"),"Sex"] = "U"
LF_litt[which(LF_litt$Sex == "MIXED"),"Sex"] = "U"
# change male and female to M and F
LF_litt[which(LF_litt$Sex == "MALE"),"Sex"] = "M"
LF_litt[which(LF_litt$Sex == "FEMALE"),"Sex"] = "F"

# turn scientific name to upper for both
LF_litt$Species = toupper(LF_litt$Species)
LB$species_scientific = toupper(LB$species_scientific)

# rename colum headers
colnames(LF_litt)[1] = "species_scientific"
colnames(LF_litt)[2] = "LENGTH_MEASURE_TYPE"

# column headers to upper case
colnames(LF_litt) = toupper(colnames(LF_litt))
colnames(LB) = toupper(colnames(LB))

# filter to only keep LB species for which you have a record in the litterature for
# they represent most records of LB anyhow (89%)

LB_red = LB %>% filter(SPECIES_SCIENTIFIC%in%LF_litt$SPECIES_SCIENTIFIC)
unique(LB_red$SPECIES_SCIENTIFIC) # 27 species to get weight info for

# the ones ommitted below are mostly species groups
unique(LB$SPECIES_SCIENTIFIC)[which(!(unique(LB$SPECIES_SCIENTIFIC) %in% unique(LB_red$SPECIES_SCIENTIFIC)))]

rm(LB)

# add unique identify to LB_red
# this is relevant later
LB_red$ROW_ID = 1:nrow(LB_red)

# EBERT ####
# 7 of these species (42% of records) have length weight from Ebert et al in 2008
# for these species, i need to calculate Length Total first as his weight equation uses LT and we are give DW in the LB dataset
LF_ebert = LF_litt %>% filter(REFERENCE == "Ebert_2008")
unique(LB_red$SPECIES_SCIENTIFIC)[which(unique(LB_red$SPECIES_SCIENTIFIC) %in% LF_ebert$SPECIES_SCIENTIFIC)]
LB_red_ebert = LB_red %>% filter(SPECIES_SCIENTIFIC %in% LF_ebert$SPECIES_SCIENTIFIC)
# fix some outlier lengths found from running below code once through
LB_red_ebert = LB_red_ebert %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 1200,120,ifelse(LENGTH_CM == 1300,130,LENGTH_CM)))
# this rajella caudispinsa length is far above norm, remove
LB_red_ebert = LB_red_ebert[-which(LB_red_ebert$TRIP_ID == 16650 & LB_red_ebert$SPECIES_SCIENTIFIC == "RAJELLA CAUDASPINOSA" & LB_red_ebert$LENGTH_CM == 120),]

# get coast information for these trawls
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
observer = observer %>%
  mutate(coast = ifelse(start_longitude<=20,"west","south"))
observer = observer %>% group_by(Trip_ID,Trawl_No,coast)%>%summarise()%>%ungroup()
colnames(observer) = toupper(colnames(observer))
LB_red_ebert = LB_red_ebert %>% left_join(observer)
rm(observer)

# filter table to onlykeep relevant parameters
LF_ebert = LF_ebert %>% filter(SPECIES_SCIENTIFIC %in% LB_red_ebert$SPECIES_SCIENTIFIC)

# now dependent on species and if there is sex dimorphism
# different parameters to be used

# for B. smithii, D. pullo, D. springeri, and R. alba
# no differences by sex or coast so both ignored and female parameters used
species = unique(LB_red_ebert$SPECIES_SCIENTIFIC)
LB_red_ebert_1 = LB_red_ebert %>% filter(SPECIES_SCIENTIFIC %in% species[c(2,3,6,7)])%>%
  left_join(LF_ebert,by = c("SPECIES_SCIENTIFIC" = "SPECIES_SCIENTIFIC"))%>%
  filter(!is.na(LENGTH_CM))%>%
  filter(LENGTH_CM>0)%>%
  filter(LENGTH_MEASURE_TYPE.x %in% c("WS","TL"))%>%
  mutate(TOTAL_LENGTH = ifelse(LENGTH_MEASURE_TYPE.x == "WS",(LENGTH_CM-D)/C,NA))%>%
  mutate(TOTAL_LENGTH = ifelse(is.na(TOTAL_LENGTH),LENGTH_CM,TOTAL_LENGTH))%>%
  mutate(WEIGHT_KG = A*(TOTAL_LENGTH^B))

# plots to check
LB_red_ebert_1 %>%
  ggplot()+
  geom_point(aes(y = WEIGHT_KG,x = TOTAL_LENGTH ,col = SEX.x))+
  facet_wrap(~SPECIES_SCIENTIFIC,scales = "free")+
  theme_bw()+
  ylab("Weight (Kg)")+
  xlab("Total length (cm)")+
  theme(text = element_text(size = 20))

# for L. wallacei, R. straelini, and R. caudaspinosa
# differences by sex or coast so need to take account of this
LB_red_ebert_2 = LB_red_ebert %>% filter(SPECIES_SCIENTIFIC %in% species[c(1,4,5)])%>%
  mutate(COAST = ifelse(SPECIES_SCIENTIFIC== "RAJELLA CAUDASPINOSA","all",COAST))%>%
  filter(!is.na(COAST))%>%# remove when no coast information as means drag was removed
  mutate(SEX = ifelse(SEX == "U","F",SEX))%>%# change all unsexed to female (simplicity)
  mutate(SEX = ifelse(SPECIES_SCIENTIFIC== "LEUCORAJA WALLACEI" & COAST == "west","F",SEX))%>%
  # join by coast and sex as well this time
  left_join(LF_ebert,by = c("SPECIES_SCIENTIFIC" = "SPECIES_SCIENTIFIC","COAST" = "COAST","SEX" = "SEX"))%>%
  # same code now as above
  filter(!is.na(LENGTH_CM))%>%
  filter(LENGTH_CM>0)%>%
  filter(LENGTH_MEASURE_TYPE.x %in% c("WS","TL"))%>%
  mutate(TOTAL_LENGTH = ifelse(LENGTH_MEASURE_TYPE.x == "WS",(LENGTH_CM-D)/C,NA))%>%
  mutate(TOTAL_LENGTH = ifelse(is.na(TOTAL_LENGTH),LENGTH_CM,TOTAL_LENGTH))%>%
  mutate(WEIGHT_KG = A*(TOTAL_LENGTH^B))
  
# plots to check
LB_red_ebert_2 %>%
  ggplot()+
  geom_point(aes(y = WEIGHT_KG,x = TOTAL_LENGTH ,col = COAST))+
  facet_wrap(~SPECIES_SCIENTIFIC,scales = "free")+
  theme_bw()+
  ylab("Weight (Kg)")+
  xlab("Total length (cm)")+
  theme(text = element_text(size = 20))

# now to join them all together and reduce variables
LB_red_ebert_1 = LB_red_ebert_1[,c("TRIP_ID","TRAWL_NO","SPECIES_SCIENTIFIC","ROW_ID","TOTAL_LENGTH","WEIGHT_KG")]
LB_red_ebert_2 = LB_red_ebert_2[,c("TRIP_ID","TRAWL_NO","SPECIES_SCIENTIFIC","ROW_ID","TOTAL_LENGTH","WEIGHT_KG")]
LB_red_ebert = full_join(LB_red_ebert_1,LB_red_ebert_2)
rm(LB_red_ebert_1,LB_red_ebert_2)

# plot all
LB_red_ebert %>%
  ggplot()+
  geom_point(aes(y = WEIGHT_KG,x = TOTAL_LENGTH))+
  facet_wrap(~SPECIES_SCIENTIFIC,scales = "free")+
  theme_bw()+
  ylab("Weight (Kg)")+
  xlab("Total length (cm)")+
  theme(text = element_text(size = 20))
# EBERT ####

# LITTERATURE ####
# filter to get parameters and data for remaining species
LF_rest = LF_litt %>% filter(REFERENCE != "Ebert_2008")
LB_red_rest = LB_red %>% filter(SPECIES_SCIENTIFIC %in% LF_rest$SPECIES_SCIENTIFIC)
sort(unique(LB_red_rest$SPECIES_SCIENTIFIC))

# fix some outlier lengths found from running below code once through
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 1500,150,LENGTH_CM))
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 2.65,265,LENGTH_CM))
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 2.78,278,LENGTH_CM))
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 3,300,LENGTH_CM))
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 3.5,350,LENGTH_CM))
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(LENGTH_CM == 1,100,LENGTH_CM))
LB_red_rest = LB_red_rest %>% mutate(LENGTH_CM = ifelse(TRIP_ID == 16055 & LBID == 9,265,LENGTH_CM))

# check for outliers
# should be all sorted now
LB_red_rest %>%
  ggplot()+
  geom_boxplot(aes(y = LENGTH_CM,x = LENGTH_MEASURE_TYPE,fill = LENGTH_MEASURE_TYPE))+
  facet_wrap(~SPECIES_SCIENTIFIC,scales = "free")


# this might be a species by species case due to difference in:
# units, measurement type, etc..
sort(table(LB_red_rest$SPECIES_SCIENTIFIC))

# Acroteriobatus annulatus - done
a = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "ACROTERIOBATUS ANNULATUS")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = A*LENGTH_CM^B)
plot(a$LENGTH_CM,a$WEIGHT_kg)

# Alopias pelagicus - not done - ognore for now as impossible to find parameters
# ignore sex
b = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "ALOPIAS PELAGICUS")%>%
  left_join(LF_rest, by = c("LENGTH_MEASURE_TYPE" = "LENGTH_MEASURE_TYPE", "SPECIES_SCIENTIFIC" ="SPECIES_SCIENTIFIC"))%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  rename(SEX = SEX.x)%>%
  filter(!is.na(WEIGHT_kg))
 
plot(b$LENGTH_CM,b$WEIGHT_kg)

# Alopias vulpinus - done
# use fork length only, lose 5 records, tried to convert but seem anomalous as too small
c = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "ALOPIAS VULPINUS")%>%
  # convert TL to FL
  #mutate(LENGTH_CM = ifelse(LENGTH_MEASURE_TYPE == "TL",(LENGTH_CM-23.6)/1.67,LENGTH_CM))%>%
  #mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE == "TL","FL",LENGTH_MEASURE_TYPE))%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  filter(!is.na(WEIGHT_kg))
plot(c$LENGTH_CM,c$WEIGHT_kg)

# Carcharhinus brachyurus - done
d = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "CARCHARHINUS BRACHYURUS")%>%
  # fork length to PCL
  mutate(LENGTH_CM = ifelse(LENGTH_MEASURE_TYPE == "FL",(LENGTH_CM-7.022)/1.072,LENGTH_CM))%>%
  mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE == "FL","PCL",LENGTH_MEASURE_TYPE))%>%
  # total length to PCL
  mutate(LENGTH_CM = ifelse(LENGTH_MEASURE_TYPE == "TL",(LENGTH_CM-10.27)/1.289,LENGTH_CM))%>%
  mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE == "TL","PCL",LENGTH_MEASURE_TYPE))%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  filter(!is.na(WEIGHT_kg))
plot(d$LENGTH_CM,d$WEIGHT_kg)

# Centrophorus squamosus - done
e = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "CENTROPHORUS SQUAMOSUS")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B)/1000)%>%# divide by 1000 as equation gives g
  filter(!is.na(WEIGHT_kg))
plot(e$LENGTH_CM,e$WEIGHT_kg)

# Centroselachus crepidater - done
# only sex unknown from litterature so forget sex for this species
# likened FL and TL with same parameters
f = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "CENTROSELACHUS CREPIDATER")%>%
  left_join(LF_rest, by = c("LENGTH_MEASURE_TYPE" = "LENGTH_MEASURE_TYPE", "SPECIES_SCIENTIFIC" ="SPECIES_SCIENTIFIC"))%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B)/1000)%>%# divide by 1000 as equation gives g
  rename(SEX = SEX.x)%>%
  filter(!is.na(WEIGHT_kg))
f$SEX.y = NULL
plot(f$LENGTH_CM,f$WEIGHT_kg)

# Dasyatis chrysonota -done 
g = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "DASYATIS CHRYSONOTA")%>%
  # convert TL to DW
  mutate(LENGTH_CM = LENGTH_CM/1.4)%>%
  mutate(LENGTH_MEASURE_TYPE = "WS")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*((LENGTH_CM*10)^B)/1000))
plot(g$LENGTH_CM,g$WEIGHT_kg)

# Deania calcea - done
h = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "DEANIA CALCEA")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B)/1000)# divide by 1000 as equation gives g
plot(h$LENGTH_CM,h$WEIGHT_kg)

# Halaelurus regani - done
i = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "HOLOHALAELURUS REGANI")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*(LENGTH_CM*10)^B)/1000)%>% # convert length to mm
  filter(!is.na(WEIGHT_kg))

plot(i$LENGTH_CM,i$WEIGHT_kg)

# Galeorhinus galeus - done
# lots of UN measurements, but lots of TL as well so we dont lose all the records
# only sex unknown from litterature so forget sex for this species
j = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "GALEORHINUS GALEUS")%>%
  left_join(LF_rest, by = c("LENGTH_MEASURE_TYPE" = "LENGTH_MEASURE_TYPE", "SPECIES_SCIENTIFIC" ="SPECIES_SCIENTIFIC"))%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B)/1000)%>%# divide by 1000 as equation gives g
  rename(SEX = SEX.x)%>%
  filter(!is.na(WEIGHT_kg))
j$SEX.y = NULL
plot(j$LENGTH_CM,j$WEIGHT_kg)

# Isurus oxyrhinchus - done
# fork length available only from litterature so we lose a few records
k = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "ISURUS OXYRINCHUS")%>%
  # convert TL to FL
  mutate(LENGTH_CM = ifelse(LENGTH_MEASURE_TYPE=="TL",(LENGTH_CM-0)/1.127,LENGTH_CM))%>%
  mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE=="TL","FL",LENGTH_MEASURE_TYPE))%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))
plot(k$LENGTH_CM,k$WEIGHT_kg)

# Lamna nasus - done
# need to get FL from TL
l = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "LAMNA NASUS")%>%
  # convert TL to FL
  mutate(LENGTH_CM = ifelse(LENGTH_MEASURE_TYPE=="TL",(LENGTH_CM-1.7939)/0.8971,LENGTH_CM))%>%
  mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE=="TL","FL",LENGTH_MEASURE_TYPE))%>%
  left_join(LF_rest, by = c("LENGTH_MEASURE_TYPE" = "LENGTH_MEASURE_TYPE", "SPECIES_SCIENTIFIC" ="SPECIES_SCIENTIFIC"))%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  rename(SEX = SEX.x)
l$SEX.y = NULL
plot(l$LENGTH_CM,l$WEIGHT_kg)

# Mustelus mustelus - done
m = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "MUSTELUS MUSTELUS")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*(LENGTH_CM*10)^B)/1000)# divide by 1000 as output is in g and x by 10 as equation requires mm
plot(m$LENGTH_CM,m$WEIGHT_kg)

# poroderma africanum - done
# ignore sex
n = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "PORODERMA AFRICANUM")%>%
  left_join(LF_rest, by = c("LENGTH_MEASURE_TYPE" = "LENGTH_MEASURE_TYPE", "SPECIES_SCIENTIFIC" ="SPECIES_SCIENTIFIC"))%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B)/1000)%>%# divide by 1000 as output is in g
  rename(SEX = SEX.x)
n$SEX.y = NULL
plot(n$LENGTH_CM,n$WEIGHT_kg)

# prionace glauca - done
o = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "PRIONACE GLAUCA")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  filter(!is.na(WEIGHT_kg))
plot(o$LENGTH_CM,o$WEIGHT_kg)

# Scyliorhinus capensis - done
p = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "SCYLIORHINUS CAPENSIS")%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  filter(!is.na(WEIGHT_kg))
plot(p$LENGTH_CM,p$WEIGHT_kg)

# Sphyrna zygaena -
q = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "SPHYRNA ZYGAENA")%>%
  mutate(LENGTH_CM = ifelse(LENGTH_MEASURE_TYPE=="TL",(LENGTH_CM-0.925)/1.24,LENGTH_CM))%>%
  mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE=="TL","FL",LENGTH_MEASURE_TYPE))%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))
plot(q$LENGTH_CM,q$WEIGHT_kg)

# Squalus acanthias - 
r = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "SQUALUS ACANTHIAS")%>%
  # liken TL to FL as cant find conversion anywhere
  mutate(LENGTH_MEASURE_TYPE = ifelse(LENGTH_MEASURE_TYPE=="FL","TL",LENGTH_MEASURE_TYPE))%>%
  left_join(LF_rest)%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))
plot(r$LENGTH_CM,r$WEIGHT_kg)

# Squalus accutipinnis - done (also refered to as squalus megalops)
s = LB_red_rest %>%
  filter(SPECIES_SCIENTIFIC == "SQUALUS ACUTIPINNIS")%>%
  mutate(SPECIES_SCIENTIFIC = "SQUALUS MEGALOPS")%>% # same species
  left_join(LF_rest, by = c("LENGTH_MEASURE_TYPE" = "LENGTH_MEASURE_TYPE", "SPECIES_SCIENTIFIC" ="SPECIES_SCIENTIFIC"))%>%
  mutate(WEIGHT_kg = (A*LENGTH_CM^B))%>%
  rename(SEX = SEX.x)%>%
  filter(!is.na(WEIGHT_kg))
s$SEX.y = NULL
plot(s$LENGTH_CM,s$WEIGHT_kg)

# join up all the done ones (all except Alopias pelagicus)
LB_red_rest = rbind(a,c,d,e,f,g,h,i,j,k,l,m,n,o,p,q,r,s)
rm(a,b,c,d,e,f,g,h,i,j,k,l,m,n,o,p,q,r,s)
# LITTERATURE ####

# now to add all in one table (ebert, done and missing)
# then i will fix the rest by hand
colnames(LB_red_ebert) = toupper(colnames(LB_red_ebert))
colnames(LB_red_rest) = toupper(colnames(LB_red_rest))

# add ebert reference
LB_red_ebert$REFERENCE = "Ebert_2008"
LB_red_ebert$ORIGINAL_REF = "Ebert_2008"

# reduce number of columns to what is necessary
LB_red_ebert = LB_red_ebert[,c("TRIP_ID","TRAWL_NO","SPECIES_SCIENTIFIC","TOTAL_LENGTH",'WEIGHT_KG',"REFERENCE")]
LB_red_rest = LB_red_rest[,c("TRIP_ID","TRAWL_NO","SPECIES_SCIENTIFIC","LENGTH_CM",'WEIGHT_KG',"REFERENCE")]
colnames(LB_red_rest)[4] = "TOTAL_LENGTH"

# join (we lost ~ 120 records)
all = full_join(LB_red_ebert,LB_red_rest)
rm(LB_red_ebert,LB_red_rest,LF_ebert,LF_rest)

# plot non ebert weight to length
library(scales)
all %>%
  filter(REFERENCE!= "Ebert_2008")%>%
  mutate(SPECIES_SCIENTIFIC = str_to_sentence(SPECIES_SCIENTIFIC))%>%
  ggplot()+
  geom_point(aes(y = WEIGHT_KG,x = TOTAL_LENGTH))+
  facet_wrap(~SPECIES_SCIENTIFIC,scales="free")+
  theme_bw()+
  ylab("Weight (Kg)")+
  xlab("Total length (cm)")+
  theme(text = element_text(size = 15))+
  scale_x_continuous(labels = label_number(accuracy = 1)) +  # Adjust accuracy as needed
  scale_y_continuous(labels = label_number(accuracy = 1))   # Adjust accuracy as needed

# save
write.csv(all, file.path(dirs$cleaning, "lb_withweight.csv"),row.names=T)
