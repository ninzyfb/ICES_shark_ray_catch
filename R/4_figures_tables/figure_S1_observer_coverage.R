################################################################################
#### Figure S1 -- observer coverage
################################################################################
#
# % of logbook hauls, trips, vessels and grid cells covered by the unsorted sample.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_S1_observer_coverage.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# observer coverage graph

# Packages ####
library(dplyr)
library(ggplot2)
library(forcats)
library(sf)
library(tidyr)
# Packages ####

options(scipen = 999) # remove scientific writing

# plotting function with custom theme ####
source("R/00_plot_theme.R")
# plotting function with custom theme ####

# load in data ####
#coastline = st_read(reference("eez"))
#grid_sf = st_read(reference("commercial_grid"))
commercial = read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
# load in data ####

# coverage as percentage of all trawls ####
# number of drags a year per dataset and fishery
coverage_comm = commercial %>%
  group_by(fishery_depthtarget,year)%>%
  summarise(n_drags_c = n_distinct(drag_ID))%>%
  ungroup()
coverage_obs = observer %>%
  mutate(Sample_type = ifelse(Sample_type == "S","D",Sample_type))%>%
  group_by(fishery_depthtarget,year,Sample_type)%>%
  summarise(n_drags_o = n_distinct(drag_ID))%>%
  ungroup()
coverage_drags = full_join(coverage_comm,coverage_obs)
rm(coverage_comm,coverage_obs)
coverage_drags = coverage_drags %>% 
  # add a 0 to any year with no coverage
  mutate(n_drags_o = ifelse(is.na(n_drags_o),0,n_drags_o))%>%
  # get percentage coverage
  mutate(perc = (n_drags_o/n_drags_c)*100)

# specifically interested in unsorted sample here
coverage_drags = coverage_drags %>%
  select(fishery_depthtarget,year,perc,Sample_type)%>%
  pivot_wider(names_from = Sample_type,values_from = perc,values_fill = 0)%>%
  select(fishery_depthtarget,year,U)%>%
  pivot_longer(U,names_to = "Sample_type",values_to = "perc")%>%
  filter(!is.na(perc))
  
# coverage as percentage of all trawls ####



# coverage as percentage of all trips ####
# first classify a trip as inshore, offshore or both based on fraction of trawls in trip
triptype_comms = commercial %>%
  # number of drags per trip (land id)
  group_by(land_ID)%>%
  mutate(totaldrags = n_distinct(drag_ID))%>%
  # number of inshore and offshore drags per trip
  group_by(land_ID,totaldrags,fishery_depthtarget)%>%
  summarise(triptype = n_distinct(drag_ID))%>%
  # percentage of inshore/offshore for trip
  group_by(land_ID,fishery_depthtarget)%>%
  mutate(perc = triptype/totaldrags)%>%
  # assign trip based on dominant drag type
  group_by(land_ID)%>%
  filter(perc == max(perc))%>%
  # assign to both if equal
  mutate(fishery_depthtarget = ifelse(perc == 0.5,"Both",fishery_depthtarget))%>%
  group_by(land_ID,fishery_depthtarget)%>%
  summarise()%>%
  ungroup()

triptype_obs = observer %>%
  # number of drags per trip (land id)
  group_by(Trip_ID)%>%
  mutate(totaldrags = n_distinct(drag_ID))%>%
  # number of inshore and offshore drags per trip
  group_by(Trip_ID,totaldrags,fishery_depthtarget)%>%
  summarise(triptype = n_distinct(drag_ID))%>%
  # percentage of inshore/offshore for trip
  group_by(Trip_ID,fishery_depthtarget)%>%
  mutate(perc = triptype/totaldrags)%>%
  # assign trip based on dominant drag type
  group_by(Trip_ID)%>%
  filter(perc == max(perc))%>%
  # assign to both if equal
  mutate(fishery_depthtarget = ifelse(perc == 0.5,"Both",fishery_depthtarget))%>%
  group_by(Trip_ID,fishery_depthtarget)%>%
  summarise()%>%
  ungroup()

# number of trips a year
coverage_comm = commercial %>%
  select(-fishery_depthtarget)%>%
  left_join(triptype_comms)%>%
  group_by(fishery_depthtarget,year)%>%
  summarise(n_drags_c = n_distinct(land_ID))%>%
  ungroup()
coverage_obs = observer %>%
  select(-fishery_depthtarget)%>%
  left_join(triptype_obs)%>%
  group_by(fishery_depthtarget,year,Sample_type)%>%
  summarise(n_drags_o = n_distinct(Trip_ID))%>%
  ungroup()
coverage_trips = full_join(coverage_comm,coverage_obs)
rm(coverage_comm,coverage_obs)
coverage_trips = coverage_trips %>% 
  # add a 0 to any year with no coverage
  mutate(n_drags_o = ifelse(is.na(n_drags_o),0,n_drags_o))%>%
  # get percentage coverage
  mutate(perc = (n_drags_o/n_drags_c)*100)

# specifically interested in unsorted sample here
coverage_trips = coverage_trips %>%
  select(fishery_depthtarget,year,perc,Sample_type)%>%
  pivot_wider(names_from = Sample_type,values_from = perc,values_fill = 0)%>%
  select(fishery_depthtarget,year,U)%>%
  pivot_longer(U,names_to = "Sample_type",values_to = "perc")%>%
  filter(!is.na(perc)) %>%
  filter(fishery_depthtarget!="Both")
# coverage as percentage of all trips ####


# coverage as percentage of all vessels ####
# first classify a trip as inshore, offshore or both based on fraction of trawls in trip

# vessel names start to appear in 2014
observer %>%
  filter(Sample_type =="U")%>%
  mutate(Vessel_Name = ifelse(!is.na(Vessel_Name),"vessel",Vessel_Name))%>%
  group_by(year,Vessel_Name)%>%
  summarise(count=n_distinct(drag_ID))%>%
  tidyr::pivot_wider(names_from = Vessel_Name,values_from = count)

# number of trips a year
coverage_comm = commercial %>%
  group_by(fishery_depthtarget,year)%>%
  summarise(n_drags_c = n_distinct(vessel_number))%>%
  ungroup()
coverage_obs = observer %>%
  group_by(fishery_depthtarget,year,Sample_type)%>%
  summarise(n_drags_o = n_distinct(Vessel_Name))%>%
  ungroup()
coverage_vessel = full_join(coverage_comm,coverage_obs)
rm(coverage_comm,coverage_obs)
coverage_vessel = coverage_vessel %>% 
  # add a 0 to any year with no coverage
  mutate(n_drags_o = ifelse(is.na(n_drags_o),0,n_drags_o))%>%
  # get percentage coverage
  mutate(perc = (n_drags_o/n_drags_c)*100)
# specifically interested in unsorted sample here
coverage_vessel = coverage_vessel %>%
  select(fishery_depthtarget,year,perc,Sample_type)%>%
  pivot_wider(names_from = Sample_type,values_from = perc,values_fill = 0)%>%
  select(fishery_depthtarget,year,U)%>%
  pivot_longer(U,names_to = "Sample_type",values_to = "perc")%>%
  filter(!is.na(perc)) %>%
  filter(year>2013) # no vessel names before then
# coverage as percentage of all vessels ####


# coverage as percentage of all grids ####

# number of trips a year
coverage_comm = commercial %>%
  group_by(fishery_depthtarget,year)%>%
  summarise(n_drags_c = n_distinct(GRID_ID))%>%
  ungroup()
coverage_obs = observer %>%
  group_by(fishery_depthtarget,year,Sample_type)%>%
  summarise(n_drags_o = n_distinct(GRID_ID))%>%
  ungroup()
coverage_gridid = full_join(coverage_comm,coverage_obs)
rm(coverage_comm,coverage_obs)
coverage_gridid = coverage_gridid %>% 
  # add a 0 to any year with no coverage
  mutate(n_drags_o = ifelse(is.na(n_drags_o),0,n_drags_o))%>%
  # get percentage coverage
  mutate(perc = (n_drags_o/n_drags_c)*100)
# specifically interested in unsorted sample here
coverage_gridid = coverage_gridid %>%
  select(fishery_depthtarget,year,perc,Sample_type)%>%
  pivot_wider(names_from = Sample_type,values_from = perc,values_fill = 0)%>%
  select(fishery_depthtarget,year,U)%>%
  pivot_longer(U,names_to = "Sample_type",values_to = "perc")%>%
  filter(!is.na(perc)) 
# coverage as percentage of all vessels ####

# join all
coverage_drags = coverage_drags %>% mutate(type = "Drags")
coverage_gridid = coverage_gridid %>% mutate(type = "Grids")
coverage_trips = coverage_trips %>% mutate(type = "Trips")
coverage_vessel = coverage_vessel %>% mutate(type = "Vessels")

all_coverage = full_join(coverage_drags,coverage_gridid)
all_coverage= full_join(all_coverage,coverage_trips)
all_coverage= full_join(all_coverage,coverage_vessel)


# start of shark and ray data
vlines <- data.frame(
  fishery_depthtarget = c("inshore_trawl","offshore_trawl"),
  xintercept = c(2018, 2008)
)

# plot
all_coverage %>%
  filter(year>2004)%>%
  filter(year>2015 & fishery_depthtarget == "inshore_trawl"|fishery_depthtarget == "offshore_trawl")%>%
  ggplot()+
  geom_path(aes(y = perc,x=year,group = type,colour = type),lwd = 0.7)+
  geom_point(aes(y = perc,x=year,group = type,colour = type),size = 1)+
  geom_vline(data = vlines, aes(xintercept = xintercept), 
             linetype = "dotted", colour = "black",lwd = 1) +
  facet_grid(~fishery_depthtarget)+
  custom_theme()+
  scale_x_continuous(minor_breaks = seq(2005,2022,1),breaks = seq(2005,2022,5))+
  scale_y_continuous(minor_breaks = seq(0,70,1),breaks = seq(0,70,10))+
  scale_color_manual(values = c("red","darkorange","darkred","turquoise3"))+
  #scale_color_brewer(palette = "BrBG",direction = 1)+
  #scale_color_viridis_d(option = "F")   # options: "A","B","C","D","E"
theme(axis.text.x = element_text(size =14,colour = "black"),
        axis.text.y = element_text(size =20,colour = "black"),
        axis.title.y = element_text(size =20),
        legend.position = "none",
        strip.text = element_blank(),
      plot.title = element_text(hjust=0),
      plot.subtitle = element_text(hjust=0))+
  ylab("Observer coverage (%)")+
  xlab("")+
  ggtitle("Observer coverage (unsorted sampling) in the South African hake fishery")
         # subtitle = "Percentage of Vessels, Grid cells, Trips and Trawls observed per year")
ggsave(file.path(dirs$figures, "Figure_S1_observer_coverage.png"),  width = 10, height = 5, dpi = 300, units = "in", bg = "white", limitsize = FALSE)

all_coverage%>%
  filter(year>2017)%>%
  group_by(fishery_depthtarget,type)%>%
  summarise(mean(perc))


