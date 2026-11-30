################################################################################
#### Raise observer samples to whole-haul catch
################################################################################
#
# Extrapolates unsorted-sample weights to total haul weight per species.
#
# OUTPUT: OUTPUTS/2_data_prep/observerweight_estimates.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# Title: Observer sample extrapolation to drag totals
# Purpose: Extrapolate observer unsorted sample weights to full-drag species weights (cf. Attwood et al., 2011)
# Inputs: commercialtrawl_cleaned_part3.csv, observertrawl_cleaned_part3.csv, lb_withweight.csv
# Outputs: OUTPUTS/Q2_part1_obs_extrapolation/observerweight_estimates.csv and diagnostic figures (JPG)
# Owner: Nina Faure Beaulieu

options(scipen = 999) # remove scientific writing

# ---- Packages -------------------------------------------------
library(ggplot2)
library(dplyr)
library(forcats)
library(sf)
library(tidyr)
library(stringr)
library(readxl)
library(fs)         


# ---- Setup outputs and theme -------------------------------------------------
source("R/00_plot_theme.R")                        # Provides custom_theme()


# ---- Load cleaned inputs -----------------------------------------------------
# cleaned logbook data (drag catches)
commercial = read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
# cleaned observer data (all sampling startegies)
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))


# ---- Define shark species set in commercial data -----------------------------
sort(unique(commercial$common_name))
sharkspp_commercial = toupper(c("St joseph shark","Skates","Soupfin shark","Shark","Mustelus (hound shark)", "Spiny dogfishes (sharks)"))
sharkspp_commercial_code = unique(commercial$species_code[which(commercial$common_name %in% sharkspp_commercial)])


# ---- Filter observer to unsorted samples only (U) ---------------------------------
unsorted = observer %>% filter(Sample_type == "U")

# ---- Compute total sample weight per drag and basic quality control -----------------------

ws = unsorted %>% # weight of sample per drag
  group_by(drag_ID,fishery_depthtarget,fishing_duration_min,drag_distance_km) %>% 
  summarise(weight_sample = sum(Weight,na.rm = T))%>% 
  ungroup()

# remove negative fishing times
ws = ws %>% filter(fishing_duration_min>0)

# remove low fishing times (after 1st percentile)
quantile(ws$fishing_duration_min,seq(0,1,0.001))
ws = ws %>% filter(fishing_duration_min>=45)

# Inspect sample weight distribution (interactive diagnostic)
boxplot(ws$weight_sample)
quantile(ws$weight_sample,seq(0,1,0.001))

ws = ws %>% filter(weight_sample<= 500,
                   weight_sample>0
                   )


# ---- Normality and variance diagnostics for sample weights -------------------
ggplot(ws, aes(sample = weight_sample, color = fishery_depthtarget)) + 
  stat_qq() + 
  stat_qq_line() +
  theme_minimal()+
  ggtitle("QQ plot for weight of observer samples by fishery")+
  facet_grid(~fishery_depthtarget)

# check variance (variances not significantly different)
car::leveneTest(weight_sample ~ fishery_depthtarget, data = ws)

# wilcox test suggest signifcant difference in sample size between both groups
wilcox.test(weight_sample ~ fishery_depthtarget, data = ws)

# offshore trawl has larger sample sizes
ggplot(ws, aes(x = fishery_depthtarget, y = weight_sample)) + 
  geom_boxplot() +
  geom_jitter(width = 0.2, alpha = 0.1) +
  stat_summary(fun.y=mean, geom="point", size=4,col="red",position = position_dodge(width = 0.75),show.legend =FALSE) +
  stat_summary(aes(label = round(..y..,1)),fontface = "bold",fun.y=mean,size=9,geom="text", col="red",position = position_dodge(width = 0.75),show.legend =FALSE,vjust=-1) +
  custom_theme()+
  ggtitle("Total weight of the unsorted samples taken by observers",
          subtitle = "By sector")+
  ylab("Weight of sample (Kg)")+
  xlab("")+
  theme(plot.title = element_text(hjust = 0,size = 30),
        plot.subtitle = element_text(hjust = 0,size = 25),
        axis.text.x =element_text(size = 20),
        axis.text.y =element_text(size = 20),
        axis.title.y =element_text(size = 20))+
  scale_x_discrete(labels = c(
    "inshore_trawl" = "Inshore trawls",
    "offshore_trawl" = "Offshore trawls"
  )) 
ggsave(file.path(dirs$prep, "sample_weights.jpg"),
       width = 15, height = 8, dpi = 600, units = "in", bg = "white", limitsize = FALSE)


# ---- Compute fraction of drag sampled (fs) -----------------------------------

fs = unsorted %>% 
  filter(drag_ID %in% ws$drag_ID)%>%   # Align with ws drags
  group_by (drag_ID,TotalCatch_all_T,fishery_depthtarget) %>% # Keep catch + sector
  summarise() %>% 
  ungroup()%>%
  left_join(ws)%>% # add sample weight
  mutate(weight_sample_T = weight_sample/1000)%>%   # kg -> tonnes
  filter(TotalCatch_all_T>0) # Valid total catch


# t test shows that there is a significant difference in total catch weight
# as expected
t.test(log(TotalCatch_all_T) ~ fishery_depthtarget, data = fs, var.equal = FALSE)

# look at total weight
# these are all within the realm of measured total weights from the fishery data
# offshore trawl has larger sample sizes
ggplot(fs, aes(x = fishery_depthtarget, y = TotalCatch_all_T)) + 
  geom_boxplot() +
  geom_jitter(width = 0.2, alpha = 0.1) +
  stat_summary(fun.y=mean, geom="point", size=4,col="red",position = position_dodge(width = 0.75),show.legend =FALSE) +
  stat_summary(aes(label = round(..y..,1)),fontface = "bold",fun.y=mean,size=9,geom="text", col="red",position = position_dodge(width = 0.75),show.legend =FALSE,vjust=-1) +
  custom_theme()+
  ggtitle("Total drag catch estimates by skippers",
          subtitle = "By fishing sector")+
  ylab("Total drag catch (T)")+
  xlab("")+
  theme(plot.title = element_text(hjust = 0,size = 30),
        plot.subtitle = element_text(hjust = 0,size = 25),
        axis.text.x =element_text(size = 20),
        axis.text.y =element_text(size = 20),
        axis.title.y =element_text(size = 20))+
  scale_x_discrete(labels = c(
    "inshore_trawl" = "Inshore trawls",
    "offshore_trawl" = "Offshore trawls"
  )) 
ggsave(file.path(dirs$prep, "totalcatch_weights.jpg"),
       width = 15, height = 8, dpi = 600, units = "in", bg = "white", limitsize = FALSE)


# calculate fraction, remember to divide sample weight by 1000 to convert to tonnes
fs = fs %>% 
  mutate(fraction_sample = weight_sample_T/TotalCatch_all_T)%>%
  filter(fraction_sample<=1) # you cannot have sample weights heavier than total catch, so remove those


# check how sample fraction differs by fishery
boxplot(fraction_sample~fishery_depthtarget,fs)
quantile(fs$fraction_sample,seq(0,1,0.001))


# offshore trawl has larger sample sizes
ggplot(fs, aes(x = fishery_depthtarget, y = fraction_sample)) + 
  geom_boxplot() +
  geom_jitter(width = 0.2, alpha = 0.1) +
  stat_summary(fun.y=mean, geom="point", size=4,col="red",position = position_dodge(width = 0.75),show.legend =FALSE) +
  stat_summary(aes(label = round(..y..,digits = 2)),fontface = "bold",fun.y=mean,size=9,geom="text", col="red",position = position_dodge(width = 0.75),show.legend =FALSE,vjust=-1) +
  custom_theme()+
  ggtitle("Fraction of the catch sampled by Observers",
          subtitle = "By fishing sector")+
  ylab("Fraction sampled")+
  xlab("")+
  theme(plot.title = element_text(hjust = 0,size = 30),
        plot.subtitle = element_text(hjust = 0,size = 25),
        axis.text.x =element_text(size = 20),
        axis.text.y =element_text(size = 20),
        axis.title.y =element_text(size = 20))+
  scale_x_discrete(labels = c(
    "inshore_trawl" = "Inshore trawls",
    "offshore_trawl" = "Offshore trawls"
  )) 
ggsave(file.path(dirs$prep, "fractionsampled.jpg"),
       width = 15, height = 8, dpi = 600, units = "in", bg = "white", limitsize = FALSE)


# ---- Extrapolate species totals per drag from unsorted samples ---------------

# Compute total catch (estimated) of each species in total trawl #### 
# unsorted
wspp <- unsorted %>%
  filter(drag_ID %in% fs$drag_ID) %>%                          # Keep aligned drags
  left_join(fs %>% select(drag_ID, weight_sample, fraction_sample),
            by = "drag_ID") %>%                                # Add sampling fraction
  mutate(totalweight_spp = Weight / fraction_sample,           # Extrapolate weight
         totalnumber_spp = Number / fraction_sample)           # Extrapolate number

# ---- Standardise species codes for key taxa (guard for genus/scientific names) -

wspp$Genus = toupper(wspp$Genus) # add species code for hake

wspp = wspp %>%
  mutate(species_code = ifelse(Genus == "MERLUCCIUS","HAKE",species_code))%>%
  mutate(species_code = ifelse(Genus == "GENYPTERUS","KKLP",species_code))%>%
  mutate(species_code = ifelse(Genus == "LOPHIUS","MONK",species_code))%>%
  mutate(species_code = ifelse(Genus == "TRACHURUS","HMKC",species_code))%>%
  mutate(species_code = ifelse(Genus == "ZEUS","JDRY",species_code))%>%
  mutate(species_code = ifelse(Genus == "LEPIDOPUS","BTSN",species_code))%>%
  mutate(species_code = ifelse(Genus == "BRAMA","APMF",species_code))%>%
  mutate(species_code = ifelse(Genus == "CHELIDONICHTHYS","GURN",species_code))%>%
  mutate(species_code = ifelse(Genus == "OCTOPUS","OCTOPU",species_code))%>%
  mutate(species_code = ifelse(species_scientific == "AUSTROGLOSSUS MICROLEPIS","ECSOLE",species_code))%>%
  mutate(species_code = ifelse(species_scientific == "AUSTROGLOSSUS PECTORALIS","WCSOLE",species_code))%>%
  mutate(species_code = ifelse(species_scientific == "HELICOLENUS DACTYLOPTERUS","JCPV",species_code))
 

# ---- Quick hake sanity plot --------------------------------------------------
# always check with hake as it should always be a clean pattern
# this is actually a result but checking here in case
wspp %>%
  mutate(fishery_depthtarget = ifelse(fishery_depthtarget == "inshore_trawl","Inshore trawl","Offshore trawl"))%>%
 # filter(species_code %in% sharkspp_commercial_code)%>%
  filter(species_code == "HAKE")%>% # change as needed
  ggplot(aes(x = as.factor(year),y = totalweight_spp/1000))+
  geom_boxplot()+
  #facet_wrap(~species_code,scales = "free_y")+
  custom_theme()+
  ylab("Drag catch (Tonnes)")+
  xlab("")+
  ggtitle("Estimated total drag catch of hake (Merluccius spp.)", subtitle = "From unsorted observer samples")+
  theme(plot.title = element_text(hjust =0,size =25),
        plot.subtitle = element_text(hjust =0,size =20),
        strip.text = element_text(size =20),
        axis.text.x = element_text(angle = 90))+
  facet_wrap(~fishery_depthtarget)+
  scale_y_continuous(breaks = seq(0,35,5),minor_breaks = seq(0,35,1))
ggsave(file.path(dirs$prep, "catch_estimate_hake.jpg"),
       width = 15, height = 8, dpi = 600, units = "in", bg = "white", limitsize = FALSE)


# ---- Summarise to species-by-drag table -------------------------------------
wspp_summarised = wspp %>%  
  group_by(drag_ID,species_code,species_scientific,year,GRID_ID,fishery_depthtarget) %>% 
  summarise(speciesweight_kg = sum(totalweight_spp,na.rm = T),
            speciesnumber = sum(totalnumber_spp,na.rm = T))%>%
  ungroup()%>%
  # specify sample type
  mutate(Sample_type = "U")


# ---- Attach sampling details to species-by-drag table -------------------------------------
wspp_summarised = wspp_summarised %>% left_join(fs)
#wspp_both = full_join(wspp_summarised,lb_weights_joined)
wspp_both = wspp_summarised

# ---- Final select and write --------------------------------------------------

# keep only what was computed in this script (makes things easier)
wspp_both = wspp_both %>%
  select(drag_ID,fishing_duration_min,species_code,species_scientific,speciesweight_kg,speciesnumber,Sample_type,weight_sample_T,fraction_sample)

# save
write.csv(wspp_both,file.path(dirs$prep, "observerweight_estimates.csv"),row.names = F)




# LARGE BYCATCH STUFF BELOW PARKED AND IRRELEVANT FOR THIS ANALYSIS AT THE MOMENT ####
# ---- Large bycatch (LB) weights: join codes and metadata --------------------
lb_weights = read.csv(file.path(dirs$cleaning, "lb_withweight.csv"))
lb_weights$drag_ID = paste0(lb_weights$TRIP_ID,"_",lb_weights$TRAWL_NO) # create drag id
lb_weights = lb_weights %>% 
  group_by(drag_ID,SPECIES_SCIENTIFIC)%>% # get weight by species, ignore number caught
  summarise(speciesweight_kg = sum(WEIGHT_KG,na.rm=T),
            speciesnumber = n())%>%
  ungroup()
colnames(lb_weights)[2] = c("species_scientific")
codes = unsorted %>% # get codes from full observer dataset
  group_by(species_scientific,species_code)%>%
  summarise()%>%
  filter(!is.na(species_code))%>%
  ungroup()
lb_weights = left_join(lb_weights,codes) # assigne to large bycatch
lb_weights = lb_weights %>% # fill where missing
  mutate(species_code = ifelse(species_scientific == "ALOPIAS VULPINUS","SHRK",
                               ifelse(species_scientific %in% c("DEANIA CALCEA","SQUALUS MEGALOPS"),"DGSH",species_code
                               )))
rm(codes)
# add sample type
lb_weights$Sample_type = "LB"
# get year, grid id and fishery type
deets = unique(observer[,c("drag_ID","year","GRID_ID","fishery_depthtarget","species_scientific","TotalCatch_all_T","fishing_duration_min","drag_distance_km")])
lb_weights_joined = left_join(lb_weights,deets)
lb_weights_joined = lb_weights_joined %>% filter(!is.na(fishing_duration_min))
rm(deets)
