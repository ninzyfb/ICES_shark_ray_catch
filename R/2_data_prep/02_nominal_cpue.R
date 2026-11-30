################################################################################
#### Nominal CPUE (kg per hour)
################################################################################
#
# Nominal CPUE per drag for logbook and observer records; sharks grouped.
#
# OUTPUT: OUTPUTS/2_data_prep/cpue_all.csv, cpue_obs_byspecies.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# Title: Nominal CPUE (kg/h) for commercial and observer data
# Purpose: Compute drag-level nominal CPUE by species groups and by species
# Inputs: commercialtrawl_cleaned_part3.csv, observertrawl_cleaned_part3.csv, observerweight_estimates.csv
# Outputs: OUTPUTS/Q2_part2_nominalcpue/cpue_all.csv, OUTPUTS/Q2_part2_nominalcpue/cpue_obs_byspecies.csv
# Owner: Nina Faure Beaulieu


# ---- Packages -------------------------------------------------
library(dplyr)
library(tidyr)
library(readr)
library(fs)         


# ---- Setup outputs and theme -------------------------------------------------
source("R/00_plot_theme.R")                        # Provides custom_theme()


# ---- Load inputs -------------------------------------------------------------
commercial = read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
wspp_both = read.csv(file.path(dirs$prep, "observerweight_estimates.csv"))


# ---- CPUE inputs: prepare minimal drag-species tables ------------------------
# this requires drag id, catch weight or number and fishing time
# nice to simplify variables to keep for each drag

# Commercial: sum weight per drag-year-species
cpue_comms = commercial %>% 
  group_by(drag_ID,year,species_code,fishing_duration_min)%>%
  summarise(weight = sum(weight))%>%
  ungroup()

# Observer (lumped by species_code): sum lumped weight per drag-year-species
cpue_obs_lumped = wspp_both %>%
  left_join(unique(observer[,c("drag_ID","year")]))%>% # add year
  group_by(drag_ID,year,species_code,fishing_duration_min)%>%
  summarise(weight = sum(speciesweight_kg),
            number = sum(speciesnumber))%>%
  ungroup()

# Observer (lumped by species): sum species weight per drag-year-species
cpue_obs = wspp_both %>%
  left_join(unique(observer[,c("drag_ID","year")]))%>% # add year
  group_by(drag_ID,year,species_code,species_scientific,fishing_duration_min)%>%
  summarise(weight = sum(speciesweight_kg),
            number = sum(speciesnumber))%>%
  ungroup()


# ---- Recode species groups for comparability --------------------------------
keep_codes <- c("SHRK","RAJIDE","SJSH","MONK","HAKE","JCPV","KKLP","BTSN","HMKC","JDRY","APMF","OCTOPU")

cpue_comms <- cpue_comms %>%
  mutate(species_code = if_else(species_code %in% c("SFSH","HNSH","DGSH"), "SHRK", species_code),
         species_code = if_else(species_code %in% keep_codes, species_code, "bycatchother"))


cpue_obs_lumped <- cpue_obs_lumped %>%
  mutate(species_code = if_else(species_code %in% c("SFSH","HNSH","DGSH"), "SHRK", species_code),
         species_code = if_else(species_code %in% keep_codes, species_code, "bycatchother"))


# ---- Compute CPUE (kg/h and n/h) --------------------------------------------
# get total weight per code per drag
# since you have lumped sharks in one here, this will reduce the size of the dataframe
cpue_comms = cpue_comms %>%
  group_by(drag_ID,year,fishing_duration_min,species_code)%>%
  summarise(weight = sum(weight,na.rm=T))%>%
  ungroup()

cpue_obs_lumped = cpue_obs_lumped %>%
  group_by(drag_ID,year,fishing_duration_min,species_code)%>%
  summarise(weight = sum(weight,na.rm=T),
            number = sum(number,na.rm=T))%>%
  ungroup()

cpue_obs = cpue_obs %>%
  group_by(drag_ID,year,fishing_duration_min,species_scientific)%>%
  summarise(weight = sum(weight,na.rm=T),
            number = sum(number,na.rm=T))%>%
  ungroup()

# get cpue in kg/h
cpue_comms = cpue_comms %>%
  mutate(cpuekgh = weight/(fishing_duration_min/60))

cpue_obs_lumped = cpue_obs_lumped %>%
  mutate(cpuekgh = weight/(fishing_duration_min/60),
         cpuenh = number/(fishing_duration_min/60))

cpue_obs= cpue_obs %>%
  mutate(cpuekgh = weight/(fishing_duration_min/60),
         cpuenh = number/(fishing_duration_min/60))


# ---- Mark catch isssue zeros (commercial only) --------------------------------
# mark these for now
# you need to mark them to distinguish from the real 0s
cpue_comms = cpue_comms %>%
  mutate(weight = ifelse(weight==0,-1,weight))  # -1 denotes "recorded zero"


# ---- Widen to ensure every drag has columns for all groups -------------------
# pivot to ensure every drag has a value per species group
# pivot for weight and cpue values
cpue_comms = cpue_comms %>%
  pivot_wider(names_from = species_code,values_from = c(cpuekgh,weight),values_fill = 0)

cpue_obs_lumped = cpue_obs_lumped %>%
  pivot_wider(names_from = species_code,values_from = c(cpuekgh,weight,cpuenh,number),values_fill = 0)

cpue_obs = cpue_obs %>%
  pivot_wider(names_from = species_scientific,values_from = c(cpuekgh,weight,cpuenh,number),values_fill = 0)


# ---- Long format again for analysis/plotting --------------------------------
# now pivot back, ready to compare and plot
cpue_comms = cpue_comms %>%
  pivot_longer(cols = starts_with("cpuekgh_") | starts_with("weight_"),
               names_to = c(".value", "species_code"),
               names_sep = "_")

cpue_obs_lumped = cpue_obs_lumped %>%
  pivot_longer(cols = starts_with("cpuekgh_") | starts_with("weight_") | starts_with("cpuenh_")| starts_with("number_"),
               names_to = c(".value", "species_code"),
               names_sep = "_")

cpue_obs = cpue_obs %>%
  pivot_longer(cols = starts_with("cpuekgh_") | starts_with("weight_") | starts_with("cpuenh_")| starts_with("number_"),
               names_to = c(".value", "species_scientific"),
               names_sep = "_")

# every drag id has 13 rows: RAJIDE, SHRK, SJSH, hake, 8 important bycatch, bycatch lumped
table(cpue_comms$drag_ID)
table(cpue_obs_lumped$drag_ID)
table(cpue_obs$drag_ID) # 194 species

# ---- Record type variable -------------------------------------------------------
# specify record type
cpue_comms$record_type = "F"
cpue_obs_lumped$record_type = "O"
cpue_obs$record_type = "O"

# ---- Merge and write ---------------------------------------------------------
# all in one, i striped it of covariates for simplicity
cpue_all = full_join(cpue_comms,cpue_obs_lumped)

write.csv(cpue_all,file.path(dirs$prep, "cpue_all.csv"),row.names = F)
write.csv(cpue_obs,file.path(dirs$prep, "cpue_obs_byspecies.csv"),row.names = F)
rm(cpue_comms,wspp_both,cpue_obs_lumped)
