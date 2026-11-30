################################################################################
#### Figures 7-8 -- catch frequency by observer sampling strategy
################################################################################
#
# Fig 7: soupfin shark; Fig 8: skates and rays. Unsorted, small discard and large discard samples.
#
# OUTPUT: OUTPUTS/paper_figures/Figure_7*.png, Figure_8*.png
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

library(dplyr)
library(ggplot2)
library(tidyr)
library(egg)


# data
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))

# plotting function with custom theme ####
source("R/00_plot_theme.R")
# plotting function with custom theme ####

ndrags_total = observer %>%
  filter(year >2017 & fishery_depthtarget == "inshore_trawl" | year >2007 & fishery_depthtarget == "offshore_trawl")%>%
  mutate(Sample_type = ifelse(Sample_type == "S","D",Sample_type))%>%
  group_by(Sample_type,year,fishery_depthtarget)%>%
  summarise(ndrags = n_distinct(drag_ID))%>%
  ungroup()

ndrags_catch = observer %>%
  filter(year >2017 & fishery_depthtarget == "inshore_trawl" | year >2007 & fishery_depthtarget == "offshore_trawl")%>%
  mutate(Sample_type = ifelse(Sample_type == "S","D",Sample_type))%>%
  # sharks all in one
  mutate(species_code = ifelse(species_code %in% c("DGSH","SFSH","HNSH"),"SHRK",species_code))%>%
  # get per drag, which species are caught through which sample type and fishery
  group_by(drag_ID,year,species_code,Sample_type,fishery_depthtarget)%>%
  summarise(weight = sum(Weight,na.rm=T),
            Number = sum(Number,na.rm = T))%>%
  ungroup()%>%
  # keep weight or number >0
  filter(weight>0 | Number>0)%>%
  group_by(year,species_code,Sample_type,fishery_depthtarget)%>%
  summarise(npresent_drags = n_distinct(drag_ID))%>%
  ungroup()%>%
  filter(!is.na(species_code))

ndrags_catch_speciespsecific = observer %>%
  filter(year >2017 & fishery_depthtarget == "inshore_trawl" | year >2007 & fishery_depthtarget == "offshore_trawl")%>%
  mutate(Sample_type = ifelse(Sample_type == "S","D",Sample_type))%>%
  # sharks all in one
  #mutate(species_code = ifelse(species_code %in% c("DGSH","SFSH","HNSH"),"SHRK",species_code))%>%
  # get per drag, which species are caught through which sample type and fishery
  group_by(drag_ID,year,species_code,Sample_type,fishery_depthtarget)%>%
  summarise(weight = sum(Weight,na.rm=T),
            Number = sum(Number,na.rm = T))%>%
  ungroup()%>%
  # keep weight or number >0
  filter(weight>0 | Number>0)%>%
  mutate(presence = 1)%>%
  group_by(year,species_code,Sample_type,fishery_depthtarget)%>%
  summarise(npresent_drags = sum(presence))%>%
  ungroup()%>%
  filter(!is.na(species_code))

# join them
obs_catchfrequ = ndrags_total %>%
  left_join(ndrags_catch)%>%
  mutate(perc = (npresent_drags/ndrags)*100)%>%
  mutate(Sample_type = factor(Sample_type, levels = c("U","D","LB")))
 
obs_catchfrequ_species = ndrags_total %>%
  left_join(ndrags_catch_speciespsecific)%>%
  mutate(perc = (npresent_drags/ndrags)*100)


# PLOT
p = obs_catchfrequ %>%
  filter(species_code %in% c("SHRK","RAJIDE","SJSH"))%>%
  mutate(species_code = factor(species_code,levels = c("SHRK","RAJIDE","SJSH")))%>%
  group_by(Sample_type,fishery_depthtarget,species_code)%>%
  summarise(meanperc = mean(perc,na.rm = T),
            sd = sd(perc,na.rm = T))%>%
  ungroup()%>%
  pivot_wider(names_from = Sample_type,values_from = meanperc:sd,values_fill = 0)%>%
  pivot_longer(3:8,names_to = c(".value","Sampletype"),values_to = "perc", names_sep = "_")%>%
  mutate(Sampletype = factor(Sampletype,levels = c("U","D","LB")))%>%
  ggplot(aes(y = meanperc,x = species_code,fill = Sampletype))+
  geom_col(position = position_dodge(),colour = "black")+
  geom_errorbar(
      aes(ymin = meanperc - sd, ymax = meanperc + sd,x = species_code, group = Sampletype ),
      colour = "black",
      width = 0.2,                             # 👈 this controls cap width
      position = position_dodge(0.9),
      )+
  facet_wrap(~fishery_depthtarget+species_code,scales = "free",nrow=2)+
  custom_theme()+
  #scale_y_continuous(breaks = seq(0,100,20),minor_breaks  = seq(0,100,1))+
  ylab("")+
  xlab("")+
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0,size = 25),
        strip.text = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(size = 15),
        axis.title.y = element_text(size = 25),
        panel.border = element_rect(fill = NA))+
  scale_fill_manual(values = c("#af8017","#c95b13","#8d1588"))
tag_facet(p,open = "", close = "", tag_pool = LETTERS)
ggsave(file.path(dirs$figures, "Figure_7_soupfin_sampling_strategies.png"),  width = 10, height = 5,dpi = 600,units = "in", bg = "white", limitsize = FALSE)

obs_catchfrequ %>%
  filter(species_code %in% c("SHRK","RAJIDE","SJSH"))%>%
  mutate(species_code = factor(species_code,levels = c("SHRK","RAJIDE","SJSH")))%>%
  group_by(Sample_type,fishery_depthtarget,species_code)%>%
  summarise(meanperc = mean(perc,na.rm = T),
            sd = sd(perc,na.rm = T))%>%
  ungroup()%>%
  pivot_wider(names_from = Sample_type,values_from = meanperc:sd,values_fill = 0)%>%
  pivot_longer(3:8,names_to = c(".value","Sampletype"),values_to = "perc", names_sep = "_")%>%
  mutate(Sampletype = factor(Sampletype,levels = c("U","D","LB")))
  

# by species
obs_catchfrequ_species %>%
  #filter(species_code %in% c("DGSH","HNSH","SFSH"))%>%
  #mutate(species_code = factor(species_code,levels = c("SHRK","RAJIDE","SJSH")))%>%
  group_by(Sample_type,fishery_depthtarget,species_code)%>%
  summarise(meanperc = mean(perc,na.rm = T),
            sd = sd(perc,na.rm = T))%>%
  ungroup()%>%
  pivot_wider(names_from = Sample_type,values_from = meanperc:sd,values_fill = 0)%>%
  pivot_longer(3:8,names_to = c(".value","Sampletype"),values_to = "perc", names_sep = "_")%>%
  mutate(Sampletype = factor(Sampletype,levels = c("LB","D","U")))%>%
  filter(!is.na(species_code))%>%
  ggplot(aes(y = meanperc,x = species_code,fill = Sampletype))+
  geom_col(position = position_dodge(),colour = "black")+
  geom_errorbar(
    aes(ymin = meanperc - sd, ymax = meanperc + sd,x = species_code, group = Sampletype ),
    colour = "black",
    width = 0.2,                             
    position = position_dodge(0.9),
  )+
  facet_wrap(~fishery_depthtarget,scales = "free",nrow=2)+
  custom_theme()+
  scale_y_continuous(breaks = seq(0,100,20))+
  ylab("")+
  xlab("")+
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0,size = 25),
        #strip.text = element_blank(),
       # axis.text.x = element_blank(),
        axis.text.y = element_text(size = 15), 
        axis.title.y = element_text(size = 25),
        panel.border = element_rect(fill = NA))+
  scale_fill_manual(values = c("#af8017","#c95b13","#8d1588"))
ggsave(file.path(dirs$diag, "figure_7_8_test.png"),  width = 10, height = 5,dpi = 600,units = "in", bg = "white", limitsize = FALSE)

df_complete <- look %>%
  complete(
    year = 2008:2024,                              # all years
    fishery_depthtarget = c("inshore_trawl", "offshore_trawl"),            # both sectors
    species_code = c("DGSH", "RAJIDE", "SFSH","HNSH","SHRK","SJSH"),    # your three species codes
    Sample_type = c("U","D","LB"),               # three sample types
    fill = list(perc = 0)                          # if missing, perc = 0
  )

p = obs_catchfrequ_species %>%
  filter(!is.na(species_code))%>%
  select(!npresent_drags)%>%
  select(!ndrags)%>%
  complete(
    year = 2008:2024,                              # all years
    fishery_depthtarget = c("inshore_trawl", "offshore_trawl"),            # both sectors
    species_code = c("DGSH", "RAJIDE", "SFSH","HNSH","SHRK","SJSH"),    # your three species codes
    Sample_type = c("U","D","LB"),               # three sample types
    fill = list(perc = 0)                          # if missing, perc = 0
  )%>%
  mutate(Sample_type = factor(Sample_type,levels = c("U","D","LB")))%>%
  arrange(year)%>%
  filter(species_code == "RAJIDE")%>%
  #filter(year >= 2022 & Sample_type == "LB" | 
  #         year >= 2008 & fishery_depthtarget == "offshore_trawl" & Sample_type %in% c("D","U")| 
  #         year >= 2018 & fishery_depthtarget == "inshore_trawl"& Sample_type %in% c("D","U") )%>%
  ggplot(aes(y = perc,x = year,colour = Sample_type,fill = Sample_type))+
  geom_col(position = position_dodge(),width = 0.6,colour = "black",linewidth = 0.2)+
  #geom_point()+
  facet_wrap(~fishery_depthtarget,nrow=2)+
  custom_theme()+
  scale_y_continuous(minor_breaks = seq(0,100,10))+
  ylab("")+
  xlab("")+
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0,size = 25),
        strip.text = element_blank(),
        #axis.text.x = element_blank(),
        axis.text.y = element_text(size = 15), 
        axis.title.y = element_text(size = 25),
        panel.border = element_rect(fill = NA))+
  scale_fill_manual(values = c("#C79A3E","#c95b13","#8d1588"))+
scale_colour_manual(values = c("#C79A3E","#c95b13","#8d1588"))
tag_facet(p,open = "", close = "", tag_pool = LETTERS)
ggsave(file.path(dirs$figures, "Figure_8_rays_sampling_strategies.png"),  width = 10, height = 5,dpi = 600,units = "in", bg = "white", limitsize = FALSE)
