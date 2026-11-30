################################################################################
#### Data for the CPUE models
################################################################################
#
# Observer drags with vessel identity and covariates (year, month, depth, position).
#
# OUTPUT: OUTPUTS/2_data_prep/model_vessels.RDS (used by R/3_models)
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# Title: Nominal CPUE filtering and covariate prep for modeling
# Purpose: Build modeling datasets from nominal CPUE; add covariates; remove biased drags
# Inputs: matched_vessels.csv, cpue_all.csv, observertrawl_cleaned_part3.csv, commercialtrawl_cleaned_part3.csv
# Outputs: OUTPUTS/2_data_prep/{model_vessels.RDS, model_all.RDS, project_commercial_all.csv, project_commercial_vessel.csv}
# Owner: Nina Faure-Beaulieu


# ---- Setup outputs and theme -------------------------------------------------
source("R/00_plot_theme.R")                        # Provides custom_theme()


# ---- Read data ---------------------------------------------------------------
vessel_matches = read.csv(file.path(dirs$cleaning, "matched_vessels.csv"))
vessel_matches$Vessel_Name = as.factor(vessel_matches$Vessel_Name)
cpue_all = read.csv(file.path(dirs$prep, "cpue_all.csv"))
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
commercial = read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))


# ---- Build CPUE tables to model ---------------------------------------------

# Observer CPUE (kg/h) wide by species_code
cpue_obs_kgh = cpue_all %>%
  filter(record_type == "O")%>% # observer data
  select(-c(weight,fishing_duration_min,record_type,number,cpuenh))%>%
  tidyr::pivot_wider(names_from = species_code,values_from = cpuekgh)

# Commercial CPUE wide by species_code, drop structural zeros (-1) before aggregating
cpue_f = cpue_all %>%
  filter(record_type == "F")%>%
  filter(weight> -1)%>%
  select(drag_ID,year,species_code,cpuekgh)%>%
  pivot_wider(names_from = species_code,values_from = cpuekgh)

# ---- Add covariates ----------------------------------------------------------

# observer covariates
covariates = unique(observer[,c("drag_ID","Trip_ID","year","Vessel_Name","mean_depth","start_latitude","start_longitude","depth_calc","GRID_ID","month","fishing_duration_min","TotalCatch_all_T")])
cpue_obs_kgh = left_join(cpue_obs_kgh,covariates)
rm(covariates)

# Commercial covariates + vessel matches
covariates = unique(commercial[,c("drag_ID","fishery_depthtarget","vessel_number","start_latitude","start_longitude","start_date_mm","mean_depth","start_date_dd","depth_calc")])
colnames(covariates)[which(colnames(covariates) == "start_date_mm")] = "month"
covariates = left_join(covariates,vessel_matches)
cpue_f = left_join(cpue_f,covariates)
rm(covariates)

# ---- Covariate typing and derived factors -----------------------------------

# observer: turning relevant covariates to factors
cpue_obs_kgh <- cpue_obs_kgh %>%
  mutate(
    Vessel_Name = as.factor(Vessel_Name),                     # factor vessel
    season = dplyr::case_when(                                # season from month
      month %in% c(12, 1, 2) ~ "Sum",
      month %in% c(3, 4, 5)  ~ "Aut",
      month %in% c(6, 7, 8)  ~ "Win",
      TRUE                   ~ "Spr"
    ),
    month_f = as.factor(month),
    year_f  = as.factor(year),
    GRID_ID = as.factor(GRID_ID),
    depth_calc = as.factor(depth_calc),
    season = as.factor(season)
  )%>%
  # correcting depth bins
  # any depths greater than 600m are lumped into one "deep" category
  mutate(
    depth_calc = as.character(depth_calc),
    depth_calc = ifelse(mean_depth > 600, ">600", depth_calc),
    depth_calc = as.factor(depth_calc)
  )

# logbook: turning relevant covariates to factors
cpue_f <- cpue_f %>%
  mutate(
    season = dplyr::case_when(
      month %in% c(12, 1, 2) ~ "Sum",
      month %in% c(3, 4, 5)  ~ "Aut",
      month %in% c(6, 7, 8)  ~ "Win",
      TRUE                   ~ "Spr"
    ),
    # correcting depth bins
    # any depths greater than 600m are lumped into one "deep" category
    depth_calc = as.character(depth_calc),
    depth_calc = ifelse(mean_depth > 600, ">600", depth_calc),
    depth_calc = as.factor(depth_calc),
    Vessel_Name = as.factor(Vessel_Name),
    year_f = as.factor(year)
  )



# ---- Remove biased “elasmo-only” drags --------------------------------------
# this highlights drags where only sharks and rays were sampled
# this is bias and therefore removed
onlysharks = cpue_obs_kgh %>%
  pivot_longer(HAKE:SJSH)%>%
  mutate(catch_type = ifelse(name %in% c("SHRK","RAJIDE"),"elasmo","other"))%>%
  select(drag_ID,catch_type,value)%>%
  group_by(drag_ID,catch_type)%>%
  summarise(catch_w = sum(value))%>%
  group_by(drag_ID)%>%
  mutate(total = sum(catch_w))%>%
  ungroup()%>%
  mutate(perc_elasmo = (catch_w/total)*100)%>%
  filter(catch_type=="elasmo")%>%
  filter(perc_elasmo == 100)

# remove those trips
cpue_obs_kgh = cpue_obs_kgh %>%
  left_join(onlysharks)%>%
  filter()%>%
  filter(is.na(perc_elasmo))
cpue_obs_kgh$perc_elasmo = NULL
cpue_obs_kgh$catch_type = NULL
cpue_obs_kgh$catch_w = NULL
cpue_obs_kgh$total = NULL


# ---- Modeling datasets -------------------------------------------------------
model_vessels = cpue_obs_kgh %>% 
  filter(mean_depth<=1000)%>%
  filter(Vessel_Name %in% vessel_matches$Vessel_Name)%>%
  filter(year > 2013) # no vessel names before then

model_all = cpue_obs_kgh %>% 
  filter(mean_depth<=1000)%>%
  filter(year > 2007) # no shark data before then

cpue_f = cpue_f %>%
  filter(mean_depth<=1000)

cpue_f_v = cpue_f %>%
  filter(mean_depth<=1000)%>%
  filter(Vessel_Name %in% vessel_matches$Vessel_Name)%>%
  filter(year>2013)
cpue_f_v$Vessel_Name = as.factor(cpue_f_v$Vessel_Name)
cpue_f_v$year_f = as.factor(cpue_f_v$year)


# ---- Write modeling inputs ---------------------------------------------------
saveRDS(model_vessels,file.path(dirs$prep, "model_vessels.RDS"))
saveRDS(model_all,file.path(dirs$prep, "model_all.RDS"))
write.csv(cpue_f,file.path(dirs$prep, "project_commercial_all.csv"),row.names = F)
write.csv(cpue_f_v,file.path(dirs$prep, "project_commercial_vessel.csv"),row.names = F)


# ===== Exploratory diagnostics (optional) ============================

# assessing zero inflation ####
# get 0 percentage as a value
model_all %>%
  filter(mean_depth <= 100 & year > 2017 | mean_depth > 100)%>%
  dplyr::select(c(drag_ID,RAJIDE,SHRK,HAKE))%>%
  tidyr::pivot_longer(2:4)%>%
  mutate(value = ifelse(value == 0,"zero","not-zero"))%>%
  group_by(name,value)%>%
  summarise(count = n())%>%
  group_by(name)%>%
  mutate(total = sum(count))%>%
  ungroup()%>%
  mutate(perc = (count/total)*100)
# sharks: 88%
# rays: 94%

# Zero inflation plot for matched-vessel subset
model_vessel %>%
  #filter(mean_depth >= 100)%>%
  dplyr::select(c(RAJIDE,SHRK))%>%
  tidyr::pivot_longer(1:2)%>%
  ggplot() +
  geom_bar(aes(x = as.factor(value == 0),fill =name),width =0.5,position = position_dodge()) +
  labs(title = "Zero-inflation of CPUE Values",
       subtitle = "Unsorted sampling protocol (2014 - 2024)",
       x = "",
       y = "Number of drags")+
  custom_theme()+
  #annotate("text",x = 1,y = 14000,label = "94%\nzeros",color = "black",size = 6,fontface = "bold")+
  #annotate("text",x = 2,y = 14000,label = "88%\nzeros",color = "black",size = 6,fontface = "bold")+
  scale_x_discrete(labels = c("CPUE > 0", "CPUE of 0")) +
  scale_y_continuous(breaks = seq(0,21000,5000),minor_breaks = seq(0,21000,1000))+
  scale_fill_manual(values = c("darkblue","orange"),
                    labels = c("Skates and Rays","Sharks")
  )+
  theme(legend.title = element_blank(),
        legend.position = "bottom",
        legend.background = element_rect(),
        plot.title = element_text(hjust = 0,size = 25),
        plot.subtitle = element_text(hjust = 0,size = 25))
ggsave(file.path(dirs$prep, "zero_infl_plot.png"),
       width = 10, height = 7, dpi = 300)


# Positive skewness QQ plots (log on positives)
p2 = model_all %>%
  select(c(RAJIDE,SHRK))%>%
  tidyr::pivot_longer(1:2)%>%
  filter(value>0)%>%
  mutate(name = ifelse(name == "SHRK","Log-transformed Shark CPUE","Log-transformed Ray CPUE"))%>%
  #mutate(name = ifelse(name == "SHRK","Nominal Shark CPUE","Nominal Ray CPUE"))%>%
  mutate(value = log(value))%>%
  ggplot() +
  stat_qq(aes(color = name,sample=value)) + 
  stat_qq_line(aes(color = name,sample=value))+
  stat_qq(aes(color = name,sample=value)) + 
  stat_qq_line(aes(color = name,sample=value))+
  labs(
    #title = "Positive Skewness of CPUE Values",
    subtitle = "Nominal CPUE values",
    x = "Theoretical Quantiles",
    y = "Sample Quantiles")+
  custom_theme()+
  scale_color_manual(values = c("darkblue","orange"),
                     labels = c("Skates and Rays","Sharks")
  )+
  theme(legend.title = element_blank(),
        legend.position ="none")+
  facet_grid(~name)
p3 = grid.arrange(p1,p2,nrow=2)
ggsave(file.path(dirs$prep, "skewness_plot.png"),
       p2, width = 10, height = 5, dpi = 300)
rm(p1,p2,p3,temp)

# check spread of coordinates ####
model_vessels%>%
  filter(mean_depth<=1000)%>%
  ggplot() +
  #geom_point(aes(y = latitude_round, x = longitude_round,colour = depth_calc),alpha = 0.5,size = 0.5) +
  geom_point(aes(y = start_latitude, x = start_longitude,colour = depth_calc),alpha = 0.5,size = 0.5) +
  custom_theme()+
  ylab("")+
  xlab("")+
  scale_color_manual(
    values = c(
      "0-100" = "pink", 
      "100-200" = "red", 
      "200-300" = "orange", 
      "300-400" = "darkblue", 
      "400-500" = "lightblue",
      "500-600" = "purple",
      ">600" = "magenta"
    ))
# check spread of coordinates ####

# commercial fishery for some comparisons
# this is reasoning for filtering below 700m (99th) and above 50m (1st)
cpue_fishery = cpue_all %>% filter(record_type == "F")
cpue_fishery = cpue_fishery %>% left_join(unique(commercial[,c("drag_ID","mean_depth","depth_calc","start_date_mm","start_latitude","start_longitude")]))
quantile(cpue_fishery$mean_depth,seq(0,1,0.01))

# check when shark and ray records start
# this is the motivation to start from 2008
table(cpue_obs_kgh$depth_calc,cpue_obs_kgh$year)

# this shows why 0 to 100m isnt good prior to 2018 (<10)
# it also shows that 700m onwards is very sparse
cpue_obs_kgh %>%
  filter(mean_depth<700)%>%
  filter(mean_depth>100)%>%
  filter(year>2007)%>%
  group_by(depth_calc,year)%>%
  summarise(drags = n_distinct(drag_ID))%>%
  tidyr::pivot_wider(names_from = depth_calc,values_from = drags,values_fill = 0)%>%
  arrange(year)

# this graph is reasoning for removing depths shallower than 100m
# shark and ray data very sparse prior to 2015 so would deserve another model perhaps
cpue_obs_kgh%>%
  mutate(depth_calc = fct_reorder(depth_calc, -mean_depth, .fun = mean))%>%
  # filter( mean_depth<500)%>%
  #filter(depth_calc != "0-100")%>%
  #filter(year>2007)%>%
  group_by(year,depth_calc)%>%
  mutate(count_total = n_distinct(drag_ID))%>%
  ungroup()%>%
  mutate(RAJIDE = ifelse(RAJIDE>0,1,0))%>%
  mutate(SHRK = ifelse(SHRK>0,1,0))%>%
  group_by(year,count_total,depth_calc)%>%
  summarise(RAJIDE = sum(RAJIDE),
            SHRK = sum(SHRK))%>%
  tidyr::pivot_longer(RAJIDE:SHRK)%>%
  mutate(prop = value/count_total)%>%
  mutate(name = ifelse(name == "RAJIDE","Skates & Rays","Sharks"))%>%
  ggplot()+
  geom_path(aes(y = prop,x = year,colour = depth_calc,lty = depth_calc),lwd=0.8)+
  custom_theme()+
  facet_grid(~name)+
  theme(axis.text.x = element_text(angle =90,size = 10,vjust = 0.5))+
  scale_x_continuous(breaks = seq(2005,2024,2))+
 # ylab("# observed trawls")+
  ylab("Percent of trawls with shark/ray catches")+
  xlab("")+
  scale_color_manual(values = c("darkred","grey","grey","grey","grey","red","red"),name = "Depth")+
  scale_linetype_manual(values = c(1,2,3,4,5,6,7),name = "Depth")+
  #scale_y_continuous(minor_breaks  = seq(0,800,50),breaks = seq(0,800,100))+
  theme(axis.text.x = element_text(size = 18),
        axis.text.y = element_text(size = 18),
        axis.title.y = element_text(size = 18))
ggsave(file.path(dirs$prep, "obs_byspecies.png"), width = 10, height = 7, dpi = 300)  # Adjust width as needed

# need to check total catch estimate as this gretaly affects weight of individual species
cpue_obs_kgh %>%
  ggplot(aes(y = TotalCatch_all_T))+
  geom_boxplot()
quantile(cpue_obs_kgh$TotalCatch_all_T,seq(0,1,0.01))

# when do vessel names start? in 2014
  # but for more data we going to ignroe vessel name for now
cpue_obs_kgh %>%
  group_by(year)%>%
  summarise(nvessels = n_distinct(Vessel_Name))

# by season
cpue_obs_kgh%>%
  group_by(year,season)%>%
  summarise(count_total = n_distinct(drag_ID))%>%
  mutate(season = fct_relevel(season,"Aut","Win","Spr","Sum"))%>%
  ungroup()%>%
  ggplot()+
  geom_path(aes(y = count_total,x = year,colour = season),lwd=0.5)+
  custom_theme()+
  theme(axis.text.x = element_text(angle =90,size = 10,vjust = 0.5))+
  scale_x_continuous(breaks = seq(2005,2024,2))+
  # ylab("# observed trawls")+
  ylab("# observed trawls by season")+
  xlab("")+
  scale_color_manual(values = c("#D2691E", "#4682B4", "#32CD32", "#FFD700"))+
  theme(axis.text.x = element_text(size = 18),
        axis.text.y = element_text(size = 18),
        axis.title.y = element_text(size = 18))
ggsave(file.path(dirs$prep, "obs_byseason.png"), width = 10, height = 7, dpi = 300)  # Adjust width as needed

# by month
cpue_obs_kgh%>%
  group_by(year,month_f)%>%
  summarise(count_total = n_distinct(drag_ID))%>%
  #mutate(season = fct_relevel(season,"Aut","Win","Spr","Sum"))%>%
  ungroup()%>%
  ggplot()+
  geom_path(aes(y = count_total,x = year,colour = month_f,lty = month_f),lwd=0.5)+
  custom_theme()+
  theme(axis.text.x = element_text(angle =90,size = 10,vjust = 0.5))+
  scale_x_continuous(breaks = seq(2005,2024,2))+
  # ylab("# observed trawls")+
  ylab("# observed trawls by month")+
  xlab("")+
  scale_color_viridis_d()+
  theme(axis.text.x = element_text(size = 18),
        axis.text.y = element_text(size = 18),
        axis.title.y = element_text(size = 18))
ggsave(file.path(dirs$prep, "obs_byseason.png"), width = 10, height = 7, dpi = 300)  # Adjust width as needed

# by coordinates
cpue_obs_kgh%>%
  group_by(year,start_latitude,start_longitude,depth_calc,mean_depth)%>%
  summarise()%>%
  mutate(depth_calc = ifelse(mean_depth <= 100 ,"Inshore trawls (< 100m)","Offshore trawls (> 100m)"))%>%
  ungroup()%>%
  ggplot()+
  geom_sf(data = sa_coast) +
  geom_point(aes(y = start_latitude,x = start_longitude,colour = depth_calc),size = 0.4)+
  coord_sf(
    xlim = c(14.5, 26.5),
    ylim = c(-37, -30)
  )+
  custom_theme()+
  ylab("")+
  xlab("")+
  facet_wrap(~year)+
  scale_color_manual(values = c("orange","darkblue"),name = "")+
  theme(axis.text.x = element_text(size = 10),
        axis.text.y = element_text(size = 10),
        legend.position = "bottom")+
   scale_x_continuous(breaks = seq(14,26,3),labels = seq(14,26,3)) +
   scale_y_continuous(breaks = seq(-30,-37,-2), labels = seq(-30,-37,-2))
ggsave(file.path(dirs$prep, "obs_bymap.png"), width = 10, height = 10, dpi = 300)  # Adjust width as needed

# by drag catch
cpue_obs_kgh%>%
  ggplot()+
  geom_point(aes(y = TotalCatch_all_T,x = year))+
  custom_theme()+
  scale_x_continuous(breaks = seq(2005,2024,2))+
  ylab("Total drag catch (Tonnes)")+
  xlab("")+
  theme(axis.text.x = element_text(angle =90,size = 10,vjust = 0.5))+
  theme(axis.text.x = element_text(size = 18),
        axis.text.y = element_text(size = 18),
        axis.title.y = element_text(size = 18))

# vessel obs by year
cpue_obs_kgh$Vessel_Name_t = as.numeric(cpue_obs_kgh$Vessel_Name)
vtypes = cpue_obs_kgh %>%
  mutate(grounds = ifelse(mean_depth <= 100,"inshore","offshore"))%>%
  group_by(Vessel_Name)%>%
  mutate(total = n_distinct(drag_ID))%>%
  group_by(Vessel_Name,grounds,total)%>%
  summarise(bydepth = n_distinct(drag_ID))%>%
  mutate(prop = bydepth/total)%>%
  group_by(Vessel_Name)%>%
  filter(prop == max(prop))%>%
  ungroup()%>%
  select(grounds,Vessel_Name)

cpue_obs_kgh%>%
  filter(!is.na(Vessel_Name))%>%
  left_join(vtypes)%>%
  group_by(Vessel_Name)%>%
  mutate(nyears = n_distinct(year))%>%
  group_by(Vessel_Name_t,year,grounds,nyears)%>%
  summarise(ndrags = n_distinct(drag_ID))%>%
  mutate(Vessel_Name_t = as.factor(Vessel_Name_t))%>%
  ggplot()+
  # Add alternating background rectangles
 # geom_rect(data = data.frame(ymin = seq(1, 69, 2), ymax = seq(2, 70, 2)), 
  #          aes(ymin = ymin, ymax = ymax), 
   #         xmin = -Inf, xmax = Inf, 
    #        fill = "red", alpha = 0.3) +
  geom_point(aes(y = reorder(Vessel_Name_t,nyears),x = year,size = ndrags,colour = grounds))+
  custom_theme()+
  scale_x_continuous(breaks = seq(2014,2024,2),limits = c(2014,2024))+
  ylab("Individual vessels")+
  xlab("")+
  theme(axis.text.y = element_blank())+
  scale_color_manual(values = c("orange","darkblue"),name = "")

# (Exploratory checks of individual vessels' CPUE removed from the public version.)
