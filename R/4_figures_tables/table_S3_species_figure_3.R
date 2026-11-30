################################################################################
#### Table S3 (and the numbers for Figure 3) -- species recorded by observers
################################################################################
#
# Catch frequency per species across all three sampling strategies; Figure 3 was drawn in Canva from these numbers.
#
# OUTPUT: OUTPUTS/paper_tables/Table_S3_species.docx, Figure_3_order_frequency.csv
#
# Run from the repository folder (ICES_catch_paper); paths are set in R/00_config.R
################################################################################

source("R/00_config.R")

# plotting function with custom theme ####
source("R/00_plot_theme.R")
# plotting function with custom theme ####


#### Packages ####
library(dplyr)
library(ggplot2)
library(tidyr)
library(readxl)
library(stringr)
library(gt)
library(flextable)
#### Packages ####


# Data ####
commercial = read.csv(file.path(dirs$cleaning, "commercialtrawl_cleaned_part3.csv"))
observer = read.csv(file.path(dirs$cleaning, "observertrawl_cleaned_part3.csv"))
master = read_xlsx(reference("species_master"),1)
master = master[,c("Species_common","SPECIES_SCIENTIFIC","STATUS")]
# Data ####


#### Formatting #### 
colnames(master) = toupper(colnames(master))
colnames(observer) = toupper(colnames(observer))
#### Formatting #### 


# species table for observer ####
totaldrags_inshore = observer %>%
  filter(FISHERY_DEPTHTARGET == "inshore_trawl")%>%
  filter(YEAR>=2018)
totaldrags_inshore = n_distinct(totaldrags_inshore$DRAG_ID)
totaldrags_offshore = observer %>%
  filter(FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  filter(YEAR>=2008)
totaldrags_offshore = n_distinct(totaldrags_offshore$DRAG_ID)

table_obs_grouped = observer %>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  mutate(type = ifelse(SPECIES_CODE == "RAJIDE","Skates and Rays",ifelse(SPECIES_CODE == "SJSH","Chimaera","Sharks")))%>%
  group_by(DRAG_ID,ORDER,FISHERY_DEPTHTARGET)%>%
  summarise()%>%
  group_by(ORDER,FISHERY_DEPTHTARGET)%>%
  summarise(ndrags = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  mutate(perc = ifelse(FISHERY_DEPTHTARGET == "inshore_trawl",(ndrags/totaldrags_inshore)*100,(ndrags/totaldrags_offshore)*100))
# Figure 3 numbers: % of observed hauls with each order (drawn in Canva from this file)
save_csv(table_obs_grouped %>%
           transmute(order = ORDER,
                     sector = ifelse(FISHERY_DEPTHTARGET == "inshore_trawl", "Inshore", "Offshore"),
                     n_hauls_with_order = ndrags,
                     catch_frequency_pct = round(perc, 2)) %>%
           arrange(sector, desc(catch_frequency_pct)),
         dirs$tables, "Figure_3_order_frequency.csv")

table_obs = observer %>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  mutate(type = ifelse(SPECIES_CODE == "RAJIDE","Skates and Rays",ifelse(SPECIES_CODE == "SJSH","Chimaera","Sharks")))%>%
  group_by(type,SPECIES_SCIENTIFIC,ORDER,FISHERY_DEPTHTARGET)%>%
  summarise(ndrags = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  mutate(perc = ifelse(FISHERY_DEPTHTARGET == "inshore_trawl",(ndrags/totaldrags_inshore)*100,(ndrags/totaldrags_offshore)*100))%>%
  left_join(master)%>%
  mutate(STATUS = factor(
    STATUS, 
    levels = c("CR","EN","VU","NT","LC","DD")))%>%
  # Reorder table: Threatened species first, then most caught species
  arrange(type,ORDER, SPECIES_SCIENTIFIC)
table_obs$SPECIES_SCIENTIFIC = str_to_sentence(table_obs$SPECIES_SCIENTIFIC)
# species table for observer ####

# Define IUCN Red List colors ####
iucn_colors <- c(
  "Least Concern" = "darkgreen", # Green for Least Concern
  "Near Threatened" = "lightgreen", # Yellow for Near Threatened
  "Vulnerable" = "yellow", # Gold for Vulnerable
  "Endangered" = "orange", # Orange for Endangered
  "Critically Endangered" = "red", # Red for Critically Endangered
  "Extinct" = "#000000", # Black for Extinct
  "Data Deficient" = "#A9A9A9"  # Gray for Data Deficient
)
# Define IUCN Red List colors ####

# bar graph showing number of species caught by red list status ####
levels(table_obs$STATUS) <- c("Critically Endangered","Endangered", "Vulnerable","Near Threatened", "Least Concern", "Data Deficient")

table_obs %>%
  filter(!is.na(STATUS))%>%
  group_by(STATUS,FISHERY_DEPTHTARGET)%>%
  summarise(n_species = n_distinct(SPECIES_SCIENTIFIC))%>%
  ggplot(aes(x = n_species,y = STATUS))+
  geom_col(aes(fill=STATUS))+
  scale_fill_manual(values = iucn_colors)+
  custom_theme()+
  xlab("Number of shark and ray species")+
  ylab("")+
  facet_grid(~FISHERY_DEPTHTARGET)+
  theme(axis.title.x = element_text(hjust = 0.1,size = 18),
        axis.text.y = element_blank(),
        plot.title = element_text(hjust = 0,size = 20),
        plot.subtitle = element_text(hjust = 0,size = 20),
        legend.position = "none")+
  scale_x_continuous(minor_breaks = seq(0,20,1))
ggsave(file.path(dirs$diag, "iucn_status.png"),  width = 10, height = 5, dpi = 600, units = "in", bg = "white", limitsize = FALSE)
# bar graph showing number of species caught by red list status ####


# some numbers
unique(table_obs$ORDER) # 8 orders
table_obs %>%
  filter(STATUS %in% c("Critically Endangered","Endangered","Vulnerable"))


# format table nicely
table_obs$value = paste0(table_obs$ndrags," (", round(table_obs$perc,2),"%)")
table_obs$ndrags = NULL
table_obs$perc = NULL
table_obs = table_obs %>%
  pivot_wider(names_from = FISHERY_DEPTHTARGET,values_from = value,values_fill = "0")


# Define custom order
custom_order <- c(
  "Chimaeriformes",                    # Chimaeras first
  "Carcharhiniformes","Hexanchiformes", "Lamniformes", "Pristiophoriformes","Squaliformes",  # Sharks
  "Myliobatiformes", "Rajiformes", "Torpediniformes"                     # Rays
)

# Replace NA common names with ""
table_obs$STATUS = as.character(table_obs$STATUS)
table_obs_clean <- table_obs %>%
  mutate(
    SPECIES_COMMON = ifelse(is.na(SPECIES_COMMON), "-", SPECIES_COMMON),
    STATUS = ifelse(is.na(STATUS), "-", STATUS),
    ORDER = factor(ORDER, levels = custom_order)
  ) %>%
  arrange(ORDER, SPECIES_SCIENTIFIC)


# clean table
gt_table = table_obs_clean %>%
  select(ORDER, SPECIES_SCIENTIFIC, SPECIES_COMMON, STATUS, inshore_trawl, offshore_trawl) %>%
  gt(groupname_col = "ORDER") %>%
  cols_label(
    SPECIES_SCIENTIFIC = "Scientific name",
    SPECIES_COMMON = "Common name",
    STATUS = "Status",
    inshore_trawl = md(paste0("Inshore trawls<br>2018–2024<br>(n = ", totaldrags_inshore, ")")),
    offshore_trawl = md(paste0("Offshore trawls<br>2008–2024<br>(n = ", totaldrags_offshore, ")"))
  ) %>%
  fmt_markdown(columns = vars(SPECIES_SCIENTIFIC)) %>%
  tab_options(
    table.font.names = "Arial",
    row.striping.background_color = "#F9F9F9",
    table.width = pct(100),
    heading.align = "left"
  )%>%
  # 🔵 BOLD AND CENTER HEADER ROW
  tab_style(
    style = list(
      cell_text(weight = "bold", align = "center")
    ),
    locations = cells_column_labels(everything())
  ) %>%
  
  # 🔵 BOLD AND CENTER GROUP LABELS (ORDER)
  tab_style(
    style = list(
      cell_text(align = "center")
    ),
    locations = cells_row_groups()
  )
gtsave(gt_table, file.path(dirs$tables, "Table_S3_species.docx"))

#### Extra numbers quoted in the text (printed to the console, not saved) ####
# species by sampling protocol
# you also need to get percetnages here or doesnt mean much
look = observer %>%
  mutate(SAMPLE_TYPE = ifelse(SAMPLE_TYPE == "S","D",SAMPLE_TYPE))%>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  group_by(FISHERY_DEPTHTARGET,SAMPLE_TYPE)%>%
  mutate(ndrags_sampletype = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  group_by(SAMPLE_TYPE,ndrags_sampletype,FISHERY_DEPTHTARGET,ORDER,SPECIES_SCIENTIFIC)%>%
  summarise(ndrags = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  mutate(perc = (ndrags/ndrags_sampletype)*100)%>%
  select(SAMPLE_TYPE,FISHERY_DEPTHTARGET,ORDER,SPECIES_SCIENTIFIC,perc)%>%
  pivot_wider(names_from = SAMPLE_TYPE,values_from = perc)

look2 = observer %>%
  mutate(SAMPLE_TYPE = ifelse(SAMPLE_TYPE == "S","D",SAMPLE_TYPE))%>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  group_by(FISHERY_DEPTHTARGET,SAMPLE_TYPE)%>%
  mutate(ndrags_sampletype = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  group_by(SAMPLE_TYPE,ndrags_sampletype,FISHERY_DEPTHTARGET,ORDER,DRAG_ID)%>%
  summarise()%>%
  group_by(SAMPLE_TYPE,ndrags_sampletype,FISHERY_DEPTHTARGET,ORDER)%>%
  summarise(ndrags = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  mutate(perc = (ndrags/ndrags_sampletype)*100)%>%
  select(SAMPLE_TYPE,FISHERY_DEPTHTARGET,ORDER,perc)%>%
  pivot_wider(names_from = SAMPLE_TYPE,values_from = perc)


look = observer %>%
  mutate(SAMPLE_TYPE = ifelse(SAMPLE_TYPE == "S","D",SAMPLE_TYPE))%>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  group_by(FISHERY_DEPTHTARGET,SAMPLE_TYPE)%>%
  mutate(ndrags_sampletype = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  group_by(SAMPLE_TYPE,ndrags_sampletype,FISHERY_DEPTHTARGET,ORDER,SPECIES_SCIENTIFIC)%>%
  summarise(ndrags = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  mutate(perc = (ndrags/ndrags_sampletype)*100)%>%
  select(SAMPLE_TYPE,FISHERY_DEPTHTARGET,ORDER,SPECIES_SCIENTIFIC,perc)%>%
  pivot_wider(names_from = c(FISHERY_DEPTHTARGET,SAMPLE_TYPE),values_from = perc,values_fill = 0)
look$SPECIES_SCIENTIFIC = str_to_sentence(look$SPECIES_SCIENTIFIC)

# for number manipulation
observer %>%
  mutate(SAMPLE_TYPE = ifelse(SAMPLE_TYPE == "S","D",SAMPLE_TYPE))%>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  group_by(FISHERY_DEPTHTARGET,SAMPLE_TYPE)%>%
  mutate(ndrags_sampletype = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  group_by(SAMPLE_TYPE,ndrags_sampletype,FISHERY_DEPTHTARGET,ORDER,SPECIES_SCIENTIFIC)%>%
  summarise(ndrags = n_distinct(DRAG_ID))%>%
  ungroup()%>%
  mutate(perc = (ndrags/ndrags_sampletype)*100)%>%
  select(SAMPLE_TYPE,FISHERY_DEPTHTARGET,ORDER,SPECIES_SCIENTIFIC,perc)%>%
  filter(perc>0)%>%
  group_by(SAMPLE_TYPE,SPECIES_SCIENTIFIC)%>%
  summarise()%>%
  mutate(presence = 1)%>%
  pivot_wider(names_from = SAMPLE_TYPE,values_from = presence,values_fill = 0)




look = observer %>%
  filter(CLASS %in% c("ELASMOBRANCHII","CHONDRICHTHYES","HOLOCEPHALI"))%>%
  filter(YEAR >= 2018 & FISHERY_DEPTHTARGET == "inshore_trawl" | YEAR >= 2008 & FISHERY_DEPTHTARGET == "offshore_trawl")%>%
  group_by(FISHERY_DEPTHTARGET,SPECIES_SCIENTIFIC,ORDER)%>%
  summarise(ndrags_sampletype = n_distinct(DRAG_ID))%>%
  pivot_wider(names_from = FISHERY_DEPTHTARGET,values_from = ndrags_sampletype,values_fill = 0)%>%
  filter(inshore_trawl ==0)
unique(look$ORDER)
