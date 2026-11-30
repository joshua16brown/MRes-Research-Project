### Master's Research Project R Script
#================================================
# 1. Install and activate the necessary packages
#================================================

install.packages(c("ggplot2", "tidyverse", "vegan", "lme4", "lmerTest", "glmmTMB", "corrplot",
                   "DHARMa", "performance", "broom.mixed", "ggrepel", "patchwork", "emmeans"))

library(ggplot2)
library(tidyverse)
library(vegan)
library(lme4)
library(lmerTest)
library(glmmTMB)
library(corrplot)
library(DHARMa)
library(broom.mixed)
library(ggrepel)
library(performance)
library(patchwork)
library(emmeans)

set.seed(123)

#==============================
# 2. Import and Check the Data
#==============================
#Import the data
master_data <- read.csv("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Data/raw_data_master.csv")
coral_disease_abundance_data  <- read.csv("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Data/coral_disease_abundance_data.csv", na = c("", "NA", "#DIV/0!"))
coral_disease_prevalence_data <- read.csv("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Data/coral_disease_prevalence_data.csv")
coral_disease_species_data <- read.csv("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Data/coral_disease_genus_data.csv")
water_quality_data_2024 <- read.csv("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Data/2024_water_quality_data.csv")

#Check master_data
View(master_data)
str(master_data)
summary(master_data)
names(master_data)

#Check coral_disease_abundance data
View(coral_disease_abundance_data)
str(coral_disease_abundance_data)
summary(coral_disease_abundance_data)
names(coral_disease_abundance_data)

#Check coral_disease_prevalence data
View(coral_disease_prevalence_data)
str(coral_disease_prevalence_data)
summary(coral_disease_prevalence_data)
names(coral_disease_prevalence_data)

#Check coral_disease_species data
View(coral_disease_species_data)
str(coral_disease_species_data)
summary(coral_disease_species_data)
names(coral_disease_species_data)

#Check 2024 water quality data
View(water_quality_data_2024)
str(water_quality_data_2024)
summary(water_quality_data_2024)
names(water_quality_data_2024)

#=================================================
# 2.1. Assign correct variable type to parameters
#=================================================

master_data$number_of_coral_colonies <- as.numeric(master_data$number_of_coral_colonies)
master_data$number_of_affected_colonies <- as.numeric(master_data$number_of_affected_colonies)
master_data$number_of_diseased_coral_colonies <- as.numeric(master_data$number_of_diseased_coral_colonies)
master_data$number_of_coral_with_reef_health_indicators <- as.numeric(master_data$number_of_coral_with_reef_health_indicators)
master_data$coral_disease_prevalence <- as.numeric(master_data$coral_disease_prevalence)
master_data$coral_disease_abundance <- as.numeric(master_data$coral_disease_abundance)
master_data$coral_colony_density <- as.numeric(master_data$coral_colony_density)

coral_disease_prevalence_data <- coral_disease_prevalence_data %>%
  mutate(across(ends_with("_prevalence"),as.numeric))

coral_disease_abundance_data <- coral_disease_abundance_data %>%
  mutate(across(ends_with("_abundance"), as.numeric))

#=========================================================
# 3. Define Parameters and Create Custom Labels for plots
#=========================================================
water_physical_parameters <- c(
  "pH", "salinity", "conductivity", "dissolved_oxygen")

water_chemical_parameters <- c(
  "orthophosphate_ppm", "n_nitrates_ppm", "nitrites_ppb", "ammonia_ammonium_ppm")

reef_disease <- c(
  "ulcerative_white_spots_count", "skeletal_eroding_band_count", "brown_band_disease", "black_band_disease",
  "yellow_band_disease", "white_syndrome_count")

reef_health_indicators <- c(
  "worm_infestation_count", "predation_count", "coral_killing_sponge_count", "growth_anomalies")

study_sites <- c("barefoot_jetty", "isaias_garden", "main_jetty", "manta_sandy", "west_arborek", "open_ocean")

nutrient_cols <- c(
  "n_nitrates_ppm", "orthophosphate_ppm", "ammonia_ammonium_ppm", "nitrites_ppb")

physical_cols <- c(
  "pH", "dissolved_oxygen", "salinity", "conductivity", "temperature")

ocean_cols <- c(
  "tide_height", "wind_speed", "depth")

disease_abundance_cols <- c(
  "ulcerative_white_spots_abundance", "skeletal_eroding_band_abundance", "bleaching_abundance", "white_syndrome_abundance", "brown_band_abundance",
  "black_band_abundance", "yellow_band_abundance", "worm_infestation_abundance", "coral_killing_sponge_abundance", "predation_abundance",
  "growth_anomalies_abundance")

disease_prevalence_cols <- c(
  "ulcerative_white_spots_prevalence", "skeletal_eroding_band_prevalence", "bleaching_prevalence",
  "white_syndrome_prevalence", "brown_band_prevalence", "black_band_prevalence", "yellow_band_prevalence",
  "worm_infestation_prevalence", "coral_killing_sponge_prevalence", "predation_prevalence", "growth_anomalies_prevalence")

disease_cols <- c(
  "ulcerative_white_spots", "skeletal_eroding_band", "bleaching", "white_syndrome", "brown_band", "black_band", "yellow_band",
  "worm_infestation", "coral_killing_sponge", "predation", "growth_anomalies")

custom_ocean_labels <- c(
  tide_height = "Tide Height", wind_speed = "Wind Speed", depth = "Depth")

nutrient_physical_cols <- c(
  "n_nitrates_ppm", "orthophosphate_ppm", "ammonia_ammonium_ppm",
  "pH", "dissolved_oxygen", "salinity", "conductivity", "temperature")

nutrient_physical_custom_labels <- c(
  pH = "pH", salinity = "Salinity (PSU)", conductivity = "Conductivity (mS)", dissolved_oxygen = "Dissolved Oxygen (mg/L)",
  temperature = "Temperature (°C)", ammonia_ammonium_ppm = "Ammonia / Ammonium (mg/L)", n_nitrates_ppm = "Nitrate as N (mg/L)",
  orthophosphate_ppm = "Orthophosphates (mg/L)", nitrites_ppb = "Nitrites (µg/L)")

custom_site_labels <- c(
  barefoot_jetty = "Barefoot Jetty", isaias_garden = "Isaia's Garden", main_jetty = "Main Jetty", manta_sandy = "Manta Sandy",
  west_arborek = "West Arborek", open_ocean = "Open Ocean")

custom_nutrient_labels <- c(
  ammonia_ammonium_ppm = "Ammonia / Ammonium (mg/L)", n_nitrates_ppm = "Nitrate as N (mg/L)", orthophosphate_ppm = "Orthophosphates (mg/L)",
  nitrites_ppb = "Nitrites (µg/L)")

custom_physical_labels <- c(
  pH = "pH", salinity = "Salinity (PSU)", conductivity = "Conductivity (mS)", dissolved_oxygen = "Dissolved Oxygen (mg/L)",
  temperature = "Temperature (°C)")

custom_disease_count_labels <- c(
  ulcerative_white_spots_count = "Ulcerative White Spots", skeletal_eroding_band_count = "Skeletal Eroding Band",
  white_syndrome_count = "White Syndrome", brown_band_disease = "Brown Band Disease", black_band_disease = "Black Band Disease",
  yellow_band_disease = "Yellow Band Disease", worm_infestation_count = "Worm Infestation", coral_killing_sponge_count = "Coral-Killing Sponge",
  predation_count = "Predation", bleaching_count = "Bleaching", growth_anomalies = "Growth Anomaly")

custom_disease_abundance_labels <- c(
  ulcerative_white_spots_abundance = "Ulcerative White Spots", skeletal_eroding_band_abundance = "Skeletal Eroding Band",
  white_syndrome_abundance = "White Syndrome", brown_band_abundance = "Brown Band Disease", black_band_abundance = "Black Band Disease", 
  yellow_band_abundance = "Yellow Band Disease", worm_infestation_abundance = "Worm Infestation", coral_killing_sponge_abundance = "Coral-Killing Sponge",
  predation_abundance = "Predation", bleaching_abundance = "Bleaching", growth_anomalies_abundance = "Growth Anomaly")

custom_disease_prevalence_labels <- c(
  ulcerative_white_spots_prevalence = "Ulcerative White Spots", skeletal_eroding_band_prevalence = "Skeletal Eroding Band",
  white_syndrome_prevalence = "White Syndrome", brown_band_prevalence = "Brown Band Disease", black_band_prevalence = "Black Band Disease", 
  yellow_band_prevalence = "Yellow Band Disease", worm_infestation_prevalence = "Worm Infestation", coral_killing_sponge_prevalence = "Coral-Killing Sponge",
  predation_prevalence = "Predation", bleaching_prevalence = "Bleaching", growth_anomalies_prevalence = "Growth Anomaly")

custom_disease_labels <- c(
  ulcerative_white_spots = "Ulcerative White Spots", skeletal_eroding_band = "Skeletal Eroding Band", white_syndrome = "White Syndrome",
  brown_band = "Brown Band Disease", black_band = "Black Band Disease", yellow_band = "Yellow Band Disease", worm_infestation = "Worm Infestation",
  coral_killing_sponge = "Coral-Killing Sponge", predation = "Predation", bleaching = "Bleaching", growth_anomalies = "Growth Anomaly")

custom_genus_disease_labels <- c(
  "Ulcerative White Spots" = "Ulcerative White Spots", "Skeletal Eroding Band" = "Skeletal Eroding Band",
  "White Syndrome" = "White Syndrome", "Brown Band Disease" = "Brown Band Disease", "Black Band Disease" = "Black Band Disease",
  "Yellow Band Disease" = "Yellow Band Disease", "Worm Infestation" = "Worm Infestation", "Coral Killing Sponge" = "Coral-Killing Sponge",
  "Predation" = "Predation", "Bleaching" = "Bleaching", "Growth Anomalies" = "Growth Anomaly")

custom_depth_labels <- c("5" = "5 Metres", "8" = "8 Metres")

comparison_labels <- c(
  pH = "pH",
  dissolved_oxygen = "Dissolved Oxygen (mg/L)",
  orthophosphate_ppm = "Orthophosphate (mg/L)",
  n_nitrates_ppm = "Nitrate as N (mg/L)",
  ammonia_ammonium_ppm = "Ammonia / Ammonium (mg/L)")

#===========================================
# 4. Summary Statistics and Basic Modelling
#===========================================
#===================================
# 4.1.1. Spatial Water Quality Data
#===================================
#Summary statistics for water quality data
master_data %>%
  select(all_of(water_chemical_parameters),
         all_of(water_physical_parameters), temperature, depth) %>%
  group_by(depth) %>%
  summarise(
    across(
      everything(),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        sd   = ~ sd(.x, na.rm = TRUE))))

#Nutrients by Site
nutrient_regulation_limits <- tibble(
  nutrient_parameters = c("n_nitrates_ppm", "orthophosphate_ppm", "ammonia_ammonium_ppm"),
  limit = c(0.06, 0.015, 0.02), limit_type = "Regulation limit")

nut_para_site_8 <- master_data %>%
  filter(depth == 8) %>%
  filter(!is.na(site)) %>%
  pivot_longer(
    cols = all_of(nutrient_cols), names_to = "nutrient_parameters", values_to = "value") %>%
  ggplot(aes(x = factor(site), y = value, fill = factor(site))) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_point(aes(colour = factor(site)),
             position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8), size = 1.5, alpha = 0.6) +
  geom_hline(data = nutrient_regulation_limits, aes(yintercept = limit, colour = limit_type), linetype = "dashed", linewidth = 1.2) +
  scale_colour_manual(name = " ", values = c(setNames(RColorBrewer::brewer.pal(length(unique(master_data$site)), "Set2"),
                                                      custom_site_labels), "Regulation limit" = "red")) +
  facet_wrap(~nutrient_parameters, scales = "free_y", labeller = as_labeller(custom_nutrient_labels)) +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", name = "Site", labels = custom_site_labels) +
  labs(title = "Nutrient Concentrations Across Study Sites",
       x = "", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5), axis.text.x = element_text(
    angle = 45,hjust = 1),legend.position = "bottom")

nut_para_site_8

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Nutrient Parameters by Site (8 Metres).png",
    width = 30, height = 30, units = 'cm', res = 300)
nut_para_site_8
dev.off()

nut_para_site_5 <- master_data %>%
  filter(depth == 5) %>%
  filter(!is.na(site)) %>%
  pivot_longer(
    cols = all_of(nutrient_cols), names_to = "nutrient_parameters", values_to = "value") %>%
  ggplot(aes(x = factor(site), y = value, fill = factor(site))) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_point(aes(colour = factor(site)),
             position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8), size = 1.5, alpha = 0.6) +
  geom_hline(data = nutrient_regulation_limits, aes(yintercept = limit, colour = limit_type), linetype = "dashed", linewidth = 1.2) +
  scale_colour_manual(name = " ", values = c(setNames(RColorBrewer::brewer.pal(length(unique(master_data$site)), "Set2"),
                                                      custom_site_labels), "Regulation limit" = "red")) +
  facet_wrap(~nutrient_parameters, scales = "free_y", labeller = as_labeller(custom_nutrient_labels)) +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", name = "Site", labels = custom_site_labels) +
  labs(title = "Nutrient Concentrations Across Study Sites",
       x = "", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5), axis.text.x = element_text(
    angle = 45,hjust = 1),legend.position = "bottom")

nut_para_site_5

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Nutrient Parameters by Site (5 Metres).png",
    width = 30, height = 30, units = 'cm', res = 300)
nut_para_site_5
dev.off()

#Plot Side by Side
nut_para_both <- master_data %>%
  filter(depth %in% c(5, 8), !is.na(site)) %>%
  pivot_longer(cols = all_of(nutrient_cols), names_to = "nutrient_parameters", values_to = "value") %>%
  ggplot(aes(x = factor(site), y = value, fill = factor(depth))) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_point(aes(colour = factor(depth)), position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8), size = 1.5, alpha = 0.6, show.legend = FALSE) +
  geom_hline(data = nutrient_regulation_limits, aes(yintercept = limit, linetype = limit_type), colour = "red", linewidth = 1.2) +
  scale_fill_brewer(palette = "Set2", name = "Depth", labels = c("5" = "5 m", "8" = "8 m")) +
  scale_colour_brewer(palette = "Set2") +
  scale_linetype_manual(name = " ", values = "dashed") +
  facet_wrap(~nutrient_parameters, scales = "free_y", labeller = as_labeller(custom_nutrient_labels)) +
  scale_x_discrete(labels = custom_site_labels) +
  labs(title = "Nutrient Concentrations Across Study Sites", x = "", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

nut_para_both

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Nutrient Parameters by Site and Depth.png",
    width = 30, height = 30, units = 'cm', res = 300)
nut_para_both
dev.off()

#Physical Parameters by Study Site
physical_regulation_limits <- tibble(
  physical_parameters = c("temperature", "temperature", "pH", "dissolved_oxygen"),
  limit                = c(28, 30, 8.5, 5),
  limit_type           = c("Regulation limit", "Regulation limit", "Regulation limit", "Regulation limit"))

phys_para_site_8 <- master_data %>%
  filter(depth == 8) %>%
  filter(!is.na(site)) %>%
  pivot_longer(
    cols = all_of(physical_cols), names_to = "physical_parameters", values_to = "value") %>%
  ggplot(aes(x = factor(site), y = value, fill = factor(site))) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_point(aes(colour = factor(site)), position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8),
             size = 1.5, alpha = 0.6) +
  geom_hline(data = physical_regulation_limits, aes(yintercept = limit, linetype = limit_type),
             colour = "red", linewidth = 1.2) +
  scale_linetype_manual(name = "", values = c("Regulation limit" = "dashed")) +
  facet_wrap(~physical_parameters, scales = "free_y", labeller = as_labeller(custom_physical_labels)) +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2",   name = "Site", labels = custom_site_labels) +
  scale_colour_brewer(palette = "Set2", name = "Site", labels = custom_site_labels) +
  labs(title = "Physical Water Parameters Across Study Sites", x = " ", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5), 
        axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Physical Parameters by Site (8 Metres).png",
    width = 30, height = 30, units = 'cm', res = 300)
phys_para_site_8
dev.off()

phys_para_site_5 <- master_data %>%
  filter(depth == 5) %>%
  filter(!is.na(site)) %>%
  pivot_longer(
    cols = all_of(physical_cols), names_to = "physical_parameters", values_to = "value") %>%
  ggplot(aes(x = factor(site), y = value, fill = factor(site))) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_point(aes(colour = factor(site)), position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8),
             size = 1.5, alpha = 0.6) +
  geom_hline(data = physical_regulation_limits, aes(yintercept = limit, linetype = limit_type),
             colour = "red", linewidth = 1.2) +
  scale_linetype_manual(name = "", values = c("Regulation limit" = "dashed")) +
  facet_wrap(~physical_parameters, scales = "free_y", labeller = as_labeller(custom_physical_labels)) +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2",   name = "Site", labels = custom_site_labels) +
  scale_colour_brewer(palette = "Set2", name = "Site", labels = custom_site_labels) +
  labs(title = "Physical Water Parameters Across Study Sites", x = " ", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5), 
        axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Physical Parameters by Site (5 Metres).png",
    width = 30, height = 30, units = 'cm', res = 300)
phys_para_site_5
dev.off()

#Plot Side by Side
phys_para_both <- master_data %>%
  filter(depth %in% c(5, 8), !is.na(site)) %>%
  pivot_longer(cols = all_of(physical_cols), names_to = "physical_parameters", values_to = "value") %>%
  ggplot(aes(x = factor(site), y = value, fill = factor(depth))) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, position = position_dodge(0.8)) +
  geom_point(aes(colour = factor(depth)), position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8), size = 1.5, alpha = 0.6, show.legend = FALSE) +
  geom_hline(data = physical_regulation_limits, aes(yintercept = limit, linetype = limit_type), colour = "red", linewidth = 1.2) +
  scale_fill_brewer(palette = "Set2", name = "Depth", labels = c("5" = "5 m", "8" = "8 m")) +
  scale_colour_brewer(palette = "Set2") +
  scale_linetype_manual(name = " ", values = "dashed") +
  facet_wrap(~physical_parameters, scales = "free_y", labeller = as_labeller(custom_physical_labels)) +
  scale_x_discrete(labels = custom_site_labels) +
  labs(title = "Physical Parameters Across Study Sites", x = "", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

phys_para_both

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Physical Parameters by Site and Depth.png",
    width = 30, height = 30, units = 'cm', res = 300)
phys_para_both
dev.off()

# % of nutrient samples over the regulation limit, by depth and overall
#Create a tibble for parameter limits
limits <- tribble(
  ~parameter,                ~column,                 ~limit, ~direction,
  "Orthophosphate",          "orthophosphate_ppm",     0.015, "max",
  "Ammonia/ammonium",        "ammonia_ammonium_ppm",   0.02,  "max",
  "Nitrate",                 "n_nitrates_ppm",         0.06,  "max",
  "Temperature > 28",        "temperature",            28,    "max",
  "Temperature > 30",        "temperature",            30,    "max",
  "pH",                      "pH",                     8.5,   "max",
  "Dissolved oxygen < 5",    "dissolved_oxygen",       5,     "min")

#Create a data set for exceedence data
exceed <- master_data %>%
  select(site, depth, date, all_of(unique(limits$column))) %>%
  pivot_longer(-c(site, depth, date), names_to = "column", values_to = "value") %>%
  inner_join(limits, by = "column", relationship = "many-to-many") %>%
  filter(!is.na(value)) %>%
  mutate(exceeded = if_else(direction == "max", value > limit, value < limit))

summarise_exceed <- function(...) {
  exceed %>% group_by(parameter, ...) %>%
    summarise(n = n(), n_over = sum(exceeded), pct_over = round(100 * mean(exceeded), 1), .groups = "drop")
}

summarise_exceed()                 
summarise_exceed(depth)
summarise_exceed(site)             
summarise_exceed(site, depth)

#check: mean, SD and range of every parameter
master_data %>%
  summarise(across(all_of(c("n_nitrates_ppm", "orthophosphate_ppm", "ammonia_ammonium_ppm", "nitrites_ppb",
                            "pH", "dissolved_oxygen", "salinity", "conductivity", "temperature")),
                   list(mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE),
                        min = ~min(.x, na.rm = TRUE), max = ~max(.x, na.rm = TRUE), median = ~median(.x, na.rm = TRUE)))) %>%
  pivot_longer(everything(), names_to = c("variable", ".value"), names_pattern = "(.*)_(mean|sd|min|max|median)")

#====================================
# 4.1.2. Temporal Water Quality Data
#====================================
#Calculate monthly trends
master_data %>%
  filter(!is.na(date)) %>%
  select(survey_id, site, date, all_of(nutrient_cols), all_of(physical_cols)) %>%
  mutate(date = as.Date(date, format = "%d/%m/%Y"), month = as.Date(format(date, "%Y-%m-01"))) %>%
  group_by(site, month) %>%
  summarise(across(all_of(c(nutrient_cols, physical_cols)),
                   list(mean = ~ mean(.x, na.rm = TRUE), sd = ~ sd(.x, na.rm = TRUE))), sample_size = n(), .groups = "drop") %>%
  arrange(site, month)

#Standardised date axis
date_axis <- scale_x_date(
  date_breaks = "2 week",
  date_labels = "%d-%m-%Y",
  limits = c(as.Date("2026-06-01"), as.Date("2026-08-31")), expand = c(0.01, 0.01))

#Nutrients by Depth by Time
nut_para_depth_time <- master_data %>%
  filter(!is.na(date), !is.na(depth)) %>%
  mutate(date = as.Date(date, format = "%d/%m/%Y")) %>%
  pivot_longer(cols = all_of(nutrient_cols), names_to = "nutrient_parameters", values_to = "value") %>%
  ggplot(aes(x = date, y = value, colour = factor(depth), group = depth)) +
  geom_line() + geom_point() +
  facet_grid(
    nutrient_parameters ~ site, scales = "free", labeller = labeller(nutrient_parameters = as_labeller(custom_nutrient_labels),
                                                                     site = as_labeller(custom_site_labels))) +
  scale_colour_brewer(palette = "Set2", name = "Depth", labels = c("5 Metres", "8 Metres")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) + 
  date_axis +
  labs(title = "Nutrient Concentrations Across Time by Depth", x = "", y = " ") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5), axis.text.x = element_text(angle = 45, hjust = 1), 
        legend.position = "bottom")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Nutrient Parameters by Depth and Time.png",
    width = 30, height = 30, units = 'cm', res = 300)
nut_para_depth_time
dev.off()

#Physical Parameters by Depth by Time
phys_para_depth_time <- master_data %>%
  filter(!is.na(date), !is.na(depth)) %>%
  mutate(date = as.Date(date, format = "%d/%m/%Y")) %>%
  pivot_longer(cols = all_of(physical_cols), names_to = "physical_parameters", values_to = "value") %>%
  ggplot(aes(x = date, y = value, colour = factor(depth), group = depth)) +
  geom_line() + geom_point() +
  facet_grid(physical_parameters ~ site, scales = "free", labeller = labeller(physical_parameters = as_labeller(custom_physical_labels),
                                                                              site  = as_labeller(custom_site_labels))) + 
  scale_colour_brewer(palette = "Set2", name = "Depth", labels = c("5 Metres", "8 Metres")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) + 
  date_axis + 
  labs(title = "Physical Parameters Across Time by Depth", x = "Date", y = "Concentration") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Physical Parameters by Depth and Time.png",
    width = 30, height = 30, units = 'cm', res = 300)
phys_para_depth_time
dev.off()

#Nitrate Model
nitrate_model <- lmer(
  n_nitrates_ppm ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(nitrate_model)

#Phosphate Model
phosphate_model <- lmer(
  orthophosphate_ppm ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(phosphate_model)

#Ammonia Model
ammonia_model <- lmer(
  ammonia_ammonium_ppm ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(ammonia_model)

#Nitrite Model
nitrite_model <- lmer(
  nitrites_ppb ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(nitrite_model)

#Temperature model
temperature_model <- lmer(
  temperature ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(temperature_model)

#Salinity Model
salinity_model <- lmer(
  salinity ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(salinity_model)

#Conductivity Model
conductivity_model <- lmer(
  conductivity ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(conductivity_model)

#Dissolved Oxygen Model
d_o_model <- lmer(
  dissolved_oxygen ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(d_o_model)

#pH Model
ph_model <- lmer(
  pH ~ site * factor(depth) + (1 | date),
  data = master_data)

anova(ph_model)

#====================================
# 4.1.3. Comparison of 2024 to 2026
#====================================
# Define comparison parameters
comparison_parameters <- c(
  "pH",
  "dissolved_oxygen",
  "orthophosphate_ppm",
  "n_nitrates_ppm",
  "ammonia_ammonium_ppm")

# Create 2024 data frame
water_quality_2024_comparison <- water_quality_data_2024 %>%
  select(site, all_of(comparison_parameters)) %>%
  mutate(site = as.character(site), year = "2024")

# Check the 2024 data
str(water_quality_2024_comparison)
summary(water_quality_2024_comparison)

#Create 2026 data frame
water_quality_2026_comparison <- master_data %>%
  select(site, date, depth, all_of(comparison_parameters)) %>%
  filter(!is.na(site)) %>%
  mutate(site = as.character(site), year = "2026")

# Calculate site-level means and standard deviations
water_quality_2026_summary <- water_quality_2026_comparison %>%
  group_by(site) %>%
  summarise(
    across(all_of(comparison_parameters),
           list(mean = ~ mean(.x, na.rm = TRUE), sd = ~ sd(.x, na.rm = TRUE))), n = n(), .groups = "drop")

# Check the 2026 data
str(water_quality_2026_summary)
summary(water_quality_2026_summary)

# Convert 2024 data into long format
water_quality_2024_long <- water_quality_2024_comparison %>%
  select(site, all_of(comparison_parameters)) %>%
  pivot_longer(cols = all_of(comparison_parameters), names_to = "parameter", values_to = "value") %>%
  mutate(year = "2024")

# Convert 2026 observations into long format
water_quality_2026_long <- water_quality_2026_comparison %>%
  select(site, all_of(comparison_parameters)) %>%
  pivot_longer(cols = all_of(comparison_parameters), names_to = "parameter", values_to = "value") %>%
  mutate(year = "2026")

# Combine both years
water_quality_comparison_long <- bind_rows(
  water_quality_2024_long,
  water_quality_2026_long) %>%
  mutate(year = factor(year, levels = c("2024", "2026")),
         parameter = factor(parameter, levels = comparison_parameters, labels = comparison_labels))

# 2024 site-level values
water_quality_2024_site_means <- water_quality_2024_comparison %>%
  select(site, all_of(comparison_parameters)) %>%
  pivot_longer(cols = all_of(comparison_parameters), names_to = "parameter", values_to = "mean_2024")

# 2026 site-level means
water_quality_2026_site_means <- water_quality_2026_comparison %>%
  group_by(site) %>%
  summarise(across(all_of(comparison_parameters), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  pivot_longer(cols = all_of(comparison_parameters), names_to = "parameter", values_to = "mean_2026")

# Join years and calculate changes
water_quality_year_comparison <- water_quality_2024_site_means %>%
  inner_join(water_quality_2026_site_means, by = c("site", "parameter")) %>%
  mutate(absolute_change = mean_2026 - mean_2024, percentage_change = if_else(
    mean_2024 != 0,
    ((mean_2026 - mean_2024) / abs(mean_2024)) * 100, NA_real_),
    parameter_label = recode(parameter, !!!comparison_labels)) %>% arrange(parameter, site)

# View comparison table
water_quality_year_comparison

# Summary of changes between years
water_quality_overall_comparison <- water_quality_year_comparison %>%
  group_by(parameter, parameter_label) %>%
  summarise(
    mean_2024 = mean(mean_2024, na.rm = TRUE),
    mean_2026 = mean(mean_2026, na.rm = TRUE),
    mean_absolute_change = mean(absolute_change, na.rm = TRUE),
    mean_percentage_change = mean(percentage_change, na.rm = TRUE),
    sites_compared = n(),
    .groups = "drop")

water_quality_overall_comparison

# Water Quality Plot
water_quality_year_plot <- water_quality_comparison_long %>%
  ggplot(aes(x = site, y = value, fill = year)) +
  geom_boxplot(data = water_quality_comparison_long %>% filter(year == "2026"),
               alpha = 0.6, outlier.shape = NA, width = 0.6) +
  geom_jitter(data = water_quality_comparison_long %>% filter(year == "2026"), 
              aes(colour = year), width = 0.12, alpha = 0.4, size = 1.5) +
  geom_point(data = water_quality_comparison_long %>% filter(year == "2024"), 
             aes(colour = year), size = 3, shape = 18) +
  facet_wrap(~ parameter, scales = "free_y") +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_manual(values = c("2024" = "grey70", "2026" = "#56B4E9"), name = "Year") +
  scale_colour_manual(values = c("2024" = "black", "2026" = "#0072B2"), name = "Year") +
  guides(fill = guide_legend(order = 1), colour = guide_legend(order = 1)) +
  labs(
    title = "Water Quality Comparison Between 2024 and 2026",
    subtitle = "Site-level 2024 baseline compared with 2026 observations",
    x = "Study Site", y = "Water Quality Parameter") +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Water Quality Year Change Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
water_quality_year_plot
dev.off()

# Water Quality Change Plot
water_quality_change_plot <- water_quality_year_comparison %>%
  ggplot(aes(x = site, y = percentage_change, fill = site)) +
  geom_col() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ parameter_label, scales = "free_y") +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", guide = "none") +
  labs(
    title = "Change in Water Quality Between 2024 and 2026",
    subtitle = "Positive values indicate an increase relative to 2024",
    x = "Study Site",
    y = "Percentage Change (2024 - 2026)") +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(face = "bold"),
    legend.position = "none")

water_quality_change_plot

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Water Quality Change Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
water_quality_change_plot
dev.off()

#=================================================================
# 4.1.4. Variance Partitioning, Tide Effects and Offshore Contrast
#=================================================================
#Model data: Open Ocean set as the reference site for the offshore contrast
wq_model_data <- master_data %>%
  filter(!is.na(site)) %>%
  mutate(site  = fct_relevel(factor(site), "open_ocean"),
         date  = factor(date),
         depth = factor(depth))

wq_responses <- set_names(c(nutrient_cols, physical_cols))

#=================================
# 4.1.4.1. Variance Partitioning
#=================================
#Site, date and site visit (date:site) as random intercepts, depth fixed
#Residual = variation within a visit not explained by depth
vp_models <- map(wq_responses, function(y) lmer(
  as.formula(paste(y, "~ depth + (1 | site) + (1 | date) + (1 | date:site)")),
  data = wq_model_data))

vp_results <- imap_dfr(vp_models, function(m, y)
  as.data.frame(VarCorr(m)) %>%
    transmute(parameter = y, component = grp, variance = vcov) %>%
    mutate(proportion = variance / sum(variance), singular = isSingular(m)))

#Table for write up (proportion of variance per component)
vp_results %>%
  select(parameter, component, proportion) %>%
  mutate(parameter = nutrient_physical_custom_labels[parameter], proportion = round(proportion, 3)) %>%
  pivot_wider(names_from = component, values_from = proportion)

#Singular fits = component estimated at zero
vp_results %>% distinct(parameter, singular)

vp_plot <- vp_results %>%
  mutate(
    component = factor(component, levels = c("site", "date", "date:site", "Residual"),
                       labels = c("Site", "Sampling date", "Site \u00d7 date (visit)", "Within visit")),
    parameter = factor(nutrient_physical_custom_labels[parameter],
                       levels = rev(nutrient_physical_custom_labels[wq_responses]))) %>%
  ggplot(aes(x = proportion, y = parameter, fill = component)) +
  geom_col(width = 0.7) +
  scale_x_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_fill_brewer(palette = "Set2", name = NULL) +
  labs(title = "Partitioning of Variance in Water Quality", x = "Proportion of Variance", y = NULL) +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5), legend.position = "bottom")

vp_plot

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Variance Partitioning Plot.png",
    width = 25, height = 18, units = 'cm', res = 300)
vp_plot
dev.off()

#===========================
# 4.1.4.2. Tide Covariate
#===========================
#Site x depth models from 4.1.2 with tide height added (slope = change per unit tide height)
tide_models <- map(wq_responses, function(y) lmer(
  as.formula(paste(y, "~ site + depth + tide_height + (1 | date) + (1 | date:site)")),
  data = wq_model_data))

tide_results <- imap_dfr(tide_models, function(m, y) {
  ci <- confint(m, parm = "tide_height", method = "Wald")
  as.data.frame(anova(m, type = 2))["tide_height", ] %>%
    transmute(parameter = nutrient_physical_custom_labels[y],
              slope = fixef(m)[["tide_height"]], lower_ci = ci[1], upper_ci = ci[2],
              F = `F value`, df_num = NumDF, df_den = DenDF, p = `Pr(>F)`)
})

tide_results

#=====================================
# 4.1.4.3. Reef Sites vs Open Ocean
#=====================================
#Planned contrast: mean of the five reef sites minus Open Ocean,
#plus each reef site vs Open Ocean (Dunnett-adjusted). Positive = higher at reef sites
site_models <- map(wq_responses, function(y) lmer(
  as.formula(paste(y, "~ site + depth + (1 | date) + (1 | date:site)")),
  data = wq_model_data))

n_reef <- nlevels(wq_model_data$site) - 1
reef_vs_offshore <- list("Reef sites - Open Ocean" = c(-1, rep(1 / n_reef, n_reef)))

offshore_results <- imap_dfr(site_models, function(m, y) {
  site_emm <- emmeans(m, ~ site, lmer.df = "satterthwaite")
  bind_rows(
    as.data.frame(summary(contrast(site_emm, reef_vs_offshore), infer = TRUE)),
    as.data.frame(summary(contrast(site_emm, "trt.vs.ctrl", ref = 1), infer = TRUE))) %>%
    mutate(variable = y, parameter = nutrient_physical_custom_labels[y], .before = 1)
})

offshore_results

#Plot of nutrient differences from Open Ocean (nitrite mostly below detection - descriptive only)
offshore_plot <- offshore_results %>%
  filter(variable %in% nutrient_cols) %>%
  mutate(contrast = recode(str_remove(contrast, " - open_ocean"), !!!custom_site_labels,
                           "Reef sites - Open Ocean" = "All reef sites"),
         contrast = fct_relevel(factor(contrast), "All reef sites", after = Inf)) %>%
  ggplot(aes(x = estimate, y = contrast)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(xmin = lower.CL, xmax = upper.CL), colour = "#2166AC") +
  facet_wrap(~ parameter, scales = "free_x") +
  labs(title = "Nutrient Concentrations Relative to the Offshore Control",
       x = "Difference from Open Ocean (95% CI)", y = NULL) +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

offshore_plot

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Offshore Contrast Plot.png",
    width = 25, height = 20, units = 'cm', res = 300)
offshore_plot
dev.off()

#==============================
# 4.2.1. HCPS Scoring / Results
#==============================

#Summary statistics for HCPS Scoring / Results
master_data %>%
  select(hcps_score, site) %>%
  group_by(site) %>%
  summarise(
    mean = mean(hcps_score, na.rm = TRUE),
    sd = sd(hcps_score, na.rm = TRUE),
    min = min(hcps_score, na.rm = TRUE),
    max = max(hcps_score, na.rm = TRUE),
    n = n())

#Plot of HCPS Score by Site
hcps_plot <- master_data %>%
  filter(site != "open_ocean", !is.na(site)) %>%
  ggplot(aes(x = site, y = hcps_score, fill = site)) +
  geom_boxplot() + theme_minimal() + 
  labs(title = "Human Coastal Pressure Survey Score by Site", x = "Site", y = "Survey Score") +
  scale_x_discrete(name = "Study Site", labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels)

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/HCPS Score Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
hcps_plot
dev.off()

#=======================
# 4.2.2. HCPS Modelling
#=======================
#HCPS Model
hcps_model <- lmer(
  hcps_score ~ site + (1 | date:site), data = master_data %>%
    filter(site %in% study_sites))

anova(hcps_model)

hcps_nitrate_model <- lmer(
  n_nitrates_ppm ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_nitrate_model)

hcps_nitrite_model <- lmer(
  nitrites_ppb ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_nitrite_model)

hcps_ammonia_model <- lmer(
  ammonia_ammonium_ppm ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_ammonia_model)

hcps_phosphate_model <- lmer(
  orthophosphate_ppm ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_phosphate_model)

hcps_disease_prevalence_model <- lmer(
  coral_disease_prevalence ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_disease_prevalence_model)
summary(hcps_disease_prevalence_model)

hcps_disease_abundance_model <- lmer(
  coral_disease_abundance ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_disease_abundance_model)
summary(hcps_disease_abundance_model)

hcps_coral_colony_density_model <- lmer(
  coral_colony_density ~ hcps_score + factor(depth) + (1 | date:site),
  data = master_data %>% filter(site %in% study_sites))

anova(hcps_coral_colony_density_model)
summary(hcps_coral_colony_density_model)

#=========================
# 4.3. Coral Disease Data
#=========================

#Summary statistics for Coral Disease Daa
master_data %>%
  select(site, coral_disease_prevalence, coral_disease_abundance, coral_colony_density) %>%
  group_by(site) %>%
  summarise(
    mean_cdp = mean(coral_disease_prevalence, na.rm = TRUE),
    sd_cdp = sd(coral_disease_prevalence, na.rm = TRUE),
    mean_cda = mean(coral_disease_abundance, na.rm = TRUE),
    sd_cda = sd(coral_disease_abundance, na.rm = TRUE),
    mean_ccd = mean(coral_colony_density, na.rm = TRUE),
    sd_ccd = sd(coral_colony_density, na.rm = TRUE))

#Colony Density by Site
col_study_sites <- c("barefoot_jetty", "isaias_garden", "main_jetty", "manta_sandy", "west_arborek")

col_by_site <- master_data %>%
  filter(site %in% study_sites, !is.na(site), !is.na(survey_id)) %>%
  ggplot(aes(x = site, y = coral_colony_density, fill = site)) +
  geom_boxplot() + theme_minimal() +
  facet_wrap(~ depth, labeller = as_labeller(custom_depth_labels)) +
  labs(title = "Coral Colony Density by Site", x= "Site", y = "Coral Colony Density") +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels)

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Colony Density by Site.png",
    width = 30, height = 30, units = 'cm', res = 300)
col_by_site
dev.off()

#Coral Disease Prevalence by Site
prev_study_sites <- c("barefoot_jetty", "isaias_garden", "main_jetty", "manta_sandy", "west_arborek")

prev_by_site <- master_data %>%
  filter(site %in% prev_study_sites, !is.na(site), !is.na(survey_id)) %>%
  ggplot(aes(x = site, y = coral_disease_prevalence, fill = site)) +
  geom_boxplot() + theme_minimal() +
  facet_wrap(~ depth, labeller = as_labeller(custom_depth_labels)) +
  labs(title = "Coral Disease Prevalence by Site", x= "Site", y = "Coral Disease Prevalence") +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels)

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Disease Prevalence by Site.png",
    width = 30, height = 30, units = 'cm', res = 300)
prev_by_site
dev.off()

#Coral Disease Abundance by Site
master_data %>%
  filter(site %in% study_sites, !is.na(site), !is.na(survey_id)) %>%
  ggplot(aes(x = site, y = coral_disease_abundance, fill = site)) +
  geom_boxplot() + theme_minimal() +
  facet_wrap(~ depth, labeller = as_labeller(custom_depth_labels)) +
  labs(title = "Coral Disease Abundance by Site", x= "Site", y = "Coral Disease Abundance (per m^2)") +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels)

# Coral Health Indicators by Site and Depth
coral_health_data <- master_data %>%
  filter(site %in% study_sites, !is.na(site), !is.na(survey_id)) %>%
  select(
    site, depth, survey_id,
    coral_colony_density,
    coral_disease_prevalence,
    coral_disease_abundance) %>%
  pivot_longer(
    cols = c(
      coral_colony_density,
      coral_disease_prevalence,
      coral_disease_abundance),
    names_to = "coral_health_indicator", values_to = "value") %>%
  mutate(
    coral_health_indicator = factor(coral_health_indicator, levels = c(
      "coral_colony_density",
      "coral_disease_prevalence",
      "coral_disease_abundance"),
      labels = c(
        "Coral Colony Density",
        "Coral Disease Prevalence",
        "Coral Disease Abundance")))

p_coral_health <- ggplot(
  coral_health_data,
  aes(x = site, y = value, fill = site)) +
  geom_boxplot(na.rm = TRUE) +
  theme_minimal() +
  facet_grid(
    rows = vars(depth),
    cols = vars(coral_health_indicator),
    scales = "free_y",
    labeller = labeller(
      depth = as_labeller(custom_depth_labels))) +
  labs(x = " ", y = NULL, fill = "Study Site") +
  scale_x_discrete(labels = custom_site_labels) +
  scale_fill_brewer(palette = "Set2", labels = custom_site_labels, name = "Study Site") +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 45, hjust = 1), strip.text.y = element_text(angle = 0, face = "bold"), panel.spacing = unit(1, "lines"))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Density, Prevalence, Abundance Triplot.png",
    width = 25, height = 30, units = 'cm', res = 300)
p_coral_health
dev.off()

#Density Site Model
density_site_depth_model <- lmer(
  coral_colony_density ~ site * factor(depth) + (1 | date),
  data = master_data)
anova(density_site_depth_model)

#Coral Disease Prevalence Site Model
cdp_site_depth_model <- lmer(
  coral_disease_prevalence ~ site * factor(depth) + (1 | date),
  data = master_data)
anova(cdp_site_depth_model)

#Coral Disease Abundance Site Model
cda_site_depth_model <- lmer(
  coral_disease_abundance ~ site * factor(depth) + (1 | date),
  data = master_data)
anova(cda_site_depth_model)

#==========================================
# 5. Water Quality x Reef Health Modelling
#==========================================
#========================
# 5.1. Correlation Plots
#========================
#Correlation Matrix of all environmental variables
cor_data <- master_data %>%
  filter(site %in% study_sites) %>%
  select(
    all_of(nutrient_cols), all_of(physical_cols),
    hcps_score, coral_colony_density, coral_disease_prevalence, coral_disease_abundance) %>%
  drop_na()

cor_matrix <- cor(cor_data, method = "spearman")

#Create Custom Labels for the corrplot
custom_labels <- c(
  "Nitrate as N (mg/L)", "Orthophosphate (mg/L)", "Ammonia / Ammonium (mg/L)",
  "Nitrites (µg/L)", "pH", "Dissolved Oxygen (mg/L)", "Salinity (PSU)", "Conductivity (mS)",
  "Temperature (°C)", "HCPS Score",
  "Coral Colony Density", "Coral Disease Prevalence", "Coral Disease Abundance")

colnames(cor_matrix) <- custom_labels
rownames(cor_matrix) <- custom_labels

corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 0.7)

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Parameter Correlation Plot.png",
    width = 25, height = 25, units = 'cm', res = 300)
corrplot(cor_matrix, method = "color", type = "upper", tl.col = "black", tl.srt = 45,
         addCoef.col = "black", number.cex = 0.7)
dev.off()

#========================================================================
# 5.2.Create a combined data set for Disease Abundance Correlation Plots
#========================================================================
combined_coral_abundance_data <- coral_disease_abundance_data %>%
  select(survey_id, all_of(disease_abundance_cols)) %>%
  inner_join(master_data %>% select(survey_id, site, date, all_of(nutrient_cols)),
             by = "survey_id") %>%
  inner_join(master_data %>% select(survey_id, all_of(physical_cols)),
             by = "survey_id")

#================================================
# 5.2.1. Nutrient Parameters vs Disease Abundance
#================================================
plot_data_a <- combined_coral_abundance_data %>%
  filter(site %in% study_sites) %>%
  pivot_longer(
    cols = all_of(nutrient_cols),
    names_to = "nutrient", values_to = "nutrient_val",
    values_drop_na = TRUE) %>%
  pivot_longer(
    cols = all_of(disease_abundance_cols),
    names_to = "disease", values_to = "disease_val",
    values_drop_na = TRUE) 

cor_labels_a <- plot_data_a %>%
  group_by(nutrient, disease) %>%
  summarise(
    rho = suppressWarnings(cor(nutrient_val, disease_val, method = "spearman")),
    p   = suppressWarnings(cor.test(nutrient_val, disease_val, method = "spearman")$p.value),
    .groups = "drop") %>%
  mutate(label = paste0("\u03c1 = ", round(rho, 2), ifelse(p < 0.05, "*", "")))

wq_sp_plot <- plot_data_a %>%
  ggplot(aes(x = nutrient_val, y = disease_val)) +
  geom_point(aes(colour = factor(site)), size = 1.3, alpha = 0.55) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", linewidth = 0.6, linetype = "dashed") +
  geom_text(data = cor_labels_a, aes(x = -Inf, y = Inf, label = label),
            hjust = -0.15, vjust = 1.4, size = 3, inherit.aes = FALSE) +
  facet_grid(disease ~ nutrient, scales = "free_x",
             labeller = labeller(nutrient = as_labeller(custom_nutrient_labels), disease  = as_labeller(custom_disease_abundance_labels))) +
  scale_colour_discrete(name = "Study Site", labels = custom_site_labels) + 
  theme_bw(base_size = 11) +
  theme(
    strip.text.y = element_text(angle = 0, hjust = 0),
    strip.background = element_rect(fill = "grey95", colour = NA),
    panel.grid.minor = element_blank(), legend.position = "bottom") +
  labs(x = "Nutrient Concentration", y = "Disease Abundance")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Nutrients vs Disease Abundance Spearman Correlation.png",
    width = 30, height = 30, units = 'cm', res = 300)
wq_sp_plot
dev.off()

#=================================================
# 5.2.2. Physical Parameters vs Disease Abundance
#=================================================
plot_data_p <- combined_coral_abundance_data %>%
  filter(site %in% study_sites) %>%
  pivot_longer(
    cols = all_of(physical_cols),
    names_to = "physical", values_to = "physical_val",
    values_drop_na = TRUE) %>%
  pivot_longer(
    cols = all_of(disease_abundance_cols),
    names_to = "disease", values_to = "disease_val",
    values_drop_na = TRUE)

cor_labels_p <- plot_data_p %>%
  group_by(physical, disease) %>%
  summarise(
    rho = suppressWarnings(cor(physical_val, disease_val, method = "spearman")),
    p   = suppressWarnings(cor.test(physical_val, disease_val, method = "spearman")$p.value),
    .groups = "drop") %>%
  mutate(label = paste0("\u03c1 = ", round(rho, 2), ifelse(p < 0.05, "*", "")))

ph_sp_plot <- plot_data_p %>%
  ggplot(aes(x = physical_val, y = disease_val)) +
  geom_point(aes(colour = factor(site)), size = 1.3, alpha = 0.55) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", linewidth = 0.6, linetype = "dashed") +
  geom_text(data = cor_labels_p, aes(x = -Inf, y = Inf, label = label),
            hjust = -0.15, vjust = 1.4, size = 3, inherit.aes = FALSE) +
  facet_grid(disease ~ physical, scales = "free_x",
             labeller = labeller(physical = as_labeller(custom_physical_labels), disease  = as_labeller(custom_disease_abundance_labels))) +
  scale_colour_discrete(name = "Study Site", labels = custom_site_labels) + 
  theme_bw(base_size = 11) +
  theme(
    strip.text.y = element_text(angle = 0, hjust = 0),
    strip.background = element_rect(fill = "grey95", colour = NA),
    panel.grid.minor = element_blank(), legend.position = "bottom") +
  labs(x = "Physical Parameter Value", y = "Disease Abundance")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Physical Parameter vs Disease Abundance Spearman Correlation.png",
    width = 30, height = 30, units = 'cm', res = 300)
ph_sp_plot
dev.off()

#=========================================================================================
# 5.2.3 Get values for significant relationships between parameters and disease abundance
#=========================================================================================

cor_labels_a %>% filter(p < 0.05); cor_labels_p %>% filter(p < 0.05)

#=========================================================================
# 5.3 Create a combined data set for Disease Prevalence Correlation Plots
#=========================================================================
combined_coral_prevalence_data <- coral_disease_prevalence_data %>%
  select(survey_id, all_of(disease_prevalence_cols)) %>%
  inner_join(master_data %>% select(survey_id, site, date, all_of(nutrient_cols)),
             by = "survey_id") %>%
  inner_join(master_data %>% select(survey_id, all_of(physical_cols)),
             by = "survey_id")

#=================================================
# 5.3.1 Nutrient Parameters vs Disease Prevalence
#=================================================
prevalence_plot_data_a <- combined_coral_prevalence_data %>%
  filter(site %in% study_sites) %>%
  pivot_longer(
    cols = all_of(nutrient_cols),
    names_to = "nutrient", values_to = "nutrient_val",
    values_drop_na = TRUE) %>%
  pivot_longer(
    cols = all_of(disease_prevalence_cols),
    names_to = "disease", values_to = "disease_val",
    values_drop_na = TRUE) 

prevalence_cor_labels_a <- prevalence_plot_data_a %>%
  group_by(nutrient, disease) %>%
  summarise(
    rho = suppressWarnings(cor(nutrient_val, disease_val, method = "spearman")),
    p   = suppressWarnings(cor.test(nutrient_val, disease_val, method = "spearman")$p.value),
    .groups = "drop") %>%
  mutate(label = paste0("\u03c1 = ", round(rho, 2), ifelse(p < 0.05, "*", "")))

wq_pr_sp <- prevalence_plot_data_a %>%
  ggplot(aes(x = nutrient_val, y = disease_val)) +
  geom_point(aes(colour = factor(site)), size = 1.3, alpha = 0.55) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", linewidth = 0.6, linetype = "dashed") +
  geom_text(data = prevalence_cor_labels_a, aes(x = -Inf, y = Inf, label = label),
            hjust = -0.15, vjust = 1.4, size = 3, inherit.aes = FALSE) +
  facet_grid(disease ~ nutrient, scales = "free_x",
             labeller = labeller(nutrient = as_labeller(custom_nutrient_labels),
                                 disease  = as_labeller(custom_disease_prevalence_labels))) +
  scale_colour_discrete(name = "Study Site", labels = custom_site_labels) + 
  theme_bw(base_size = 11) +
  theme(
    strip.text.y = element_text(angle = 0, hjust = 0),
    strip.background = element_rect(fill = "grey95", colour = NA),
    panel.grid.minor = element_blank(), legend.position = "bottom") +
  labs(x = "Nutrient Concentration", y = "Disease Prevalence")

wq_pr_sp

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Nutrient vs Disease Prevalence Spearman Correlation.png",
    width = 30, height = 30, units = 'cm', res = 300)
wq_pr_sp
dev.off()

#=================================================
# 5.3.2. Physical Parameters vs Disease Prevalence
#=================================================
prevalence_plot_data_p <- combined_coral_prevalence_data %>%
  filter(site %in% study_sites) %>%
  pivot_longer(
    cols = all_of(physical_cols),
    names_to = "physical", values_to = "physical_val",
    values_drop_na = TRUE) %>%
  pivot_longer(
    cols = all_of(disease_prevalence_cols),
    names_to = "disease", values_to = "disease_val",
    values_drop_na = TRUE)

prevalence_cor_labels_p <- prevalence_plot_data_p %>%
  group_by(physical, disease) %>%
  summarise(
    rho = suppressWarnings(cor(physical_val, disease_val, method = "spearman")),
    p   = suppressWarnings(cor.test(physical_val, disease_val, method = "spearman")$p.value),
    .groups = "drop") %>%
  mutate(label = paste0("\u03c1 = ", round(rho, 2), ifelse(p < 0.05, "*", "")))

ph_pr_sp <- prevalence_plot_data_p %>%
  ggplot(aes(x = physical_val, y = disease_val)) +
  geom_point(aes(colour = factor(site)), size = 1.3, alpha = 0.55) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", linewidth = 0.6, linetype = "dashed") +
  geom_text(data = prevalence_cor_labels_p, aes(x = -Inf, y = Inf, label = label),
            hjust = -0.15, vjust = 1.4, size = 3, inherit.aes = FALSE) +
  facet_grid(disease ~ physical, scales = "free_x",
             labeller = labeller(physical = as_labeller(custom_physical_labels),
                                 disease  = as_labeller(custom_disease_prevalence_labels))) +
  scale_colour_discrete(name = "Study Site", labels = custom_site_labels) + 
  theme_bw(base_size = 11) +
  theme(
    strip.text.y = element_text(angle = 0, hjust = 0),
    strip.background = element_rect(fill = "grey95", colour = NA),
    panel.grid.minor = element_blank(), legend.position = "bottom") +
  labs(x = "Physical Parameter Value", y = "Disease Prevalence")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Physical Parameter vs Disease Prevalence Spearman Correlation.png",
    width = 30, height = 30, units = 'cm', res = 300)
ph_pr_sp
dev.off()

#=========================================================================================
# 5.3.3. Get values for significant relationships between parameters and disease abundance
#=========================================================================================

prevalence_cor_labels_a %>% filter(p < 0.05); prevalence_cor_labels_p %>% filter(p < 0.05)

#===========================================================
# 5.4 Oceanography vs Nutrient and Physical Concentration
#============================================================
plot_data_o <- master_data %>%
  filter(!is.na(site)) %>%
  pivot_longer(
    cols = all_of(ocean_cols), names_to = "ocean", values_to = "ocean_val", values_drop_na = TRUE) %>%
  pivot_longer(
    cols = all_of(nutrient_physical_cols), names_to = "nutrient_physical", values_to = "nutrient_physical_val", values_drop_na = TRUE)

cor_labels_o <- plot_data_o %>%
  group_by(ocean, nutrient_physical) %>%
  summarise(
    rho = suppressWarnings(cor(ocean_val, nutrient_physical_val, method = "spearman")),
    p   = suppressWarnings(cor.test(ocean_val, nutrient_physical_val, method = "spearman")$p.value),
    .groups = "drop") %>%
  mutate(label = paste0("\u03c1 = ", round(rho, 2), ifelse(p < 0.05, "*", "")))

oceanic_sp <- plot_data_o %>%
  ggplot(aes(x = ocean_val, y = nutrient_physical_val)) +
  geom_point(aes(colour = factor(site)), size = 1.3, alpha = 0.55) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", linewidth = 0.6, linetype = "dashed") +
  geom_text(data = cor_labels_o, aes(x = -Inf, y = Inf, label = label),
            hjust = -0.15, vjust = 1.4, size = 3, inherit.aes = FALSE) +
  facet_grid(nutrient_physical ~ ocean, scales = "free", 
             labeller = labeller(nutrient_physical = as_labeller(nutrient_physical_custom_labels),
                                 ocean  = as_labeller(custom_ocean_labels))) +
  scale_colour_discrete(name = "Study Site", labels = custom_site_labels) + 
  theme_bw(base_size = 11) +
  theme(
    strip.text.y = element_text(angle = 0, hjust = 0),
    strip.background = element_rect(fill = "grey95", colour = NA),
    panel.grid.minor = element_blank(), legend.position = "bottom") +
  labs(x = "Ocean Parameter Value", y = "Nutrient Value")

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Oceanic vs Water Quality Spearman Correlation.png",
    width = 30, height = 30, units = 'cm', res = 300)
oceanic_sp
dev.off()

#====================================
# 6. Generalised Linear Mixed Model
#====================================
#=============================
# 6.1. Fit beta-binomial GLMM
#=============================
vars_to_scale <- c("n_nitrates_ppm", "orthophosphate_ppm", "ammonia_ammonium_ppm",
                   "nitrites_ppb", "pH", "dissolved_oxygen", "salinity", "temperature")


glmm_data <- master_data %>% filter(site != "open_ocean")
glmm_data[vars_to_scale] <- lapply(glmm_data[vars_to_scale], scale)

disease_glmm_bb <- glmmTMB(
  cbind(number_of_diseased_coral_colonies,
        number_of_coral_colonies - number_of_diseased_coral_colonies) ~
    n_nitrates_ppm + orthophosphate_ppm + ammonia_ammonium_ppm + nitrites_ppb +
    pH + dissolved_oxygen + salinity + temperature + (1 | site) + (1 | date),
  family = betabinomial, data = glmm_data)

tidy(disease_glmm_bb, exponentiate = TRUE, conf.int = TRUE)
plogis(fixef(disease_glmm_bb)$cond["(Intercept)"])   # baseline prevalence
nobs(disease_glmm_bb)

#========================
# 6.2. Model diagnostics
#========================

sim_bb <- simulateResiduals(disease_glmm_bb)
#Test Dispersion
testDispersion(sim_bb)
#Test Zero Inflation
testZeroInflation(sim_bb)
#Test Uniformity
testUniformity(sim_bb)
#Plot residuals for visualisation
plot(sim_bb)
#Check collinearity
check_collinearity(disease_glmm_bb)

#===========================
# 7. Coral Disease Analysis
#===========================
#Summary Statistics
#Number of affected genus
coral_disease_species_data %>%
  count(genus)

#Overall disease
coral_disease_species_data %>%
  filter(!is.na(disease)) %>%
  count(disease, name = "n") %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))

#Overall disease by site
coral_disease_species_data %>%
  filter(!is.na(disease), !is.na(site)) %>%
  group_by(site) %>%
  count(disease, name = "n") %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))

#Most affected genus
coral_disease_species_data %>% 
  filter(!is.na(genus)) %>%
  count(genus, name = "n") %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))

#Most affected genus by site
coral_disease_species_data %>%
  filter(!is.na(site), !is.na(genus)) %>%
  group_by(site) %>%
  count(genus, name = "n") %>%
  mutate(pct = round(n / sum(n) *100, 1)) %>%
  arrange(desc(n))

#Most affected genus by site and disease
coral_disease_species_data %>%
  filter(!is.na(disease), !is.na(site), !is.na(genus)) %>%
  group_by(site, disease) %>%
  count(genus, name = "n") %>%
  arrange(desc(n))

#Wide Table for write up
coral_disease_species_data %>%
  filter(!is.na(disease), !is.na(site), !is.na(genus)) %>%
  count(site, disease) %>%
  group_by(site) %>%
  mutate(pct = round(n / sum(n) * 100, 1), label = paste0(n, " (", pct, "%)")) %>%
  ungroup() %>%
  select(site, disease, label) %>%
  pivot_wider(names_from = site, values_from = label, values_fill = "0 (0%)")

#Most prevalent diseases plot
dis_obs <- coral_disease_species_data %>%
  filter(!is.na(disease)) %>%
  count(disease, sort = TRUE) %>%
  ggplot(aes(x = fct_reorder(disease, n), y = n)) +
  geom_col(fill = "#66C2A5") +
  coord_flip() +
  theme_bw(base_size = 12) +
  labs(title = "Disease Observations", x = " ", y = "Disease") +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Disease Observations Plot.png",
    width = 25, height = 25, units = 'cm', res = 300)
dis_obs
dev.off()

#Most affected genera overall plot
dis_genus <- coral_disease_species_data %>%
  filter(!is.na(genus)) %>%
  count(genus, sort = TRUE) %>%
  ggplot(aes(x = fct_reorder(genus, n), y = n)) +
  geom_col(fill = "#66C2A5") +
  coord_flip() +
  theme_bw(base_size = 12) +
  labs(title = "Disease Observations by Genus", x = NULL, y = "Number of Observations") +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Diseased Genus Observation Plot.png",
    width = 25, height = 25, units = 'cm', res = 300)
dis_genus
dev.off()

# Most prevalent diseases (% by site) plot
coral_disease_species_data %>%
  filter(!is.na(disease)) %>%
  count(site, disease) %>%
  group_by(site) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup() %>%
  ggplot(aes(x = fct_reorder(disease, pct), y = pct)) +
  geom_col(fill = "#66C2A5") +
  coord_flip() +
  facet_wrap(~ site, labeller = as_labeller(custom_site_labels)) +
  theme_bw(base_size = 12) +
  labs(title = "Disease Observations by Site", x = NULL, y = "% of Disease Observations") +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

#Most affect genus (% by site) plot
coral_disease_species_data %>%
  filter(!is.na(disease)) %>%
  count(site, genus) %>%
  group_by(site) %>%
  mutate(genus_pct = n / sum(n) * 100) %>%
  ungroup() %>%
  ggplot(aes(x = fct_reorder(genus, genus_pct), y = genus_pct)) +
  geom_col(fill = "#66C2A5") +
  coord_flip() + 
  facet_wrap(~ site, scales = "free_y", labeller = as_labeller(custom_site_labels)) +
  theme_bw(base_size = 12) +
  labs(title = "Disease Observations by Site", x = NULL, y = "% of Genus Observations") +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))

#===============================
# 7.1. Genus x Disease Heatmaps
#===============================
#Disease x Genus heatmap plot
heatmap <- coral_disease_species_data %>%
  filter(!is.na(genus)) %>%
  count(genus, disease) %>%
  complete(genus, disease, fill = list(n = 0)) %>%
  group_by(genus) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  ggplot(aes(x = disease, y = genus, fill = prop)) +
  geom_tile() +
  scale_fill_viridis_c(option = "plasma", labels = scales::percent, name = "% of observations",
                       breaks = seq(0, 1, 0.25), guide = guide_legend(reverse = TRUE)) +
  scale_x_discrete(labels = custom_genus_disease_labels) +
  theme_bw(base_size = 12) +
  labs(title = "Disease Composition by Genus", x = "Disease", y = "Genus") +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

heatmap

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/Heatmap of Disease Observations by Genus.png",
    width = 30, height = 30, units = 'cm', res = 300)
heatmap
dev.off()

#======================================
# 8. Principal Component Analysis (PCA)
#======================================
#======================
# 8.1. PCA Calculation
#======================
# Prepare PCA data
pca_data <- coral_disease_prevalence_data %>%
  inner_join(
    master_data %>%
      select(survey_id, all_of(nutrient_cols)), by = "survey_id") %>%
  filter(site %in% study_sites) %>%
  drop_na()

# Water quality variables used in the PCA
water_quality_data <- pca_data %>%
  select(all_of(nutrient_cols))

# Coral disease prevalence variables
disease_data <- pca_data %>%
  select(all_of(disease_prevalence_cols))

# Run PCA on water quality parameters
water_pca <- rda(water_quality_data, scale = TRUE)

# View PCA summary
summary(water_pca)

# Calculate percentage variance explained
axis_labels <- paste0(
  c("PC1", "PC2"), " (",round(100 * water_pca$CA$eig[1:2] / water_pca$tot.chi, 1), "%)")

# Extract site scores
site_scores <- as.data.frame(scores(water_pca, display = "sites", scaling = 2)) %>%
  mutate(site = pca_data$site)

# Extract water-quality parameter scores
water_scores <- as.data.frame(scores(water_pca, display = "species", scaling = 2)) %>%
  mutate(parameter = rownames(.))

# Fit coral disease prevalence onto the water-quality PCA
disease_fit <- envfit(water_pca, disease_data, permutations = 9999, na.rm = TRUE)

# Extract disease vectors
disease_scores <- as.data.frame(scores(disease_fit, display = "vectors", scaling = 2)) %>%
  mutate(disease = rownames(.), r2 = disease_fit$vectors$r, p_value = disease_fit$vectors$pvals)

# Arrow scaling for water-quality and disease vectors
arrow_mult_water <- 0.8 * max(abs(c(site_scores$PC1, site_scores$PC2))) / max(abs(c(
  water_scores$PC1,
  water_scores$PC2)))

arrow_mult_disease <- 0.8 * max(abs(c(site_scores$PC1, site_scores$PC2))) / max(abs(c(
  disease_scores$PC1, disease_scores$PC2)))

#===============
# 8.2. PCA plot
#===============
pca_plot <- ggplot() +geom_point(
  data = site_scores,
  aes(x = PC1, y = PC2, colour = site), size = 2.5, alpha = 0.75) +
  stat_ellipse(data = site_scores, aes(x = PC1, y = PC2, colour = site), linewidth = 0.6) +
  geom_segment(data = water_scores, aes(x = 0, y = 0,
                                        xend = PC1 * arrow_mult_water, yend = PC2 * arrow_mult_water),
               arrow = arrow(length = unit(0.15, "cm")), colour = "#2166AC", linewidth = 0.6, alpha = 0.8) +
  geom_text(data = water_scores, aes(
    x = PC1 * arrow_mult_water * 1.15, y = PC2 * arrow_mult_water * 1.15, label = parameter),
    colour = "#2166AC", size = 3.2, fontface = "bold") +
  geom_segment(data = disease_scores %>% filter(p_value < 0.05),
               aes(x = 0, y = 0,
                   xend = PC1 * arrow_mult_disease,
                   yend = PC2 * arrow_mult_disease),
               arrow = arrow(length = unit(0.15, "cm")), colour = "#B2182B", linewidth = 0.6, alpha = 0.8) +
  geom_text(
    data = disease_scores %>% filter(p_value < 0.05),
    aes(x = PC1 * arrow_mult_disease * 1.15, y = PC2 * arrow_mult_disease * 1.15,
        label = custom_disease_prevalence_labels[disease]),
    colour = "#B2182B", size = 3.2, fontface = "bold") +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  scale_colour_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels) +
  coord_equal() + theme_bw(base_size = 12) +
  labs(
    title = "PCA of Water Quality with Coral Disease Prevalence Vectors",
    subtitle = "Disease prevalence vectors shown for significant associations (p < 0.05)",
    x = axis_labels[1], y = axis_labels[2]) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/PCA Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
pca_plot
dev.off()

#=============================
# 9. Redundancy Analysis (RDA)
#=============================
#=============================
# 9.1. RDA for Coral Diseases
#=============================
#RDA: Disease Prevalence Community Constrained by Water Quality
rda_data <- coral_disease_prevalence_data %>%
  inner_join(master_data %>% select(survey_id, pH, salinity, dissolved_oxygen, orthophosphate_ppm, n_nitrates_ppm,
                                    nitrites_ppb, ammonia_ammonium_ppm, temperature), by = "survey_id") %>%
  drop_na()

rda_disease_response <- rda_data %>% select(ulcerative_white_spots_prevalence, skeletal_eroding_band_prevalence, white_syndrome_prevalence, brown_band_prevalence, 
                                            black_band_prevalence, yellow_band_prevalence)
rda_wq_predictors <- rda_data %>% select(pH, salinity, dissolved_oxygen, orthophosphate_ppm, n_nitrates_ppm,
                                         nitrites_ppb, ammonia_ammonium_ppm, temperature) %>% scale() %>% as.data.frame()

rda_disease_response_hell <- decostand(rda_disease_response, method = "hellinger")
rda_disease_response_hell[is.na(rda_disease_response_hell)] <- 0

disease_rda <- rda(rda_disease_response_hell ~ ., data = rda_wq_predictors)
summary(disease_rda)

#Significance tests
anova(disease_rda, permutations = 9999)
anova(disease_rda, by = "terms", permutations = 9999)
anova(disease_rda, by = "margin", permutations = 9999)

#=============================
# 9.2. RDA Coral Disease Plot
#=============================
rda_summary <- summary(disease_rda)
axis_labels <- paste0(
  c("RDA1", "RDA2"), " (",
  round(100 * disease_rda$CCA$eig[1:2] / disease_rda$tot.chi, 1), "%)")

site_scores <- as.data.frame(scores(disease_rda, display = "sites", scaling = 2)) %>%
  mutate(site = rda_data$site)

species_scores <- as.data.frame(scores(disease_rda, display = "species", scaling = 2)) %>%
  mutate(disease = rownames(.))

env_scores <- as.data.frame(scores(disease_rda, display = "bp", scaling = 2)) %>%
  mutate(parameter = rownames(.))

arrow_mult <- 0.8 * max(abs(c(site_scores$RDA1, site_scores$RDA2))) /
  max(abs(c(species_scores$RDA1, species_scores$RDA2, env_scores$RDA1, env_scores$RDA2)))

rda_disease_plot <- ggplot() +
  geom_point(data = site_scores, aes(x = RDA1, y = RDA2, colour = site), size = 2, alpha = 0.6) +
  stat_ellipse(data = site_scores, aes(x = RDA1, y = RDA2, colour = site), linewidth = 0.4, alpha = 0.5) +
  geom_segment(data = env_scores,
               aes(x = 0, y = 0, xend = RDA1 * arrow_mult, yend = RDA2 * arrow_mult),
               arrow = arrow(length = unit(0.2, "cm")), colour = "grey20", linewidth = 0.6) +
  geom_text_repel(data = env_scores,
                  aes(x = RDA1 * arrow_mult, y = RDA2 * arrow_mult,
                      label = nutrient_physical_custom_labels[parameter]),
                  colour = "grey20", size = 3.2, fontface = "bold", segment.color = NA,
                  max.overlaps = Inf, bg.color = "white", bg.r = 0.15) +
  geom_segment(data = species_scores,
               aes(x = 0, y = 0, xend = RDA1 * arrow_mult, yend = RDA2 * arrow_mult),
               arrow = arrow(length = unit(0.12, "cm")), colour = "#B2182B",
               linewidth = 0.3, alpha = 0.6) +
  geom_text_repel(data = species_scores,
                  aes(x = RDA1 * arrow_mult, y = RDA2 * arrow_mult,
                      label = custom_disease_prevalence_labels[disease]),
                  colour = "#B2182B", size = 2.6, alpha = 0.85, segment.color = NA,
                  max.overlaps = Inf, bg.color = "white", bg.r = 0.15) +
  scale_colour_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  coord_equal() +
  theme_bw(base_size = 12) +
  labs(title = "RDA: Coral Disease Composition Constrained by Water Quality",
       x = axis_labels[1], y = axis_labels[2]) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/RDA Disease Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
rda_disease_plot
dev.off()

#============================================
# 9.3. Checking the RDA  Coral Disease Model
#============================================

#Check for multicollinearity among predictors
vif.cca(disease_rda)

#Check how much the water quality predictors actually explain
RsquareAdj(disease_rda)

#Check that RDA (linear) is the correct ordination method
nonzero_rows <- rowSums(rda_disease_response) > 0
decorana(rda_disease_response[nonzero_rows, ])

#=====================================
# 9.4. RDA for Reef Health Indicators
#=====================================

health_indicator_response <- rda_data %>% select(bleaching_prevalence, worm_infestation_prevalence, coral_killing_sponge_prevalence,
                                                 predation_prevalence, growth_anomalies_prevalence)

health_indicator_response_hell <- decostand(health_indicator_response, method = "hellinger")
health_indicator_response_hell[is.na(health_indicator_response_hell)] <- 0

health_rda <- rda(health_indicator_response_hell ~ ., data = rda_wq_predictors)

anova(health_rda, permutations = 9999)
anova(health_rda, by = "margin", permutations = 9999)

#======================================
# 9.5. RDA Coral Health Indicator Plot
#======================================

health_summary <- summary(health_rda)
health_axis_labels <- paste0(
  c("RDA1", "RDA2"), " (",
  round(100 * health_rda$CCA$eig[1:2] / health_rda$tot.chi, 1), "%)")

health_site_scores <- as.data.frame(scores(health_rda, display = "sites", scaling = 2)) %>%
  mutate(site = rda_data$site)

health_species_scores <- as.data.frame(scores(health_rda, display = "species", scaling = 2)) %>%
  mutate(indicator = rownames(.))

health_env_scores <- as.data.frame(scores(health_rda, display = "bp", scaling = 2)) %>%
  mutate(parameter = rownames(.))

health_arrow_mult <- 0.8 * max(abs(c(health_site_scores$RDA1, health_site_scores$RDA2))) /
  max(abs(c(health_species_scores$RDA1, health_species_scores$RDA2,
            health_env_scores$RDA1, health_env_scores$RDA2)))

rda_health_plot <- ggplot() +
  geom_point(data = health_site_scores, aes(x = RDA1, y = RDA2, colour = site), size = 2, alpha = 0.6) +
  stat_ellipse(data = health_site_scores, aes(x = RDA1, y = RDA2, colour = site), linewidth = 0.4, alpha = 0.5) +
  geom_segment(data = health_env_scores,
               aes(x = 0, y = 0, xend = RDA1 * health_arrow_mult, yend = RDA2 * health_arrow_mult),
               arrow = arrow(length = unit(0.2, "cm")), colour = "grey20", linewidth = 0.6) +
  geom_text_repel(data = health_env_scores,
                  aes(x = RDA1 * health_arrow_mult, y = RDA2 * health_arrow_mult,
                      label = nutrient_physical_custom_labels[parameter]),
                  colour = "grey20", size = 3.2, fontface = "bold", segment.color = NA,
                  max.overlaps = Inf, bg.color = "white", bg.r = 0.15) +
  geom_segment(data = health_species_scores,
               aes(x = 0, y = 0, xend = RDA1 * health_arrow_mult, yend = RDA2 * health_arrow_mult),
               arrow = arrow(length = unit(0.12, "cm")), colour = "#B2182B",
               linewidth = 0.3, alpha = 0.6) +
  geom_text_repel(data = health_species_scores,
                  aes(x = RDA1 * health_arrow_mult, y = RDA2 * health_arrow_mult,
                      label = custom_disease_prevalence_labels[indicator]),
                  colour = "#B2182B", size = 2.6, alpha = 0.85, segment.color = NA,
                  max.overlaps = Inf, bg.color = "white", bg.r = 0.15) +
  scale_colour_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  coord_equal() +
  theme_bw(base_size = 12) +
  labs(title = "RDA: Health Indicator Composition Constrained by Water Quality",
       x = health_axis_labels[1], y = health_axis_labels[2]) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/RDA Health Indicator Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
rda_health_plot
dev.off()

#==========================================
# 9.6. Checking RDA Health Indicator Model
#==========================================

#Check for multicollinearity among predictors
vif.cca(health_rda)

#Check how much the water quality predictors actually explain
RsquareAdj(health_rda)

#Check that RDA (linear) is the correct ordination method
nonzero_rows <- rowSums(health_indicator_response) > 0
decorana(health_indicator_response[nonzero_rows, ])

#=================
# 9.7. RDA Biplot
#=================

rda_biplot <- (
  (rda_disease_plot + labs(title = "Coral disease composition")) |
    (rda_health_plot  + labs(title = "Health indicator composition"))) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Redundancy Analysis: Coral Health Constrained by Water Quality",
    tag_levels = "A",
    theme = theme(plot.title = element_text(face = "bold", size = 16, hjust = 0.5))
  ) &
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
    plot.tag = element_text(face = "bold", size = 16),
    panel.grid.minor = element_blank()
  )

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/RDA Biplot.png",
    width = 40, height = 22, units = "cm", res = 300)
rda_biplot
dev.off()
#====================================
# 10. PERMANOVA on Disease Composition
#====================================
#PERMANOVA: Disease Prevalence Composition Explained by Water Quality + Site
permanova_data <- coral_disease_prevalence_data %>%
  inner_join(master_data %>% select(survey_id, pH, salinity, dissolved_oxygen, orthophosphate_ppm, n_nitrates_ppm,
                                    nitrites_ppb, ammonia_ammonium_ppm, temperature, depth), by = "survey_id") %>%
  drop_na()

permanova_disease_response <- permanova_data %>% select(
  ulcerative_white_spots_prevalence, skeletal_eroding_band_prevalence, white_syndrome_prevalence, brown_band_prevalence, 
  black_band_prevalence, yellow_band_prevalence)

permanova_wq_predictors <- permanova_data %>% select(
  pH, salinity, dissolved_oxygen, orthophosphate_ppm, n_nitrates_ppm,
  nitrites_ppb, ammonia_ammonium_ppm, temperature) %>% scale() %>% as.data.frame()

permanova_disease_response_hell <- decostand(permanova_disease_response, method = "hellinger")
permanova_disease_response_hell[is.na(permanova_disease_response_hell)] <- 0


disease_permanova <- adonis2(
  permanova_disease_response_hell ~ pH + salinity + dissolved_oxygen + orthophosphate_ppm +
    n_nitrates_ppm + nitrites_ppb + ammonia_ammonium_ppm + temperature + site + factor(depth),
  data = bind_cols(permanova_wq_predictors, site = permanova_data$site, depth = permanova_data$depth),
  method = "euclidean", by = "margin", permutations = 9999)

disease_permanova

#Check homogeneity of multivariate dispersion by site (PERMANOVA assumption)
disease_dist <- vegdist(permanova_disease_response_hell, method = "euclidean")
disease_betadisper <- betadisper(disease_dist, permanova_data$site)

anova(disease_betadisper)
permutest(disease_betadisper, permutations = 9999)

#Pairwise site comparisons if the site term is significant
site_pairs <- combn(unique(permanova_data$site), 2, simplify = FALSE)

pairwise_disease_permanova <- map_dfr(site_pairs, function(pair) {
  keep <- permanova_data$site %in% pair
  result <- adonis2(
    permanova_disease_response_hell[keep, ] ~ site,
    data = data.frame(site = permanova_data$site[keep]), method = "euclidean", permutations = 9999)
  tibble(
    site_a = pair[1], site_b = pair[2],
    R2 = result$R2[1], F_value = result$F[1], p_value = result$`Pr(>F)`[1])
}) %>%
  mutate(p_adjusted = p.adjust(p_value, method = "holm"))

pairwise_disease_permanova

#================================================
# 11. Non-metric Multidimensional Scaling (NMDS)
#================================================
#Run NMDS on Hellinger-transformed disease composition (keeps it comparable to the RDA/PERMANOVA)
nmds_data <-coral_disease_prevalence_data %>%
  inner_join(master_data %>% select(survey_id, pH, salinity, dissolved_oxygen, orthophosphate_ppm, n_nitrates_ppm,
                                    nitrites_ppb, ammonia_ammonium_ppm, temperature), by = "survey_id") %>%
  drop_na()

nmds_disease_response <- nmds_data %>% select(
  ulcerative_white_spots_prevalence, skeletal_eroding_band_prevalence, white_syndrome_prevalence, brown_band_prevalence, 
  black_band_prevalence, yellow_band_prevalence)

nmds_wq_predictors <- nmds_data %>% select(
  pH, salinity, dissolved_oxygen, orthophosphate_ppm, n_nitrates_ppm,
  nitrites_ppb, ammonia_ammonium_ppm, temperature) %>% scale() %>% as.data.frame()

nmds_disease_response_hell <- decostand(nmds_disease_response, method = "hellinger")
nmds_disease_response_hell[is.na(nmds_disease_response_hell)] <- 0

disease_nmds <- metaMDS(nmds_disease_response_hell, distance = "euclidean", k = 2, trymax = 100)

#Check stress (< 0.2 acceptable, < 0.1 good)
disease_nmds$stress
stressplot(disease_nmds)

#===================
# 11.1. NMDS plot
#===================
#Extract site scores and fit water quality vectors
nmds_site_scores <- as.data.frame(scores(disease_nmds, display = "sites")) %>%
  mutate(site = nmds_data$site)

nmds_species_scores <- as.data.frame(scores(disease_nmds, display = "species")) %>%
  mutate(disease = rownames(.))

nmds_envfit <- envfit(disease_nmds, nmds_wq_predictors, permutations = 9999, na.rm = TRUE)

nmds_env_scores <- as.data.frame(scores(nmds_envfit, display = "vectors")) %>%
  mutate(parameter = rownames(.), r2 = nmds_envfit$vectors$r, p_value = nmds_envfit$vectors$pvals)

#Arrow scaling (env and disease vectors scaled separately since they're on different magnitudes)
nmds_arrow_mult <- 0.8 * max(abs(c(nmds_site_scores$NMDS1, nmds_site_scores$NMDS2))) /
  max(abs(c(nmds_env_scores$NMDS1, nmds_env_scores$NMDS2)))

nmds_disease_arrow_mult <- 0.8 * max(abs(c(nmds_site_scores$NMDS1, nmds_site_scores$NMDS2))) /
  max(abs(c(nmds_species_scores$NMDS1, nmds_species_scores$NMDS2)))

nmds_plot <- ggplot() +
  geom_point(data = nmds_site_scores, aes(x = NMDS1, y = NMDS2, colour = site), size = 2, alpha = 0.6) +
  stat_ellipse(data = nmds_site_scores, aes(x = NMDS1, y = NMDS2, colour = site), linewidth = 0.4, alpha = 0.5) +
  geom_segment(data = nmds_species_scores,
               aes(x = 0, y = 0, xend = NMDS1 * nmds_disease_arrow_mult, yend = NMDS2 * nmds_disease_arrow_mult),
               arrow = arrow(length = unit(0.12, "cm")), colour = "#B2182B", linewidth = 0.3, alpha = 0.6) +
  geom_text_repel(data = nmds_species_scores,
                  aes(x = NMDS1 * nmds_disease_arrow_mult, y = NMDS2 * nmds_disease_arrow_mult,
                      label = custom_disease_prevalence_labels[disease]),
                  colour = "#B2182B", size = 2.6, alpha = 0.85, segment.color = NA,
                  max.overlaps = Inf, bg.color = "white", bg.r = 0.15) +
  geom_segment(data = nmds_env_scores %>% filter(p_value < 0.05),
               aes(x = 0, y = 0, xend = NMDS1 * nmds_arrow_mult, yend = NMDS2 * nmds_arrow_mult),
               arrow = arrow(length = unit(0.2, "cm")), colour = "grey20", linewidth = 0.6) +
  geom_text_repel(data = nmds_env_scores %>% filter(p_value < 0.05),
                  aes(x = NMDS1 * nmds_arrow_mult, y = NMDS2 * nmds_arrow_mult,
                      label = nutrient_physical_custom_labels[parameter]),
                  colour = "grey20", size = 3.2, fontface = "bold", segment.color = NA,
                  max.overlaps = Inf, bg.color = "white", bg.r = 0.15) +
  scale_colour_brewer(palette = "Set2", name = "Study Site", labels = custom_site_labels) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  coord_equal() +
  theme_bw(base_size = 12) +
  labs(title = "NMDS: Coral Disease Composition by Site",
       subtitle = paste0("Stress = ", round(disease_nmds$stress, 3), "; water quality vectors shown for p < 0.05"),
       x = "NMDS1", y = "NMDS2") +
  theme(plot.title = element_text(face = "bold", hjust = 0.5), plot.subtitle = element_text(hjust = 0.5))

png("C:/Users/brown/Desktop/Uni Work/SCIDIV5000/Research Project R Project/Final Plots/NMDS Plot.png",
    width = 30, height = 30, units = 'cm', res = 300)
nmds_plot
dev.off()
