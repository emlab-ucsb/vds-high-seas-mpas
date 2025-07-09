## ::::::::::::::::::::::::::::::::::::::::::
## Script name: calculate_catch_in_pna.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2024-12-20
## Purpose:
## Calculate the amount and percentage of the total
## skipjack catch in the WCPO that is caught in the PNA
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Data was downloaded from the WCPFC website 
## below on 2024-12-20: 
## https://www.wcpfc.int/doc/annual-catch-estimates-eezshigh-seas-area
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(tidyverse)
library(readxl)
library(here)

source(here("scripts", "directories.R"))

#### Load data ####

catch <- read_excel(file.path(dir_raw_data, "Catch_by_EEZ_for_web (2024-11-14).xlsx"), 
sheet = "Data")

eez_key <- read_excel(file.path(dir_raw_data, "Catch_by_EEZ_for_web (2024-11-14).xlsx"), 
                    sheet = "AREAS")

#### Process data ####

pna_eezs <- c("FM", "NR", "PW", "KI", "SB", "TK", "MH", "PG", "TV")

# Plot
catch %>% 
  mutate(in_pna = ez_id %in% pna_eezs) %>% 
  group_by(yr, in_pna) %>% 
  summarize(sum_catch = sum(skj_c)) %>%
  ggplot(aes(x = yr, y = sum_catch, fill = in_pna)) +
  geom_area(position = "fill") +
  labs(x = "Year",
       y = "Proportion of SKJ catch in WCPO",
       fill = "In PNA")

# Proportion of catch in/out of PNA per year
catch %>% 
  mutate(in_pna = ez_id %in% pna_eezs) %>% 
  group_by(yr, in_pna) %>% 
  summarize(sum_catch = sum(skj_c)) %>%
  group_by(yr) %>%
  mutate(prop_catch = sum_catch / sum(sum_catch)) %>% 
  ungroup() %>% 
  filter(in_pna) %>% 
  mutate(mean = mean(sum_catch),
         mean_prop = mean(prop_catch))
