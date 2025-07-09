## ---------------------------
## Script name: save_parameter_table.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2025-03-05
## Purpose:
## Save parameter table for our paper's SI
## ---------------------------
## Notes:
##   
## ---------------------------

#### Setup ####

library(tidyverse)
library(readxl)
library(here)

# Set directories, load libraries, read in model parameters
source(here("scripts", "02_model", "00_model_setup.R"))

# Read in table of several model parameters
param_table <- read_csv(here::here("scripts", "02_model", "model_parameter_table.csv")) %>%
  filter(fishery == params$fishery,
         species == params$species) 

# Add H*
param_table <- param_table %>% 
  bind_rows(data.frame("fishery" = "purse_seine",
                       "species" = "skipjack", 
                       "parameter" = "H*", 
                       "value" = H_star, 
                       "description" = "Harvest estimated for the spawning biomass for a recent time period", 
                       "source" = "Estimated from a Pella-Tomlinson model fit to the maximum sustainable yield and spawning biomass at the maximum sustainable yield in Castillo Jordan et al. (2022) Table 4", 
                       "label" = "$H^{*}$", 
                       "notes" = NA))

# Add discount rate
param_table <- param_table %>% 
  bind_rows(data.frame(fishery = "purse_seine",
                       species = "skipjack", 
                       parameter = "delta", 
                       value = disc_rate, 
                       description = "Discount rate; adds value to revenues in the present and near future relative to the distant future", 
                       source = "Yeeting et al. (2018)", 
                       label = "$\\delta$", 
                       notes = NA))

# Add value to params table for q but the way we do it depends on the length of q
if(length(q) > 1) { 
  param_table <- param_table %>% 
    mutate(value = case_when(parameter == "q" & is.na(value) ~ as.character(paste0(signif(q, 3), " (", names(EEZi), ")", collapse = ", ")),
                             TRUE ~ as.character(value)))
} else { 
  param_table <- param_table %>% 
    mutate(value = case_when(parameter == "q" & is.na(value) ~ signif(q, 3),
                             TRUE ~ value)) }

# Add other values to parameter table and format numbers
param_table <- param_table %>%
  mutate(value = if_else(parameter %in% c("K", "Cnow", "H*", "p", "E", "Bmsy"), scales::comma(as.numeric(value), accuracy = 1), as.character(value)),
         value = case_when(parameter == "beta" ~ as.character(beta), 
                           parameter == "Bnow" & is.na(value) ~ scales::comma(Bnow),
                           parameter == "R_0" & is.na(value) ~ as.character(paste0(signif(R0_vec_4.5, 3), " (", names(EEZi), ")", collapse = ", ")),
                           parameter == "f" & is.na(value) ~ as.character(paste0(signif(fvec_now, 3), " (", names(EEZi), ")", collapse = ", ")),
                           parameter == "base_theta" ~ paste0(signif(base_theta, 3)),
                           parameter == "c" ~ paste0(signif(c, 3)),
                           parameter == "E_nonPNA" ~ scales::comma(nonPNA_E),
                           parameter == "patch_area" & is.na(value) ~ paste0(scales::comma(area_km), " (", names(area_km), ")", collapse = ", "),
                           TRUE ~ value),
         label = case_when(parameter == "f" ~ paste0("$f_{i,", params$start_fvec_year, "}$"),
                           parameter == "Bnow" ~ "$B$", # Remove the "now" subscript to match equations
                           TRUE ~ label),
         # Replace "patch" with "model area"
         description = case_when(parameter == "f" ~ paste("Proportions of tuna biomass in each model area in", params$start_fvec_year, "under RCP", params$start_fvec_rcp, "used as the starting distribution of biomass in the model"),
                                 parameter == "patch_area" ~ "Area (sq. km) of each model area",
                                 parameter == "q" ~ "Calculated using catch and biomass from Castillo Jordan et al. (2022), the PNA Total Allocated Effort ($\bar{E}$), the total scaled estimated effort from Global Fishing Watch data for the non-PNA area ($\bar{E}_{nonPNA}$), and area (sq. km) of each model area ($a_i$)",
                                 TRUE ~ description)) 

# Style and save table
param_table %>%
  filter(!parameter %in% c("A_MPA", "A_HR", "Bc_B0", "R_i_4.5", "R_i_8.5", "R_i_hist")) %>% 
  mutate(parameter = factor(parameter, levels = c("K", "H*", "Cnow", "B_Bmsy", "Bmsy", "Bnow", "r", 
                                                  "base_theta", "beta", "p", "E", "E_nonPNA", "delta", "q", 
                                                  "patch_area", "c", "f", "R0"))) %>% 
  arrange(parameter) %>% 
  dplyr::select(label, value, description, source) %>%
  mutate_all(str_replace_all, "non-PNA patch", "non-PNA area") %>%
  mutate_all(str_replace_all, "HS", "nonPNA") %>% 
  mutate_all(str_replace_all, "HiS", "HS") %>% 
  write_csv(., file = file.path(dir_tables, paste0("model_parameters_", Sys.Date(), ".csv")))

            