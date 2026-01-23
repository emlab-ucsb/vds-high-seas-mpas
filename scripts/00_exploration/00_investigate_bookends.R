## ::::::::::::::::::::::::::::::::::::::::::
## Script name: investigate_bookends.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2026-01-22
## Purpose:
## Investigate where the protection would be if we chose to use the
## minimum and maximum biomass areas to get to our 30% protection
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ###

# Load libraries
library(here)       # For safe file paths
library(tidyverse)  # General data wrangling
library(sf)         # Spatial functions
library(terra)      # Raster functions

# Source setup script
source(here("scripts", "directories.R"))

# Load in the data path
bell_proc_data_path <- file.path(dir_processed_data, "bell-biomass-rasters-processed")

# Load in the files of interest
bell_data <- terra::rast(file.path(bell_proc_data_path, "extrapolated_bell_rasters_mt_updated_res_skj_4.5.tif"))

pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg")) %>% 
  st_shift_longitude()

# Select the areas of interest
years_selected <- paste0("X", 2015:2022)

# For each patch, grab the top 30% and bottom 30% of biomass
top_bottom <- purrr::map(.x = unique(pna_eezs_and_patch_10$iso_ter1)[unique(pna_eezs_and_patch_10$iso_ter1) != "HS"], 
                         .f = ~{
                           # Filter for the country of interest
                           country <- pna_eezs_and_patch_10 %>% 
                             filter(iso_ter1 == .x)
                           
                           # Crop and mask the bell data to that country
                           country_data <- bell_data %>% 
                             #crop(., country) %>% 
                             mask(., country, touches = TRUE)
                           
                           # Grab the means of the selected years
                           country_data <- country_data[[years_selected]] %>% 
                             terra::app(., mean, na.rm = T)
                           
                           # Calculate cell areas, and then the proportion of cell areas
                           country_cell_areas <- terra::cellSize(country_data) %>% 
                             #crop(., country) %>% 
                             mask(., country, touches = TRUE) %>% 
                             terra::as.data.frame(., xy = TRUE) %>% 
                             mutate(prop_total_area = area/sum(area))
                           
                           # Calculate top and bottom values that make up 30% of the EEZ
                           terra::as.data.frame(country_data, xy = TRUE) %>% 
                             left_join(., country_cell_areas %>% dplyr::select(-area)) %>% 
                             arrange(desc(mean)) %>% 
                             mutate(cum_sum = cumsum(prop_total_area), 
                                    top_values = cum_sum <= 0.30, 
                                    bottom_values = cum_sum >= 0.70, 
                                    total_biomass = sum(mean)) %>%  
                             group_by(top_values) %>% 
                             mutate(top_values_biomass = ifelse(top_values, sum(mean, na.rm = T), NA), 
                                    top_values_biomass_prop = ifelse(top_values, sum(mean, na.rm = T)/total_biomass, NA)) %>% 
                             ungroup() %>% 
                             group_by(bottom_values) %>% 
                             mutate(bottom_values_biomass = ifelse(bottom_values, sum(mean, na.rm = T), NA), 
                                    bottom_values_biomass_prop = ifelse(bottom_values, sum(mean, na.rm = T)/total_biomass, NA)) %>% 
                             ungroup()
                         })

# Convert to rasters of the top and bottom 30%
top_rasters <- purrr::map(.x = 1:length(top_bottom), 
                          .f = ~{terra::rast(x = top_bottom[[.x]] %>% dplyr::select(x, y, top_values_biomass_prop), type = "xyz") %>% 
                            extend(., bell_data)}) %>% 
  sprc(.) %>%
  merge(.)

bottom_rasters <- purrr::map(.x = 1:length(top_bottom), 
                             .f = ~{terra::rast(x = top_bottom[[.x]] %>% dplyr::select(x, y, bottom_values_biomass_prop), type = "xyz") %>% 
                               extend(., bell_data)}) %>% 
  sprc(.) %>%
  merge(.)

# Make some pretty plots
ggplot() + 
  geom_tile(data = top_rasters %>% terra::as.data.frame(., xy = TRUE),
            mapping = aes(x = x, y = y, fill = top_values_biomass_prop)) + 
  geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
  scale_fill_viridis_c() + 
  coord_sf() + 
  labs(fill = "Proportion of biomass within 30% of each EEZ", 
       title = "30% area coverage using cells with the highest biomass") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8))

ggplot() + 
  geom_tile(data = bottom_rasters %>% terra::as.data.frame(., xy = TRUE),
            mapping = aes(x = x, y = y, fill = bottom_values_biomass_prop)) + 
  geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
  scale_fill_viridis_c() + 
  coord_sf() + 
  labs(fill = "Proportion of biomass within 30% of each EEZ", 
       title = "30% area coverage using cells with the lowest biomass") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8))

# Check to see what proportion of biomass in the total PNA are in these
# two scenarios
top_bottom %>%
  list_rbind() %>% 
  filter(!is.na(top_values_biomass)) %>% 
  distinct(total_biomass, top_values_biomass) %>% 
  mutate(total_prop = sum(top_values_biomass)/sum(total_biomass)) %>% 
  distinct(total_prop) %>% 
  pull(total_prop)

top_bottom %>%
  list_rbind() %>% 
  filter(!is.na(bottom_values_biomass)) %>% 
  distinct(total_biomass, bottom_values_biomass) %>% 
  mutate(total_prop = sum(bottom_values_biomass)/sum(total_biomass)) %>% 
  distinct(total_prop) %>% 
  pull(total_prop)
