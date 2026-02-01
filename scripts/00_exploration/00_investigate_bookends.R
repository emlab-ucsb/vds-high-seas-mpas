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

# Load in the PNA EEZs and patches
pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg")) %>% 
  st_shift_longitude()

# Define the file path to the processed Bell data
bell_proc_data_path <- file.path(dir_processed_data, "bell-biomass-rasters-processed")

# Load in the files of interest and rename as [species]_pna_biomass_[rcp] as they are read in
file_list <- list.files(bell_proc_data_path, pattern = "updated_res")

for(file in file_list) { 
  assign(paste0(str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][1], "_pna_biomass_",
                str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][2]), 
         terra::rast(file.path(bell_proc_data_path, file)))
}

# Define the years of interest for averaging
years_selected <- paste0("X", 2015:2022)

# Generate a data frame of all combinations of biomass layer (species+ RCP) and country
inputs <- data.frame(biomass_layer = ls(pattern = "pna_biomass")) %>% # Doesn't work with native pipe (unless adding an anon fxn) 
          # Exclude high seas
          expand_grid(country = unique(pna_eezs_and_patch_10$iso_ter1)[unique(pna_eezs_and_patch_10$iso_ter1) != "HS"]) 

# For each patch, grab the top 30% and bottom 30% of biomass
top_bottom <- purrr::map2(.x = inputs$country,
                          .y = inputs$biomass_layer, 
                          .f = ~{
                           # Filter for the country of interest
                           country <- pna_eezs_and_patch_10 %>% 
                             filter(iso_ter1 == .x)
                           
                           # Crop and mask the bell data to that country
                           country_data <- get(.y) %>% 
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
                           output <- terra::as.data.frame(country_data, xy = TRUE) %>% 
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
                             ungroup() %>% 
                             mutate(iso_ter1 = .x) %>%
                             select(iso_ter1, everything())

                            # Append species and rcp data
                            output %>% 
                              mutate(species = str_extract(.y, "bet|skj|yft"),
                                      rcp = str_extract(.y, "4.5|8.5")) |> 
                              select(species, rcp, everything())
                         })

# Combine outputs
displaced_biomass_gridded <- top_bottom |> 
  bind_rows() |>
  mutate(scenario = case_when(top_values ~ "High biomass",
                                  bottom_values ~ "Low biomass"),
          scenario_clean = case_when(top_values ~ "high_biomass",
                                    bottom_values ~ "low_biomass")) |> 
  select(scenario, scenario_clean, everything()) |> 
  # Remove cells that are not in either top or bottom values
  filter(top_values | bottom_values)

# Inspect maps to validate

# Highest biomass
displaced_biomass_gridded |> 
  filter(top_values) |> 
  select(scenario, scenario_clean, species, rcp, iso_ter1, x, y, top_values_biomass_prop) |>
  ggplot(data = _) +
  geom_tile(mapping = aes(x = x, y = y, fill = top_values_biomass_prop)) +
  geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
  scale_fill_viridis_c() +
  facet_wrap(rcp~species) +
  coord_sf() + 
  labs(fill = "Proportion of biomass within 30% of each EEZ", 
       title = "30% area coverage using cells with the highest biomass") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8))

# Lowest biomass
displaced_biomass_gridded |> 
  filter(bottom_values) |> 
  select(scenario, scenario_clean, species, rcp, iso_ter1, x, y, bottom_values_biomass_prop) |>
  ggplot(data = _) +
  geom_tile(mapping = aes(x = x, y = y, fill = bottom_values_biomass_prop)) +
  geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
  scale_fill_viridis_c() +
  facet_wrap(rcp~species) +
  coord_sf() + 
  labs(fill = "Proportion of biomass within 30% of each EEZ", 
       title = "30% area coverage using cells with the lowest biomass") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8))

# Wrangle and summarize into the desired output format 

# High biomass data frame
top <- displaced_biomass_gridded |> 
  filter(top_values) |> 
  select(-top_values) |>
  select(scenario, scenario_clean, species, rcp, iso_ter1, total_biomass, starts_with(c("top"))) |> 
  distinct() |> 
  rename_with(~str_remove(.x, "top_values_"), starts_with("top_"))
# Low biomass data frame
bottom <- displaced_biomass_gridded |> 
  filter(bottom_values) |> 
  select(-bottom_values) |> 
  select(scenario, scenario_clean, species, rcp, iso_ter1, total_biomass, starts_with(c("bottom"))) |> 
  distinct() |> 
  rename_with(~str_remove(.x, "bottom_values_"), starts_with("bottom"))

# Combine summary data
displaced_biomass <- bind_rows(top, bottom) |> 
  rename(displaced_biomass = biomass,
         displaced_biomass_prop = biomass_prop)

# Save outputs
write_csv(displaced_biomass, file.path(dir_processed_data, "displaced_biomass_bookends.csv"))

# # Convert to rasters of the top and bottom 30%
# top_rasters <- purrr::map(.x = 1:length(top_bottom), 
#                           .f = ~{terra::rast(x = top_bottom[[.x]] %>% dplyr::select(x, y, top_values_biomass_prop), type = "xyz") %>% 
#                             extend(., get(inputs$biomass_layer[.x]))}) %>% 
#   sprc(.) %>%
#   merge(.)

# bottom_rasters <- purrr::map(.x = 1:length(top_bottom), 
#                              .f = ~{terra::rast(x = top_bottom[[.x]] %>% dplyr::select(x, y, bottom_values_biomass_prop), type = "xyz") %>% 
#                                extend(., bell_data)}) %>% 
#   sprc(.) %>%
#   merge(.)

# # Make some pretty plots
# ggplot() + 
#   geom_tile(data = top_rasters %>% terra::as.data.frame(., xy = TRUE),
#             mapping = aes(x = x, y = y, fill = top_values_biomass_prop)) + 
#   geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
#   scale_fill_viridis_c() + 
#   coord_sf() + 
#   labs(fill = "Proportion of biomass within 30% of each EEZ", 
#        title = "30% area coverage using cells with the highest biomass") + 
#   theme_void() + 
#   theme(legend.position = "bottom", 
#         legend.title = element_text(vjust = 0.8))

# ggplot() + 
#   geom_tile(data = bottom_rasters %>% terra::as.data.frame(., xy = TRUE),
#             mapping = aes(x = x, y = y, fill = bottom_values_biomass_prop)) + 
#   geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
#   scale_fill_viridis_c() + 
#   coord_sf() + 
#   labs(fill = "Proportion of biomass within 30% of each EEZ", 
#        title = "30% area coverage using cells with the lowest biomass") + 
#   theme_void() + 
#   theme(legend.position = "bottom", 
#         legend.title = element_text(vjust = 0.8))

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
