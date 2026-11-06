## ::::::::::::::::::::::::::::::::::::::::::
## Script name: create_biomass_polygons_bookends.R
## Author: Echelle Burns and Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2026-01-22
## Purpose:
## Generate bookend MPA scenarios for the PNA:
## protecting 30% of the area of each EEZ while
## targeting the areas of minimum/maximum biomass
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##
## Inputs: extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
##         mpa_percent.csv
## Outputs: displaced_biomass_bookends.csv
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

# Load in the percentage of MPA coverage by EEZ (% area)
existing_mpa_areas <- read_csv(file.path(dir_processed_data, "mpa_percent.csv")) |> 
  dplyr::filter(!is.na(eez_area)) |>
  dplyr::select(iso_ter1, prop_eez_area = eez_area) |> 
  deframe()

# Load in the geopackage of existing MPA polygons in each EEZ
existing_mpa_polygons <- sf::st_read(file.path(dir_processed_data,
                                       "existing_mpas_in_model_area.gpkg")) %>% 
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


# For each patch, grab the top X% and bottom X% of biomass
# Here, X = 30% - the % of the EEZ area already protected in MPAs.

mpa_area_target <- 0.3

top_bottom <- purrr::map2(.x = inputs$country,
                          .y = inputs$biomass_layer, 
                          .f = ~{
                           # Filter for the country of interest
                           country <- pna_eezs_and_patch_10 %>% 
                             filter(iso_ter1 == .x)

                            # Filter for the existing MPA polygons in that country
                            mpa_polygons <- existing_mpa_polygons %>% 
                             filter(iso_ter1 == .x)
                          
                           # Crop and mask the bell data to that country and inverse mask existing MPAs
                           country_data <- get(.y) %>% 
                             #crop(., country) %>% 
                             mask(., country, touches = TRUE) %>%
                             mask(., mpa_polygons, inverse = TRUE, touches = TRUE) %>%
                             # Keep unique layer names - the second mask removes them
                             setNames(., names(get(.y)))
                           
                           # Grab the means of the selected years
                           country_data <- country_data[[years_selected]] %>% 
                             terra::app(., mean, na.rm = T)
                           
                           # Calculate cell areas, and then the proportion of cell areas
                           country_cell_areas <- terra::cellSize(country_data) %>% 
                             #crop(., country) %>% 
                             mask(., country, touches = TRUE) %>% 
                             terra::as.data.frame(., xy = TRUE) %>% 
                             mutate(prop_total_area = area/sum(area))

                          # Calculate additional X% area needed to reach 30% protection
                          # If the country already has >30% protection, then set to 0
                          addtl_area_for_30 <- if_else(
                            (mpa_area_target - existing_mpa_areas[.x]) > 0,
                            (mpa_area_target - existing_mpa_areas[.x]),
                            0)

                           # Calculate top and bottom values that make up X% of the EEZ
                           output <- terra::as.data.frame(country_data, xy = TRUE) %>% 
                             left_join(., country_cell_areas %>% dplyr::select(-area)) %>% 
                             # Accumulate area from each end separately so top and bottom selections
                             # can't overlap (for targets <= 50%) and the bottom isn't shrunk by
                             # existing MPA cells, which count toward prop_total_area but are masked out here
                             arrange(desc(mean)) %>%
                             mutate(cum_sum_top = cumsum(prop_total_area),
                                    top_values = cum_sum_top <= addtl_area_for_30) %>%
                             arrange(mean) %>%
                             mutate(cum_sum_bottom = cumsum(prop_total_area),
                                    bottom_values = cum_sum_bottom <= addtl_area_for_30,
                                    total_biomass = sum(mean)) %>%
                             group_by(top_values) %>% 
                             # Keeping 0s instead of NAs allows us to retain Palau where no additional area is needed
                             mutate(top_values_biomass = ifelse(top_values, sum(mean, na.rm = T), 0), 
                                    top_values_biomass_prop = ifelse(top_values, sum(mean, na.rm = T)/total_biomass, 0)) %>% 
                             ungroup() %>% 
                             group_by(bottom_values) %>% 
                             mutate(bottom_values_biomass = ifelse(bottom_values, sum(mean, na.rm = T), 0), 
                                    bottom_values_biomass_prop = ifelse(bottom_values, sum(mean, na.rm = T)/total_biomass, 0)) %>% 
                             ungroup() %>% 
                             mutate(iso_ter1 = .x) %>%
                             dplyr::select(iso_ter1, everything())

                            # Append species and rcp data
                            output %>% 
                              mutate(species = str_extract(.y, "bet|skj|yft"),
                                      rcp = str_extract(.y, "4.5|8.5")) |> 
                              dplyr::select(species, rcp, everything())
                          })

# Combine outputs
displaced_biomass_gridded <- top_bottom |> 
  bind_rows()

# Inspect maps to validate

# Highest biomass
displaced_biomass_gridded |> 
  filter(top_values) |> 
  dplyr::select(species, rcp, iso_ter1, x, y, top_values_biomass_prop) |>
  ggplot(data = _) +
  geom_tile(mapping = aes(x = x, y = y, fill = top_values_biomass_prop)) +
  geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
  geom_sf(data = existing_mpa_polygons, fill = "gray50", alpha = 0.5, linewidth = 0.1) +
  scale_fill_viridis_c() +
  facet_wrap(rcp~species) +
  coord_sf() + 
  labs(fill = "Proportion of biomass within additional area to reach 30% of each EEZ", 
       title = "Adding area to reach 30% MPA coverage using cells with the highest biomass") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8))

# Lowest biomass
displaced_biomass_gridded |> 
  filter(bottom_values) |> 
  dplyr::select(species, rcp, iso_ter1, x, y, bottom_values_biomass_prop) |>
  ggplot(data = _) +
  geom_tile(mapping = aes(x = x, y = y, fill = bottom_values_biomass_prop)) +
  geom_sf(data = pna_eezs_and_patch_10, fill = NA, color = "black", linewidth = 0.05) +
  geom_sf(data = existing_mpa_polygons, fill = "gray50", alpha = 0.5, linewidth = 0.1) +
  scale_fill_viridis_c() +
  facet_wrap(rcp~species) +
  coord_sf() + 
  labs(fill = "Proportion of biomass within additional area to reach 30% of each EEZ", 
       title = "Adding area to reach 30% MPA coverage using cells with the lowest biomass") + 
  theme_void() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8))

# Wrangle and summarize into the desired output format 

# High biomass data frame - preserves country data for countries already at target (Palau)
top <- displaced_biomass_gridded |> 
  dplyr::select(-top_values) |>
  dplyr::select(species, rcp, iso_ter1, total_biomass, starts_with(c("top"))) |>
  distinct() |> 
  group_by(species, rcp, iso_ter1, total_biomass) |>
  summarize(top_values_biomass = sum(top_values_biomass),
            top_values_biomass_prop = sum(top_values_biomass_prop)) |>
  ungroup() |> 
  mutate(scenario_clean = "High biomass",
         scenario = "high_biomass") |>
  rename_with(~str_remove(.x, "top_values_"), starts_with("top_"))

# Low biomass data frame - preserves country data for countries already at target (Palau)
bottom <- displaced_biomass_gridded |> 
  dplyr::select(-bottom_values) |>
  dplyr::select(species, rcp, iso_ter1, total_biomass, starts_with(c("bottom"))) |>
  distinct() |> 
  group_by(species, rcp, iso_ter1, total_biomass) |>
  summarize(bottom_values_biomass = sum(bottom_values_biomass),
            bottom_values_biomass_prop = sum(bottom_values_biomass_prop)) |>
  ungroup() |> 
  mutate(scenario_clean = "Low biomass",
         scenario = "low_biomass") |>
  rename_with(~str_remove(.x, "bottom_values_"), starts_with("bottom_"))

# Combine summary data
displaced_biomass <- bind_rows(top, bottom) |> 
  rename(displaced_biomass = biomass,
         displaced_biomass_prop = biomass_prop)

# Save outputs
write_csv(displaced_biomass, file.path(dir_processed_data, "displaced_biomass_bookends.csv"))

# Check to see what proportion of the PNA's total biomass are in these
# two scenarios

displaced_biomass |> 
  group_by(scenario_clean, species, rcp) |> 
  summarize(total_displaced = sum(displaced_biomass, na.rm = T),
            total_displaced_prop = sum(displaced_biomass, na.rm = T)/sum(total_biomass),
            total_biomass = sum(total_biomass, na.rm = T)) |> 
  relocate(total_displaced_prop, .after = last_col()) |>
  ungroup() |> 
  knitr::kable(digits = 3)

# Get total displaced biomass by adding those values to the R0 values

# Read in R0 data, containing biomass/effort hidden by existing MPAs in all patches. We are only using displaced biomass.
R0_vec <- read_csv(file.path(dir_processed_data, "mpa_percent.csv")) |> 
  filter(species == "skipjack", rcp == 4.5) |> 
  dplyr::select(iso_ter1, biomass) |> 
  deframe()

displaced_biomass |> 
  mutate(R0 = R0_vec[as.character(iso_ter1)],
         total_displaced = displaced_biomass + R0) |> 
  group_by(scenario_clean, species, rcp) |> 
  summarize(total_displaced = sum(total_displaced, na.rm = T),
            total_displaced_prop = sum(total_displaced, na.rm = T)/sum(total_biomass))
