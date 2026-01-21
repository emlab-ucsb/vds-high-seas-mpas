## ::::::::::::::::::::::::::::::::::::::::::
## Script name: create_biomass_polygons_HS.R
## Author: Danielle Ferraro and Echelle Burns, emLab, UC Santa Barbara
## Date: 2024-02-26
## Purpose:
## Calculate the proportion of biomass in the nonPNA patch that is within high seas areas
## ::::::::::::::::::::::::::::::::::::::::::
## Notes: 
## 
## Inputs: extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
## Outputs: displaced_biomass_scenarios_HS.csv
##
## Biomass layers sourced from extrapolated Bell et al. 2021 layers
## We define current biomass as the 2015-2022 average under RCP 4.5 from Bell et al, 
## but we also calculate the values for other RCPs as well (and all species)
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load packages
library(here)
library(raster)
library(tidyverse)
library(sf)
library(fasterize)

# Source setup script with filepaths and vector data
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf::sf_use_s2(FALSE)

# Select years to take the average of
years_selected <- paste0("X", 2015:2022)

# Load in bell et al data - cleaned and extrapolated PNA-wide raster layers
bell_proc_data_path <- file.path(dir_processed_data, "bell-biomass-rasters-processed")

for(file in list.files(bell_proc_data_path, pattern = "updated_res")) { 
  if(grepl(".Rdata|historical|.csv", file)) { next }
  assign(paste0(str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][1], "_pna_biomass_", 
                str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][2], "_extrapolated_mt_updated_res"), 
         raster::stack(file.path(bell_proc_data_path, file)))
}

# Grab the average
for(i in ls()[grepl("extrapolated_mt_updated_res$", ls())]) {
  update <- eval(as.name(i))[[years_selected]] %>% calc(mean, na.rm = T)
  assign(i, update)
}

# Load in patch data
pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg")) %>%
  st_shift_longitude()

# Create new polygons for calculation of biomass in nonPNA patch vs HS later
patch_10 <- pna_eezs_and_patch_10 %>% 
  filter(iso_ter1 == "HS") %>% 
  mutate(iso_ter1 = "nonPNA") %>% 
  dplyr::select(iso_ter1)

hs <- st_read(file.path(dir_processed_data, "high_seas_20250130.gpkg")) %>% 
  st_shift_longitude() %>% 
  mutate(iso_ter1 = "HS")

patch_10 <- patch_10 %>% 
  bind_rows(hs)

#### Process data ####

# Define all combinations of rasters with the two patch_10 polygons (HS and nonPNA)
inputs <- expand.grid(bounds = unique(patch_10$iso_ter1),
                      rast = str_subset(ls(), "extrapolated"), 
                      stringsAsFactors = FALSE)

# Function to sum biomass within a polygon
calc_biomass_in_polygon <- function(rast, bounds, option = "sf") {
  
  bounds <- filter(patch_10, iso_ter1 == bounds)
  
  if(option == "sf") { 
    masked_rast <- get(rast) %>% 
      mask(bounds)
  } else if(option == "raster") { 
    bounds_rast <- rasterize(bounds, get(rast), method = "ngb")
    masked_rast <- get(rast)*bounds_rast
    }
  
  sum_biomass <- cellStats(masked_rast, sum)
  
  return(sum_biomass)
}

# Apply function
biomass_outputs <- inputs %>%
  mutate(biomass = pmap_dbl(list(rast, bounds), calc_biomass_in_polygon)) # Takes a couple mins

# Re-run test using raster math
biomass_outputs_rast <- inputs %>%
  mutate(biomass = pmap_dbl(list(rast, bounds, option = "raster"), calc_biomass_in_polygon))

# Check the difference quickly
biomass_outputs %>% 
  rename(biomass_sf = biomass) %>% 
  left_join(biomass_outputs_rast %>% 
              rename(biomass_rast = biomass))

# Get proportion of nonPNA biomass that's in the HS
R_HS <- biomass_outputs %>% 
  pivot_wider(names_from = bounds, values_from = biomass) %>% 
  mutate(displaced = nonPNA - HS,
         R_e = HS/nonPNA, 
         species_code = str_extract(rast, "skj|yft|bet"),
         species = case_when(species_code == "skj" ~ "skipjack", 
                             species_code == "yft" ~ "yellowfin", 
                             species_code == "bet" ~ "bigeye"),
         rcp = as.numeric(str_extract(rast, "4.5|8.5")),
         scenario = "Protect HS", 
         scenario_clean = "protect_hs")

# Save
write_csv(R_HS,
          file = file.path(dir_processed_data, 
                           paste0("displaced_biomass_scenarios_HS_", 
                                  str_remove_all(Sys.Date(), "-"), 
                                  ".csv")))
