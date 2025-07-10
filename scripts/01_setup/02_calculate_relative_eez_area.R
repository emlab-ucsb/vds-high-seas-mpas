## ::::::::::::::::::::::::::::::::::::::::::
## Script name: calculate_relative_eez_area.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2023-09-11
## Purpose:
## Calculate total area (sq. km) and relative area for the PNA EEZs
## and patch 10 (non-PNA patch)
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## We want to use the Marine Regions EEZ size for the PNA countries, but
## we also need to calculate a relative size for our non-PNA patch
## which we can calculate within 1% difference using st_read()
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load libraries
library(sf)
library(tidyverse)
library(here)

# Source setup script
source(here("scripts", "directories.R"))

# Load data - without high seas
pna_no_hs <- st_read(file.path(project_path, "data", "processed", "pna_eezs_updated.gpkg"))

# Load data - with high seas (patch 10)
pna_hs <- st_read(file.path(project_path, "data", "processed", "pna_eezs_and_patch_10.gpkg"))

# Drop geometries, and only care about the areas
pna_no_hs <- pna_no_hs %>% 
  st_drop_geometry() %>% 
  group_by(iso_ter1) %>% 
  summarise(area_km2 = sum(area_km2)) %>% 
  ungroup()

pna_hs <- pna_hs %>% 
  mutate(area_km2 = as.numeric(st_area(.)/1e6)) %>% 
  st_drop_geometry() %>% 
  group_by(iso_ter1) %>% 
  summarise(area_km2 = sum(area_km2)) %>% 
  ungroup()

# Keep only relevant locations from each file
pna_areas <- pna_no_hs %>% 
  bind_rows(pna_hs %>% filter(iso_ter1 == "HS"))

# Calculate relative areas 
pna_areas <- pna_areas %>% 
  mutate(prop_area = area_km2/sum(area_km2))

# Save
write.csv(pna_areas, file.path(dir_processed_data, "relative_area.csv"), row.names = F)
