## ::::::::::::::::::::::::::::::::::::::::::
## Script name: calculate_relative_eez_area.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2023-09-11
## Purpose:
## Calculate total area (sq. km) and relative area for the PNA EEZs
## and patch 10 (non-PNA patch)
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## PNA EEZ areas are from Marine Regions. The patch 10 area is calculated
## from its geometry in 01_create_pna_eez_updated.R.
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load libraries
library(sf)
library(tidyverse)
library(here)

# Source setup script
source(here("scripts", "directories.R"))

# Load data
pna_eezs_and_patch_10 <- st_read(file.path(
  dir_processed_data,
  "pna_eezs_and_patch_10.gpkg"
))

# Sum areas by territory, keeping patch 10 (HS) last
pna_areas <- pna_eezs_and_patch_10 %>%
  st_drop_geometry() %>%
  group_by(iso_ter1) %>%
  summarise(area_km2 = sum(area_km2)) %>%
  ungroup() %>%
  arrange(iso_ter1 == "HS")

# Calculate relative areas
pna_areas <- pna_areas %>%
  mutate(prop_area = area_km2 / sum(area_km2))

# Save
write.csv(
  pna_areas,
  file.path(dir_processed_data, "relative_area.csv"),
  row.names = F
)
