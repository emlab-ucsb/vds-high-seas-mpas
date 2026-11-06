## ::::::::::::::::::::::::::::::::::::::::::
## Script name: 01b_create_high_seas.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-01-30
## Purpose:
## Create a geopackage of the high seas within patch 10, i.e., patch 10
## minus all EEZs
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Inputs: data/processed/pna_eezs_and_patch_10.gpkg (01_create_pna_eez_updated.R)
##         Marine Regions World EEZ v11 (data/raw/World_EEZ_v11_20191118_gpkg/)
## Outputs: data/processed/high_seas.gpkg
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load libraries
library(here) # For safe file paths
library(tidyverse) # General data wrangling
library(sf) # Spatial functions
library(rmapshaper) # For ms_simplify()

# Source setup script
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf_use_s2(FALSE)

#### Read in data ####

# Read in the PNA EEZs and patch 10 boundaries
pna_eezs_and_patch_10 <- st_read(
  file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg"),
  quiet = TRUE
)

# Read in the Marine Regions EEZs
eezs <- st_read(
  file.path(dir_raw_data, "World_EEZ_v11_20191118_gpkg", "eez_v11.gpkg"),
  quiet = TRUE
) |>
  st_make_valid() |>
  st_geometry()

#### Get high seas ####

# The model area crosses the antimeridian, so split it into left and right
# sides so that the union runs faster
pna_eezs_and_patch_10_left <- pna_eezs_and_patch_10 |>
  st_crop(xmin = -180, xmax = 0, ymin = -90, ymax = 90)

pna_eezs_and_patch_10_right <- pna_eezs_and_patch_10 |>
  st_crop(xmin = 0, xmax = 180, ymin = -90, ymax = 90)

# Remove all EEZs from patch 10 (leaving only the high seas)
hs_left <- st_difference(
  st_geometry(filter(pna_eezs_and_patch_10_left, iso_ter1 == "HS")),
  st_union(st_crop(eezs, pna_eezs_and_patch_10_left))
) |>
  st_collection_extract("POLYGON") # Removes slivers along antimeridian

hs_right <- st_difference(
  st_geometry(filter(pna_eezs_and_patch_10_right, iso_ter1 == "HS")),
  st_union(st_crop(eezs, pna_eezs_and_patch_10_right))
) |>
  st_collection_extract("POLYGON") # Removes slivers along antimeridian

# Combine both sides and simplify geometries as for patch 10, which makes
# subsequent code run much faster
hs <- c(hs_left, hs_right) |>
  st_union() |>
  ms_simplify()

st_write(hs, file.path(dir_processed_data, "high_seas.gpkg"), append = FALSE)
