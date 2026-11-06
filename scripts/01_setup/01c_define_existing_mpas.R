## ::::::::::::::::::::::::::::::::::::::::::
## Script name: 01c_define_existing_mpas.R
## Author: Echelle Burns and Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2026-11-02
## Purpose:
## Define the existing fully and highly protected MPAs within the model area
## (PNA EEZs and the rest of patch 10), as of the end of 2023
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## MPA polygons sourced from MPAtlas (https://mpatlas.org), exported September
## 2026. The raw data is not included in this repository due to size and is
## ignored by git (see .gitignore). To run this script, place the MPAtlas
## export folder in data/raw/ at the path given in Inputs below.
## Inputs: data/processed/pna_eezs_and_patch_10.gpkg (01_create_pna_eez_updated.R)
##         MPAtlas export (data/raw/mpatlas_export_geo_w_tables_2026-09-14.gdb/
##           mpatlas_published_summary_export_2026-09-14.gdb/)
## Outputs: data/processed/existing_mpas_in_model_area.gpkg
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load libraries
library(here) # For safe file paths
library(tidyverse) # General data wrangling
library(sf) # Spatial functions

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

# Read in the designated and implemented MPAs with boundaries from the MPAtlas
# export (proposed MPAs and MPAs without boundaries are in other layers)
mpas <- st_read(
  file.path(
    dir_raw_data,
    "mpatlas_export_geo_w_tables_2026-09-14.gdb",
    "mpatlas_published_summary_export_2026-09-14.gdb"
  ),
  layer = "MPA_zone_designated_implemented_poly",
  quiet = TRUE
)

#### Filter MPAs ####

# Only include MPAs with full or high protection that were implemented by the
# end of 2023. MPA Guide "full" and "high" protection replace the
# no_take == "All" field of the 2020 MPAtlas data. MPAs without dates are kept
# if their stage is implemented or actively managed. Dates are stored as text
# of varying precision (YYYY, YYYY-MM, or YYYY-MM-DD), so compare years
cutoff_year <- 2023

mpas <- mpas |>
  mutate(
    designated_year = as.integer(substr(designated_date, 1, 4)),
    implemented_year = as.integer(substr(implemented_date, 1, 4))
  ) |>
  filter(
    protection_mpaguide_level %in% c("full", "high"),
    establishment_stage %in% c("implemented", "actively managed"),
    is.na(designated_year) | designated_year <= cutoff_year,
    is.na(implemented_year) | implemented_year <= cutoff_year
  ) |>
  st_make_valid()

#### Assign MPAs to the model area ####

# Include MPAs in non-PNA areas
mpas_hs <- mpas |>
  st_intersection(
    pna_eezs_and_patch_10 |> filter(iso_ter1 == "HS") |> st_geometry()
  ) |>
  mutate(country = "HS")

# Include MPAs within the PNA area
mpas_joined <- mpas |>
  filter(country %in% unique(pna_eezs_and_patch_10$iso_ter1)) |>
  bind_rows(mpas_hs) |>
  rename(iso_ter1 = country)

#### Save ####

st_write(
  mpas_joined,
  file.path(dir_processed_data, "existing_mpas_in_model_area.gpkg"),
  append = FALSE
)
