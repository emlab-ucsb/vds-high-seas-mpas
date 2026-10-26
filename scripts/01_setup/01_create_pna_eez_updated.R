## ::::::::::::::::::::::::::::::::::::::::::
## Script name: 01_create_pna_eez_updated.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2022-07-13
## Purpose:
## Create a geopackage of the PNA EEZs and "patch 10", the rest of the WCPFC
## skipjack assessment area (non-PNA waters and high seas) with land removed
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Inputs: Marine Regions World EEZ v11 (data/raw/World_EEZ_v11_20191118_gpkg/)
##         Natural Earth 1:10m countries (rnaturalearthhires package)
## Output: data/processed/pna_eezs_and_patch_10.gpkg
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load libraries
library(here)          # For safe file paths
library(tidyverse)     # General data wrangling
library(sf)            # Spatial functions
library(rmapshaper)    # For ms_simplify() and ms_erase()
library(rnaturalearth) # Land polygons (via rnaturalearthhires)

# Source setup script
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf_use_s2(FALSE)

# PNA members, plus Tokelau (a New Zealand territory)
pna_iso3 <- c("FSM", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TUV", "TKL")

#### PNA EEZs ####

# Simplify geometries, which makes the code run much faster
pna <- st_read(file.path(dir_raw_data, "World_EEZ_v11_20191118_gpkg", "eez_v11.gpkg"), quiet = TRUE) %>%
  janitor::clean_names() %>%
  filter(iso_sov1 %in% pna_iso3 | iso_ter1 %in% pna_iso3) %>%
  ms_simplify(keep_shapes = TRUE, sys = FALSE) %>%
  select(iso_ter1, iso_sov1, geoname, area_km2)

#### Patch 10 ####

# WCPFC skipjack assessment area
assessment_extent <- data.frame(x = c(120, -150, -150, 110, 110, 120),
                                y = c(50, 50, -20, -20, 20, 20)) %>%
  st_as_sf(coords = c("x", "y"), crs = 4326) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast(to = "POLYGON")

# Get land within the assessment area (110E to 150W). Crop on each side of the
# dateline before shifting longitudes to 0-360, which would otherwise distort
# countries that cross the prime meridian (0 degrees, far outside the area).
land <- ne_countries(scale = "large", returnclass = "sf") %>%
  st_make_valid()

land <- bind_rows(st_crop(land, xmin = 110, xmax = 180, ymin = -20, ymax = 50),
                  st_crop(land, xmin = -180, xmax = -150, ymin = -20, ymax = 50)) %>%
  st_shift_longitude()

# Natural Earth's PNG coastline doesn't line up with the PNG EEZ, which leaves
# slivers between them. Fill these by combining the PNG EEZ with PNG land and
# removing holes, then erasing the land.
png_land <- filter(land, iso_a3 == "PNG")

png_eez_and_land <- pna %>%
  filter(iso_ter1 == "PNG") %>%
  bind_rows(rename(png_land, geom = geometry)) %>%
  summarize(geom = st_union(geom)) %>%
  nngeo::st_remove_holes()

png_fixed <- png_eez_and_land %>%
  ms_erase(png_land) %>%
  rename(geom = geometry)

pna_fixed <- bind_rows(png_fixed, filter(pna, iso_ter1 != "PNG"))

# Patch 10 is the assessment area minus the PNA EEZs and land
patch_10 <- st_difference(st_shift_longitude(assessment_extent),
                          st_shift_longitude(nngeo::st_remove_holes(st_union(pna_fixed)))) %>%
  ms_erase(png_eez_and_land) %>%
  ms_erase(land) %>%
  rename(geom = geometry) %>%
  mutate(iso_ter1 = "HS",
         iso_sov1 = "HS",
         geoname = "Non-PNA waters and High Seas",
         area_km2 = NA_real_)

#### Combine and save ####

# EEZ areas are from Marine Regions; patch 10 area is calculated from the final
# geometry
pna_eezs_and_patch_10 <- bind_rows(st_shift_longitude(pna), patch_10) %>%
  group_by(iso_ter1, iso_sov1, geoname, area_km2) %>%
  summarize(geom = st_union(geom)) %>% # Combine geometries from the same EEZ
  ungroup() %>%
  st_make_valid() %>%
  st_wrap_dateline() %>% # Unshift longitude
  mutate(area_km2 = if_else(iso_ter1 == "HS", as.numeric(st_area(geom))/1e6, area_km2))

st_write(pna_eezs_and_patch_10,
         file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg"),
         append = FALSE)
