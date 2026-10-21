## ::::::::::::::::::::::::::::::::::::::::::
## Script name: calculate_biomass_redistribution.R
## Author: Danielle Ferraro & Echelle Burns, emLab, UC Santa Barbara
## Date: updated 2024-12-06
## Purpose:
##
## Create
## (1) a data frame with biomass (mt) and proportion of
## biomass in each PNA country and the non-PNA patch per year per RCP
## scenario from Bell et al. 2021. We use this to obtain tuna biomass
## redistribution vectors (fvec) for the model.
## (2) a data frame of proportional changes in total biomass in the
## model area relative to the first year. We use this to scale carrying
## capacity (K) in each timestep of the model to reflect climate change.
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##
## Inputs: extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
## Outputs: pna_skj_yft_bet_bell_biomass_projections.csv
##          bell_biomass_k_scalar.csv
##
## Biomass layers from Bell et al. 2021 were cleaned and extrapolated to
## the entire study area using idw extrapolation.
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load packages
library(here)
library(sf)
library(raster)
library(tidyverse)

# Source setup script
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf::sf_use_s2(FALSE)

#### Load data ####
bell_proc_data_path <- file.path(
  dir_processed_data,
  "bell-biomass-rasters-processed"
)

# Load in rasters of Bell et al data - cleaned and extrapolated data
file_list <- list.files(bell_proc_data_path, pattern = "updated_res_")

# Rename the files as we read them in
for (file in file_list) {
  assign(
    paste0(
      str_split(
        gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file),
        "_"
      )[[1]][1],
      "_pna_biomass_",
      str_split(
        gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file),
        "_"
      )[[1]][2]
    ),
    raster::stack(file.path(bell_proc_data_path, file))
  )
}

# Read in the model patches and shift to match the rasters
pna_eezs_and_patch_10 <- st_read(file.path(
  dir_processed_data,
  "pna_eezs_and_patch_10.gpkg"
)) %>%
  st_shift_longitude()

#### Process biomass distribution data ####

# Get proportion of biomass in each PNA EEZ and nonPNA patch every year
# Define all combinations of rasters with the 10 patch polygons
inputs <- expand.grid(
  bounds = unique(pna_eezs_and_patch_10$iso_ter1),
  rast = str_subset(ls(), "pna_biomass"),
  stringsAsFactors = FALSE
)

# Function to sum biomass within a polygon
calc_biomass_in_polygon <- function(rast, bounds) {
  polygon <- filter(pna_eezs_and_patch_10, iso_ter1 == bounds)

  masked_rast <- get(rast) %>%
    mask(polygon)

  sum_biomass <- cellStats(masked_rast, sum, na.rm = TRUE)

  output <- tibble(
    species = case_when(
      str_extract(rast, "skj|yft|bet") == "skj" ~ "skipjack",
      str_extract(rast, "skj|yft|bet") == "yft" ~ "yellowfin",
      str_extract(rast, "skj|yft|bet") == "bet" ~ "bigeye"
    ),
    rcp = as.numeric(str_extract(rast, "4.5|8.5|historical")), # "Historical" will covert to NA
    year = as.numeric(str_remove(names(masked_rast), "X")),
    iso_ter1 = bounds,
    biomass_mt = as.numeric(sum_biomass)
  )

  return(output)
}

# The following takes a while: ~30 minutes total
# To be consistent with the other calculations, I'm using the crop + mask functions instead of
# exactextract (which is way faster). The exactextract doesn't work well with the calculate_mpa_percent
# bit of our processing because sometimes MPAs overlap

tictoc::tic()
pna_biomass_projections <- map2(
  .x = inputs$rast,
  .y = inputs$bounds,
  .f = calc_biomass_in_polygon
) %>%
  bind_rows() %>%
  group_by(species, rcp, year) %>%
  mutate(prop_biomass = biomass_mt / sum(biomass_mt)) %>%
  ungroup()
tictoc::toc()

# Checking to make sure outputs seems right:
pna_biomass_projections %>%
  filter(rcp == 4.5 & species == "skipjack" & year == 2022) %>% # current conditions
  dplyr::select(biomass_mt) %>%
  sum() # Original Bnow from 2022 stock assessment was 3,978,300 mt

# calculate ENSO
## Using the ONI Climate index (https://climatedataguide.ucar.edu/climate-data/nino-sst-indices-nino-12-3-34-4-oni-and-tni)
## to pull out months that correspond to El Niño or La Niña events. The ONI uses a
## 3-month running mean, and to be classified as a full-fledged El Niño or La Niña,
## the anomalies must exceed +0.5C or -0.5C for at least five consecutive months.
## We use the ONI to categorize months as:
## - El Niño (above average sea surface temperature): ONI > 0.5 for five consecutive months
## - La Niña (below average sea surface temperature): ONI < -0.5 for five consecutive months
##- Neutral (average sea surface temperature): all other months
## We then classify years as El Niño, La Niña, or neutral years based on the majority
## of monthly classifications

# ENSO data
enso <- read.delim(
  file.path(dir_raw_data, "oni_data.txt"),
  header = FALSE,
  skip = 1
) %>%
  slice(-c(74:nrow(.))) %>%
  mutate(V1 = gsub(" ", "/t", str_squish(V1))) %>%
  separate(
    V1,
    sep = "/t",
    into = c(
      "year",
      "jan",
      "feb",
      "mar",
      "apr",
      "may",
      "jun",
      "jul",
      "aug",
      "sep",
      "oct",
      "nov",
      "dec"
    )
  ) %>%
  pivot_longer(jan:dec, names_to = "month", values_to = "oni") %>%
  mutate(oni = as.numeric(oni)) %>%
  filter(oni > -90) %>% # -99.90 seems to be the no data value
  mutate(
    enso = case_when(
      oni > 0.5 ~ "potential el nino",
      oni < -0.5 ~ "potential la nina",
      TRUE ~ "neutral"
    ),
    enso_ticks = 0,
    enso_ticks = case_when(
      (enso == lag(enso, 1) &
        enso == lag(enso, 2) &
        enso == lag(enso, 3) &
        enso == lag(enso, 4) &
        enso != "neutral") | # match 4 behind you
        (enso == lag(enso, 1) &
          enso == lead(enso, 1) &
          enso == lead(enso, 2) &
          enso == lead(enso, 3) &
          enso != "neutral") | # match 1 behind you, 3 ahead of you
        (enso == lag(enso, 1) &
          enso == lag(enso, 2) &
          enso == lead(enso, 1) &
          enso == lead(enso, 2) &
          enso != "neutral") | # match 2 behind you, 2 ahead of you
        (enso == lag(enso, 1) &
          enso == lag(enso, 2) &
          enso == lag(enso, 3) &
          enso == lead(enso, 1) &
          enso != "neutral") | # match 3 behind you, 1 ahead of you
        (enso == lead(enso, 1) &
          enso == lead(enso, 2) &
          enso == lead(enso, 3) &
          enso == lead(enso, 4) &
          enso != "neutral") | # match 4 ahead of you
        (enso == lead(enso, 1) &
          enso == lag(enso, 1) &
          enso == lag(enso, 2) &
          enso == lag(enso, 3) &
          enso != "neutral") | # match 1 ahead of you, 3 behind you
        (enso == lead(enso, 1) &
          enso == lead(enso, 2) &
          enso == lag(enso, 1) &
          enso == lag(enso, 2) &
          enso != "neutral") | # match 2 ahead of you, 2 behind you
        (enso == lead(enso, 1) &
          enso == lead(enso, 2) &
          enso == lead(enso, 3) &
          enso == lag(enso, 1) &
          enso != "neutral") ~ 1, # match 3 ahead of you, 1 behind you
      TRUE ~ 0
    ),
    enso = ifelse(enso_ticks == 1, gsub("potential ", "", enso), "neutral")
  ) %>%
  dplyr::select(-enso_ticks) %>%
  mutate(month_val = rep(1:12, length.out = nrow(.))) %>%
  mutate(month_year = paste(month_val, year, sep = "|")) %>%
  group_by(year, enso) %>%
  summarise(perc_months = n() / 12) %>%
  ungroup() %>%
  group_by(year) %>%
  slice_max(., order_by = perc_months, n = 1, with_ties = F) %>%
  ungroup() %>%
  mutate(year = as.numeric(year))

# Add ENSO to dataset
pna_biomass_projections <- pna_biomass_projections %>%
  left_join(
    .,
    enso %>%
      dplyr::select(year, enso)
  )

# Save the outputs
pna_biomass_projections <- pna_biomass_projections %>%
  dplyr::select(year, rcp, iso_ter1, biomass_mt, prop_biomass, species, enso)

write_csv(
  pna_biomass_projections,
  file.path(
    dir_processed_data,
    "pna_skj_yft_bet_bell_biomass_projections.csv"
  )
)

#### Process carrying capacity scalar data ####

# Calculate proportional change in biomass each year
# relative to start year (to scale carrying capacity with).
# The chosen start year is 2023, RCP 4.5

# Start year = 2023, RCP 4.5
projected_start_biomass <- pna_biomass_projections %>%
  filter(dplyr::near(year, 2023), rcp == 4.5) %>%
  group_by(species) %>%
  summarize(start_biomass_mt = sum(biomass_mt)) %>%
  ungroup()

# Calculate projected scalars
projected <- pna_biomass_projections %>%
  filter(year >= 2023) %>% # 2023 is the start year in the model
  group_by(species, year, rcp) %>%
  summarize(sum_biomass_mt = sum(biomass_mt)) %>%
  ungroup() %>%
  left_join(projected_start_biomass) %>%
  mutate(prop_biomass_change = sum_biomass_mt / start_biomass_mt)

# Calculate historical scalars
historical <- pna_biomass_projections %>%
  filter(year <= 2010) %>% # Hindcast data is 1980-2010
  group_by(species, year) %>%
  summarize(sum_biomass_mt = sum(biomass_mt)) %>%
  ungroup() %>%
  left_join(projected_start_biomass) %>%
  mutate(prop_biomass_change = sum_biomass_mt / start_biomass_mt)

# Combine historical and projected
k_scalar_data <- bind_rows(historical, projected) %>%
  dplyr::select(species, year, rcp, everything()) %>%
  arrange(species, year)

# Save data
write_csv(
  k_scalar_data,
  file.path(dir_processed_data, "bell_biomass_k_scalar.csv")
)
