## ---------------------------
## Script name: calculate_existing_mpa_percent.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2023-03-21
## Purpose:
## 1 - Calculate the percentage of area and current biomass
## in each EEZ that is within existing MPAs (R0)
## 2 - Generate figure of model patches and existing MPAs
## 3 - Save geopackage of existing MPAs 
## ---------------------------
## Biomass layers sourced from Bell et al. 2021 layers
## We define current biomass as the 2015-2022 average  
## under RCP 4.5 from Bell et al
##
## MPA polygons sourced from MPAtlas, downloaded December 2020.
## The raw data is not included in this repository due to size,
## but a cleaned version is saved in the processed data folder 
## and read in here (existing_mpas_in_model_area.gpkg).
##
## Inputs: existing_mpas_in_model_area.gpkg
##         extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
## 
## Outputs: mpa_percent.csv
##          
## ---------------------------

#### Setup ###

# Load libraries
library(here)       # For safe file paths
library(tidyverse)  # General data wrangling
library(sf)         # Spatial functions
library(raster)     # Raster functions
library(tmap)       # Spatial plotting 

# Setup script 
source(here("scripts","directories.R"))

sf_use_s2(FALSE)

# Process MPAtlas data
rerun <- FALSE
  
if(rerun) {

# Load data
# Grab MPAtlas screenshot - ignored, because file is too large for GitHub
mpas <- st_read(file.path(dir_raw_data, "mpatlas_20201223_clean"))

# Grab PNA areas for cropping
pna_eezs_and_patch_10 <- st_read(file.path(dir_processed_data,
                                             "pna_eezs_and_patch_10.gpkg"))

# Only include mpas with full protection
mpas <- mpas %>% 
  filter(no_take == "All" & implemente == 1) %>%  # all no take MPAs and implemented
  st_make_valid() 

# Include mpas in non-PNA areas
mpas_hs <- mpas %>% 
  sf::st_intersection(., pna_eezs_and_patch_10 %>% filter(iso_ter1 == "HS") %>% st_geometry()) %>% 
  mutate(country = "HS") 

# Include mpas within the pna area
mpas_joined <- mpas %>%
  filter(country %in% unique(pna_eezs_and_patch_10$iso_ter1)) %>% 
  bind_rows(mpas_hs) %>% 
  rename(iso_ter1 = country)

# Save geopackage of existing MPAs

st_write(mpas_joined, 
         file.path(dir_processed_data, "existing_mpas_in_model_area.gpkg"), append = F)
} else {
  mpas_joined <- st_read(file.path(dir_processed_data, "existing_mpas_in_model_area.gpkg"))
  pna_eezs_and_patch_10 <- st_read(file.path(dir_processed_data,
                                             "pna_eezs_and_patch_10.gpkg"))
}


# Plot existing MPAs 
patch_colors <-  RColorBrewer::brewer.pal(10, "Set3")

existing_mpas <- ggplot() + 
  geom_sf(data = pna_eezs_and_patch_10 %>% st_shift_longitude() %>% 
            mutate(iso_ter1 = factor(iso_ter1, levels = c("FSM", "HS", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TKL", "TUV"), 
                                     labels = c("FSM", "nonPNA", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TKL", "TUV"))), 
          mapping = aes(fill = iso_ter1), color = "black", lwd = 0.1) + 
  geom_sf(data = mpas_joined %>% st_shift_longitude(), fill = NA, color = "black", lwd = 0.1) + 
  ggpattern::geom_sf_pattern(data = mpas_joined %>% st_shift_longitude() %>% 
                               mutate(title = "Existing MPA"), 
                             pattern = 'stripe', fill = NA, color = NA,
                             # pattern_fill = "black", 
                             # pattern_fill = 'black',
                             # pattern_fill2 = 'black',
                             mapping = aes(pattern_fill = title),
                             pattern_spacing = 0.01, 
                             pattern_density = 0.2, 
                             pattern_size = 0.1) + 
  scale_fill_manual(name = "", values = patch_colors, guide = guide_legend(order = 1)) + 
  ggpattern::scale_pattern_fill_manual(name = "", values = c("Existing MPA" = "black"), 
                                       guide = guide_legend(order = 2)) + 
  theme_void(base_size = 12) +
  theme(panel.border = element_blank())

# ggsave(file.path(dir_figures, "existing_mpas.png"), existing_mpas, 
#        dpi = 600, bg = "white", width = 8, height = 4, units = "in")

###
# EEZ
### 

# Calculate percent coverage
perc_coverage_mpa <- NULL 

for(i in unique(pna_eezs_and_patch_10$iso_ter1)) { 
  
  mpa_num <- mpas_joined %>% filter(iso_ter1 == i)
  if(nrow(mpa_num) == 0) { 
    total_mpa <- 0
  } else { 
      total_mpa <- as.numeric(st_area(mpas_joined %>%
                                        filter(iso_ter1 == i) %>% 
                                        st_union()))/1e6 %>% sum()}
  
  perc_coverage_mpa <- perc_coverage_mpa %>% 
    bind_rows(data.frame("layer" = "eez_area", 
                         "iso_ter1" = i, 
                         "total_eez" = as.numeric(st_area(pna_eezs_and_patch_10 %>%
                                                            filter(iso_ter1 == i) %>% 
                                                            st_union()))/1e6 %>% sum(), 
                         "total_mpa" = total_mpa) %>% 
                mutate(prop_eez = total_mpa/total_eez))
  }

### 
# Biomass
###

years_selected <- paste0("X", 2015:2022)

# Read in biomass layers
# We use the 'updated_res' files that are in the original proj
# but at a high resolution 

bell_proc_data_path <- file.path(dir_processed_data, "bell-biomass-rasters-processed")

file_list <- list.files(bell_proc_data_path,
                        pattern = "updated_res_") %>%
  grep(pattern = "historical", invert = TRUE, value = TRUE) # Skip the historical biomass files

# Rename the objects as we read them in - not sure the full renaming is needed?
for(file in file_list) {
  assign(paste0(str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][1], "_pna_biomass_",
                str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][2], "_extrapolated_split_mt_wgs84_crs"),
         raster::stack(file.path(bell_proc_data_path, file)))
}

# Calculate the average of the years selected
for(i in ls()[grepl("_extrapolated_split_mt_wgs84_crs$", ls())]) {
  update <- eval(as.name(i))[[years_selected]] %>% calc(mean, na.rm = T)
  assign(i, update)
}

# Quick plot of data - we have to shift the longitudes of the EEZs and MPAs to match
# these particular rasters!
tm_shape(skj_pna_biomass_4.5_extrapolated_split_mt_wgs84_crs) +
  tm_raster() +
  tm_shape(st_shift_longitude(pna_eezs_and_patch_10)) + 
  tm_borders() +
  tm_shape(st_shift_longitude(mpas_joined)) +
  tm_fill(fill = "gold", fill_alpha = 0.5)

# Calculate percent coverage
perc_coverage_biomass <- NULL 

pna_eezs_and_patch_10 <- st_shift_longitude(pna_eezs_and_patch_10)
mpas_joined <- st_shift_longitude(mpas_joined)

for(i in ls()[grepl("wgs84_crs$", ls())]) {
  
  for(j in unique(pna_eezs_and_patch_10$iso_ter1)) { 
    
    layer <- eval(as.name(i))
    
    mpas_joined_temp <- mpas_joined %>% filter(iso_ter1 == j)
    if(nrow(mpas_joined_temp) == 0) {
      mpa_tot <- 0
    } else { 
      mpa_tot <- layer %>% 
        raster::mask(pna_eezs_and_patch_10 %>% filter(iso_ter1 == j)) %>%
        raster::mask(., mpas_joined_temp) %>%
        terra::values() %>% 
        sum(na.rm = T)
    }
    
    perc_coverage_biomass <- perc_coverage_biomass %>% 
      bind_rows(data.frame("layer" = paste0(ifelse(grepl("extrapolated", i), "extrapolated_", ""),"biomass"),
                           "species" = gsub("_pna_biomass_|extrapolated_|4.5_|8.5_|split_mt|_wgs84_crs", "", i),
                           "rcp" = ifelse(grepl("4.5", i), 4.5, 8.5), 
                           "iso_ter1" = j,
                           "total_eez" = 
                             layer %>% 
                             raster::mask(pna_eezs_and_patch_10 %>% filter(iso_ter1 == j)) %>%
                             terra::values() %>% 
                             sum(na.rm = T), 
                           "total_mpa" = mpa_tot) %>% 
                  mutate(prop_eez = total_mpa/total_eez, 
                         species = case_when(species == "skj" ~ "skipjack", 
                                             species == "bet" ~ "bigeye", 
                                             species == "yft" ~ "yellowfin")))
    
  }
} 

# Combine
perc_coverage <- perc_coverage_mpa %>% 
  bind_rows(., perc_coverage_biomass) 

# Pivot to make more useful
perc_coverage <- perc_coverage %>% 
  dplyr::select(layer, iso_ter1, species, rcp, prop_eez) %>% 
  pivot_wider(names_from = layer, 
              values_from = prop_eez)

write_csv(perc_coverage %>% 
            rename(biomass = extrapolated_biomass), 
          file.path(dir_processed_data, "mpa_percent.csv"))

# Calculate PNA-wide percent coverage of area and biomass in MPAs
perc_coverage_mpa |> 
  summarise(total_eez = sum(total_eez), 
            total_mpa = sum(total_mpa)) |> 
  mutate(prop_eez = total_mpa/total_eez)

perc_coverage_biomass |> 
  group_by(species, rcp) |> 
  summarise(total_eez = sum(total_eez), 
            total_mpa = sum(total_mpa)) |> 
  mutate(prop_eez = total_mpa/total_eez)
