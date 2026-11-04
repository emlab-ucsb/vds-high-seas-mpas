## ---------------------------
## Script name: extend_biomass_polygons.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2024-03-07
## Purpose:
## Expand the biomass layers to include the entire stock assessment area
## ---------------------------
## Notes:
##
## Inputs: all_bell_tuna_rasters (extracted biomass data from Bell et al. 2021 data layers)
## Outputs: extrapolated_bell_raster_[species]_[rcp].tif
##
## Biomass layers sourced from Bell et al. 2021 layers
## We define current biomass as the 2015-2022 average under RCP 4.5 from Bell et al
## ---------------------------

#### Setup ####
# Load packages
library(here)
library(sf)
library(raster)
library(dplyr)
library(fasterize)
library(cowplot)
library(tidyverse)

# Source setup script with filepaths and vector data
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf::sf_use_s2(FALSE) 

# Load in bell et al data
load(file.path(dir_processed_data, "bell-biomass-rasters-extracted", "all_bell_tuna_rasters.Rdata"))

# Load in patch data
pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg")) %>%
  st_shift_longitude()

# Adjust the maximum for the modeled data from Bell et al. 
# Incredibly large values are the results of boundary effects and should be ignored (pers. comms with Inna Senina)
# For the Bell et al. paper, they use a statistical maximum of mean + 3 sd to cap the upper bounds
for(i in ls()[grepl("multi_model_mean_annual", ls())]){ 
  temp_ras <- eval(as.name(i))
  means <- cellStats(temp_ras, mean)
  sds <- cellStats(temp_ras, sd)
  mean_3sd <- means + 3*sds
  
  for(j in 1:length(means)) { 
    temp_ras[[j]][temp_ras[[j]] > mean_3sd[j]] <- mean_3sd[j]
  }
  
  assign(paste0(gsub("multi_model_mean_annual_rcp4.5_|multi_model_mean_annual_rcp8.5_|multi_model_mean_annual_", "", i), 
                "_pna_biomass", gsub("multi_model_mean_annual|rcp|_bet|_skj|_yft", "", i)), 
         temp_ras)
}

#############################
### Generate the new data ###
#############################

# The IDW using 100 nearest neighbors seems like the best option because it predicts
# identical values for overlapping areas, and the peripheries are reasonable
# Another key differentiating factor is that we're actually extrapolating the data
# because we're predicting outside of our spatial range of reference points. Let's 
# make sure that the file paths/names reflect this.

extended_rasters <- purrr::map(.x = list(skj_pna_biomass_4.5,
                                         skj_pna_biomass_8.5,
                                         bet_pna_biomass_4.5,
                                         bet_pna_biomass_8.5,
                                         yft_pna_biomass_4.5,
                                         yft_pna_biomass_8.5), 
                               .f = ~ {
                                 extend(.x, suppressWarnings(suppressMessages(st_bbox(pna_eezs_and_patch_10 %>% st_buffer(., 1)))))
                               }
)

names(extended_rasters) <- c("skj_pna_biomass_4.5",
                             "skj_pna_biomass_8.5",
                             "bet_pna_biomass_4.5",
                             "bet_pna_biomass_8.5",
                             "yft_pna_biomass_4.5",
                             "yft_pna_biomass_8.5") 

# Create planning grid with same resolution and extent
planning_grid <- raster(ext = extent(extended_rasters[[1]]),
                        crs = crs(extended_rasters[[1]]), resolution = res(extended_rasters[[1]]))

planning_grid_df <- as.data.frame(planning_grid, xy = TRUE)
coordinates(planning_grid_df) <- ~x+y
gridded(planning_grid_df) <- TRUE

idw <- purrr::map(.x = names(extended_rasters),
                  .f = ~{
                    result_stack <- NULL

                    for(i in names(eval(as.name(.x)))) {
                      df <- as.data.frame(eval(as.name(.x)), xy = TRUE) %>%
                        dplyr::select(x, y, all_of(i)) %>%
                        filter(!is.na(i)) %>% 
                        rename(value = all_of(i))
                      
                      coordinates(df) <- ~x+y

                      model <- raster(gstat::idw(value~1, df, planning_grid_df, nmax = 100)) 
                      
                      names(model) <- i

                      result_stack <- c(result_stack, model)
                  }
                    result_stack <- result_stack %>% unlist() %>% stack()
                    
                    crs(result_stack) <- crs(planning_grid)

                    result_stack
                    },
                  .progress = TRUE)

names(idw) <- names(extended_rasters)

# Check variation
variation <- purrr::map(.x = names(idw),
                        .f = ~{
                          (idw[[.x]]-extended_rasters[[.x]])/extended_rasters[[.x]]
                        })

names(variation) <- names(idw)

# Looks good - we can save these now
for(i in names(idw)) { 
  terra::writeRaster(terra::rast(idw[[i]]), 
                     file.path(dir_processed_data, "bell-biomass-rasters-processed", paste0("extrapolated_bell_raster_", gsub("_pna_biomass", "", i), ".tif")), 
                     overwrite = TRUE) }

