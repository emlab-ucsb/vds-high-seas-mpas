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
## Kriging methods were adapted from Tamma Carleton's EDS-222 stats class (https://github.com/tcarleton/EDS-222-stats/tree/main)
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
# Load historical data
# -- not using historical data in this analysis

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

# Crop to PNA region
# snap = "out" argument keeps the cells on the outer edge of the raster that partially intersect with the EEZs
# skj_pna_biomass_4.5 <- crop(multi_model_mean_annual_rcp4.5_skj_capped, pna_eezs_and_patch_10, snap = "out") 
# skj_pna_biomass_8.5 <- crop(multi_model_mean_annual_rcp8.5_skj_capped, pna_eezs_and_patch_10, snap = "out")
# yft_pna_biomass_4.5 <- crop(multi_model_mean_annual_rcp4.5_yft_capped, pna_eezs_and_patch_10, snap = "out") 
# yft_pna_biomass_8.5 <- crop(multi_model_mean_annual_rcp8.5_yft_capped, pna_eezs_and_patch_10, snap = "out")
# bet_pna_biomass_4.5 <- crop(multi_model_mean_annual_rcp4.5_bet_capped, pna_eezs_and_patch_10, snap = "out") 
# bet_pna_biomass_8.5 <- crop(multi_model_mean_annual_rcp8.5_bet_capped, pna_eezs_and_patch_10, snap = "out")

###############
### Kriging ###
###############

# # Step 1: Create grid for new interpolations
# 
# planning_grid <- st_make_grid(pna_eezs_and_patch_10, cellsize = 2,
#                               offset = c(110.5, -22.5),
#                               crs = NA)
# 
# # Step 2: Create sf objects for kriging
# biomass_sf <-
#   map_df(.x =  c("bet_pna_biomass_4.5",
#                  "bet_pna_biomass_8.5",
#                   "skj_pna_biomass_4.5",
#                   "skj_pna_biomass_8.5",
#                   "yft_pna_biomass_4.5",
#                   "yft_pna_biomass_8.5"),
#         .f = ~{
#           as.data.frame(eval(as.name(.x)), xy = TRUE) %>%
#             st_as_sf(., coords = c("x", "y"), crs = 4326) %>%
#             cbind(st_coordinates(.)) %>%
#             mutate(species = case_when(grepl("bet", .x) ~ "bigeye",
#                                        grepl("skj", .x) ~ "skipjack",
#                                        grepl("yft", .x) ~ "yellowfin"),
#                    rcp = case_when(grepl("4.5", .x) ~ "4.5",
#                                    grepl("8.5", .x) ~ "8.5"))
#           })
# 
# # Test example first, before spending a ton of time
# temp <-
#   biomass_sf %>%
#   filter(species == "skipjack" & rcp == 4.5) %>%
#   st_drop_geometry() %>%
#   dplyr::select(X2011, species, rcp, X, Y) %>%
#   mutate(year = 2011) %>%
#   rename(value = 1) %>%
#   filter(!is.na(value))
# 
# coordinates(temp) <- ~X+Y
# 
# variogram <- automap::autofitVariogram(value~1, temp)
# 
# result <- gstat::krige(
#   value~1,
#   temp,
#   planning_grid,
#   model = variogram$var_model
# ) %>%
#   mutate(year = 2011,
#          species = "skipjack",
#          rcp = 4.5)
# 
# # Compare to original - using sf
# original <-
#   biomass_sf %>%
#   filter(species == "skipjack" & rcp == 4.5) %>%
#   st_drop_geometry() %>%
#   dplyr::select(X2011, species, rcp, X, Y) %>%
#   mutate(year = 2011) %>%
#   rename(value = 1) %>%
#   filter(!is.na(value))
# 
# difference <- original %>%
#   full_join(result %>%
#               dplyr::select(var1.pred, x, y) %>%
#               st_drop_geometry(), by = c("X" = "x", "Y" = "y")) %>%
#   mutate(difference = (var1.pred-value)/value) %>%
#   st_as_sf(., coords = c("X", "Y"), crs = 4326)
# 
# ggplot() + geom_sf(data = difference, mapping = aes(fill = difference), cex= 2)
# 
# # Compare to original using raster
# # Convert example to raster and plot results
# extended_raster <- extend(skj_pna_biomass_4.5[[1]], st_bbox(pna_eezs_and_patch_10))
# result_raster <- rasterize(result, extended_raster, field = "var1.pred")
# result_raster[result_raster < 0 ] <- 0
# 
# result_stack <- stack(extended_raster, result_raster, (result_raster - extended_raster)/extended_raster)
# names(result_stack) <- c('original', 'krigged', 'relative_difference')
# 
# tmap::tm_shape(result_stack) +
#   tmap::tm_raster() + 
#   tmap::tm_shape(pna_eezs_and_patch_10) + 
#   tmap::tm_borders(lwd = 0.1, col = "black")

####################################
### Thin-plate spline regression ###
####################################

# # Compare this to the way I was doing it earlier... 
# extended_df <- as.data.frame(extended_raster, xy = TRUE) %>%
#   filter(!is.na(X2011))
# 
# model <- fields::Tps(x = extended_df[, 1:2], Y = extended_df[,3])
# 
# output <- interpolate(extended_raster, model)
# output[output < 0] <- 0
# output <- output %>% 
#   mask(pna_eezs_and_patch_10)
# 
# result_stack <- stack(extended_raster, output, (output - extended_raster)/extended_raster)
# names(result_stack) <- c('original', 'thin_spline_regression', 'relative_difference')
# 
# tmap::tm_shape(result_stack) +
#   tmap::tm_raster() + 
#   tmap::tm_shape(pna_eezs_and_patch_10) + 
#   tmap::tm_borders(lwd = 0.1, col = "black")

##################################
### Inverse-distance weighting ###
##################################

# # Using this tutorial: https://nceas.github.io/oss-lessons/spatial-data-gis-law/4-tues-spatial-analysis-in-r.html
# 
# # Create extended raster
# extended_raster <- extend(skj_pna_biomass_4.5[[1]], st_bbox(pna_eezs_and_patch_10))
# 
# # Create planning grid with same resolution and extent
# planning_grid <- raster(ext = extent(extended_raster), 
#                         crs = crs(extended_raster), resolution = res(extended_raster))
# 
# planning_grid_df <- as.data.frame(planning_grid, xy = TRUE)
# coordinates(planning_grid_df) <- ~x+y
# gridded(planning_grid_df) <- TRUE
# 
# # Grab spatial data - convert to point data? 
# raster_df <- as.data.frame(skj_pna_biomass_4.5[[1]], xy = TRUE) %>% 
#   filter(!is.na(X2011)) %>% 
#   rename(value = X2011)
# 
# coordinates(raster_df) <- ~x+y
# 
# result <- raster(gstat::idw(value~1, raster_df, planning_grid_df, nmax = 100)) %>% 
#   mask(., pna_eezs_and_patch_10)
# 
# result_stack <- stack(extended_raster, result,(result-extended_raster)/extended_raster)
# names(result_stack) <- c("original", "idw", "relative_difference")
# 
# tmap::tm_shape(result_stack) +
#   tmap::tm_raster() +
#   tmap::tm_shape(pna_eezs_and_patch_10) + 
#   tmap::tm_borders(lwd = 0.1, col = "black")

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
                                         #skj_pna_biomass, 
                                         #bet_pna_biomass, 
                                         #yft_pna_biomass),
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
                             #"skj_pna_biomass", 
                             #"bet_pna_biomass", 
                             #"yft_pna_biomass")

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
                        dplyr::select(x, y, i) %>%
                        filter(!is.na(i)) %>% 
                        rename(value = i)
                      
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

# Update names for saving 
names(idw) <- c("skj_pna_biomass_4.5",
                "skj_pna_biomass_8.5",
                "bet_pna_biomass_4.5",
                "bet_pna_biomass_8.5",
                "yft_pna_biomass_4.5",
                "yft_pna_biomass_8.5") 
                #"skj_pna_biomass_historical", 
                #"bet_pna_biomass_historical", 
                #"yft_pna_biomass_historical")

# Looks good - we can save these now
for(i in names(idw)) { 
  terra::writeRaster(terra::rast(idw[[i]]), 
                     file.path(dir_processed_data, "bell-biomass-rasters-processed", paste0("extrapolated_bell_raster_", gsub("_pna_biomass", "", i), ".tif")), 
                     overwrite = TRUE) }

