## ---------------------------
## Script name: 07_clean_biomass_layers.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2024-03-21
## Purpose:
## Clean the biomass layers to be the right resolution and to show catch in mt
## ---------------------------
## Notes:
##
## Inputs: extrapolated_bell_raster_[species]_[rcp].tif
## Outputs: extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
##          Metadata file: extrapolated_bell_rasters_README.csv
## 
## Biomass layers sourced from Bell et al. 2021 layers
## Biomass layers were extrapolated to the entire study area using idw extrapolation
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

# Load in extrapolated bell data 
bell_proc_data_path <- file.path(dir_processed_data, "bell-biomass-rasters-processed")

for(file in list.files(bell_proc_data_path, pattern = "extrapolated_bell_raster_")) { 
  assign(paste0(str_split(gsub("extrapolated_bell_raster_|.tif", "", file), "_")[[1]][1], "_pna_biomass_", 
                str_split(gsub("extrapolated_bell_raster_|.tif", "", file), "_")[[1]][2], "_extrapolated"), 
         raster::stack(file.path(bell_proc_data_path, file)))
  }

# Load in modelpatch data
pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg"))

# Convert extent to Pacific-centered CRS
pna_crs <- 3832
pna_extent <- extent(pna_eezs_and_patch_10 %>% st_transform(., pna_crs))

# Create a planning_grid for the splitting
planning_grid_new <- raster::raster(xmn = pna_extent[1], xmx = pna_extent[2],
                                ymn = pna_extent[3], ymx = pna_extent[4],
                                crs = pna_crs, resolution = c(9280, 9260), vals = 1)

planning_grid_4326 <- projectRaster(planning_grid_new, crs = 4326)

# Split the center function
split_center <- function(data){
  x1 <-  crop(data, extent(0, 180, -90, 90))
  x2 <- crop(data, extent(180, 360, -90, 90))
  extent(x2) <- extent(x2)-c(360, 360, 0, 0)
  m <- merge(x1, x2)
  return(m)
}

# Split the center
for(i in ls()[grepl("extrapolated$", ls())]){
  temp_ras <- eval(as.name(i))

  temp_ras <- split_center(temp_ras)
  names(temp_ras) <- names(eval(as.name(i)))

  assign(paste0(i, "_split"), temp_ras)
}

# Convert biomass to mt of tunas 
for(i in ls()[grepl("_extrapolated_split$|_extrapolated$", ls())]){ 
  rast_kg <- eval(as.name(i))*raster::area(eval(as.name(i))) # Multiply by area in km^2 to convert from kg/km^2 to kg
  rast_mt <- rast_kg/1e3 # convert from kg to mt
  names(rast_mt) <- names(eval(as.name(i)))
  
  assign(paste0(i, "_mt"), rast_mt)
}

# Update resolutions - wgs84
# Start by finding the areas of cells in the planning grid
planning_areas <- raster::area(planning_grid_4326)

for(i in ls()[grepl("split_mt$", ls())]) { 
  original <- eval(as.name(i))

  original_areas <- raster::area(original)
  
  # divide by resolution differences because otherwise every cell is higher than it actually should be
  update <- original/original_areas

  update_out <- (update %>% 
    resample(., planning_grid_4326, method = "ngb"))*planning_areas

  # Preserve original layer names (years)
  names(update_out) <- names(original)

  assign(paste0(i, "_wgs84_crs"), update_out)
}

# Update resolution - but keep centered on pacific
layer_extent <- extent(bet_pna_biomass_4.5_extrapolated_mt)
centered_template <- raster::raster(xmn = layer_extent[1], xmx = layer_extent[2],
                                    ymn = layer_extent[3], ymx = layer_extent[4],
                                    crs = 4326, resolution = res(planning_grid_4326), vals = 1)
centered_template_areas <- raster::area(centered_template)

for(i in ls()[grepl("extrapolated_mt$", ls())]) { 
  original <- eval(as.name(i))

  original_areas <- raster::area(original)

  # divide by resolution differences because otherwise every cell is higher than it actually should be
  update <- original/original_areas

  update_out <- (update %>% 
    resample(., centered_template, method = "ngb"))*centered_template_areas

  # Preserve original layer names (years)
  names(update_out) <- names(original)

  assign(paste0(i, "_update_res"), update_out)
}

# Save result - updated res
for(i in ls()[grepl("update_res$", ls())]) { 
  terra::writeRaster(terra::rast(eval(as.name(i))) %>% crop(., pna_eezs_and_patch_10 %>% st_shift_longitude()) %>% mask(., pna_eezs_and_patch_10 %>% st_shift_longitude()), 
                     file.path(bell_proc_data_path, paste0("extrapolated_bell_rasters_mt_updated_res_", gsub("_pna_biomass|_extrapolated_mt_update_res", "", i), ".tif")), 
                     overwrite = TRUE
  )
}

# Generate metadata file

# Read in files to look at their properties
extrap <- raster(file.path(bell_proc_data_path, "extrapolated_bell_raster_skj_4.5.tif"))
extrap_mt_updated_res <- raster(file.path(bell_proc_data_path, "extrapolated_bell_rasters_mt_updated_res_skj_4.5.tif"))

metadata <- data.frame(file = c("extrapolated_bell_raster_[species code]_[rcp].tif",
                                "extrapolated_bell_rasters_mt_updated_res_[species code]_[rcp].tif"),
                       echelle_note = c("Raw extrapolated files (note that this is not cropped to remove land)",
                                         "Files converted to mt at the original projection but at a higher resolution"),
                       crs = c(paste(crs(extrap)), paste(crs(extrap_mt_updated_res))),
                       biomass_units = c("kg/km^2", "mt"),
                       extent_general = c("model area", "model area"),
                       extent = c(paste(extent(extrap), "(xmin, xmax, ymin, ymax)"),
                        paste(extent(extrap_mt_updated_res), "(xmin, xmax, ymin, ymax)")),
                       resolution = c(paste(paste(res(extrap), collapse = "x"), "degrees"),
                                      paste(paste(res(extrap_mt_updated_res), collapse = "x"), "degrees"))
)

write_csv(metadata, file.path(bell_proc_data_path, "extrapolated_bell_rasters_README.csv"))


