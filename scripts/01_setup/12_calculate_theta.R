## ---------------------------
## Script name: calculate_theta.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: updated 2023-06-26
## Purpose:
## Calculate tuna movement parameter (theta) for skipjack
## ---------------------------
## Notes:
## We define theta as the proportion of the 
## 95% "utilization distribution" to the total 
## available area from the Bell et al. 2021 dataset
## ---------------------------

# Load libraries
library(sf)
library(raster)
library(tidyverse)
library(here)

# Source setup script
source(here("scripts", "directories.R"))

# Load data

## Bell data
# Load in bell et al data - extrapolated data
for(file in list.files(file.path(dir_processed_data, "bell-biomass-rasters-processed"), pattern = "extrapolated_bell_rasters_mt_updated_res_skj_")) { 
  assign(paste0(str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][1], "_pna_biomass_", 
                str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][2], "_extrapolated"), 
         raster::stack(file.path(dir_processed_data,  "bell-biomass-rasters-processed", file)))
}

skj_cropped <- skj_pna_biomass_4.5_extrapolated 

raster_cumsum <- purrr::map_df(.x = 1:nlayers(skj_cropped), 
                               .f = ~{ 
                                 target <- cellStats(skj_cropped[[.x]], sum, na.rm = T)*0.95
                                 stacked <- stack(skj_cropped[[.x]], raster::area(skj_cropped[[.x]]))
                                 names(stacked) <- c("biomass", "area")
                                 stacked <- as.data.frame(stacked) %>%  
                                   filter(!is.na(biomass)) %>% 
                                   arrange(desc(biomass)) %>% 
                                   mutate(cumsum = cumsum(biomass)) %>% 
                                   filter(cumsum <= target)
                                 
                                 output <- data.frame("year" = as.numeric(gsub("X", "", names(skj_cropped[[.x]]))), 
                                                      "area_km2" = sum(stacked$area))
                               }
)

bell_ud <- mean(raster_cumsum[which(raster_cumsum$year >= 2017 & raster_cumsum$year <= 2021), "area_km2"], na.rm = T)

# Get total area from the bell data
pna_total <- sum(skj_cropped)
pna_total[pna_total > 0 ] <- 1

# Calculate theta as the proportion of the 95% "UD" to the total available area
thetas <- raster_cumsum %>% 
  mutate(theta = area_km2/cellStats(pna_total*raster::area(pna_total), sum))


# Save
write.csv(thetas, file.path(dir_processed_data, "thetas.csv"), 
          row.names = FALSE)
