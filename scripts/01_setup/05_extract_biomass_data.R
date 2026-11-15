#' ::::::::::::::::::::::::::::::::::::::::::
#' Script name: extract_biomass_data.R
#' Author: Jason Flower, emLab, UC Santa Barbara
#' Date: 16/02/2022
#' Purpose:
#' Extract tuna biomass data from Seapodym model
#' file outputs associated with Bell et al. 2021
#' ::::::::::::::::::::::::::::::::::::::::::
#' Notes:
#'
#' Inputs: bell-et-al-2021-tuna-distributions (raw SEAPODYM model output files)
#' Uses 'read_varDYM.R' code written by Inna Senina
#' to read in the data. The raw data are large and
#' are not tracked on git, but were downloaded from
#' https://osf.io/qa8w4/.
#'
#' Outputs: all_bell_tuna_rasters (extracted biomass data from Bell et al. 2021 data layers)
#'
#' The three tuna species included in the data are
#' processed in this script (SKJ, YFT, BET), though
#' only the skipjack data are used in our analysis.
#' ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load packages
library(raster)
library(sf)
library(rnaturalearth)
library(tmap)
library(purrr) # For walk()
library(here)

# Source setup script with filepaths and vector data
source(here("scripts", "directories.R"))

# Source biomass extraction functions
# read_varDYM.R: original code from Inna Senina for reading the SEAPODYM model output files
# all other functions written by Jason
walk(
  list.files(
    here("scripts", "functions", "biomass_extraction_functions"),
    full.names = TRUE
  ),
  source
)

# function to re-center the climate data to Grenwich meridian (WGS84)
fix_center <- function(data) {
  x1 <- crop(data, extent(-180, 0, -90, 90))
  x2 <- crop(data, extent(0, 180, -90, 90))
  extent(x1) <- c(180, 360, -90, 90)
  m <- merge(x1, x2)
  x1 <- crop(m, extent(0, 180, -90, 90))
  x2 <- crop(m, extent(180, 360, -90, 90))
  extent(x1) <- c(-180, 0, -90, 90)
  extent(x2) <- c(0, 180, -90, 90)
  m <- merge(x1, x2)

  return(m)
}

# function for rounding, used in mapping for legend scales
round_any <- function(x, accuracy, f = round) {
  f(x / accuracy) * accuracy
}

# set directory where SEAPODYM model outputs are stored
outputs_directory <- file.path(
  dir_raw_data,
  "bell-et-al-2021-tuna-distributions"
)

# Read in country data
natural_earth <- ne_countries(
  scale = 10,
  continent = c("Asia", "Oceania", "South America", "North America"),
  returnclass = "sf"
)
natural_earth_pacific <- st_shift_longitude(natural_earth)


#### Load data ####

#### [Subheader] ####

#'
#' # RCP 4.5
#'
#' Read in all 4 climate model outputs and average to get yearly biomass
#'
## ----include=FALSE--------------------------------------
#read all years of data for all 3 species
monthly_biomass_all_models_rcp4.5_bet <- raster_tuna_distribution(
  species = "bet",
  model_outputs_dir = outputs_directory
)

monthly_biomass_all_models_rcp4.5_skj <- raster_tuna_distribution(
  species = "skj",
  model_outputs_dir = outputs_directory
)

monthly_biomass_all_models_rcp4.5_yft <- raster_tuna_distribution(
  species = "yft",
  model_outputs_dir = outputs_directory
)

#get annual mean rasters for each model
annual_biomass_all_models_rcp4.5_bet <- raster_annual_mean(
  monthly_biomass_all_models_rcp4.5_bet
)

annual_biomass_all_models_rcp4.5_skj <- raster_annual_mean(
  monthly_biomass_all_models_rcp4.5_skj
)

annual_biomass_all_models_rcp4.5_yft <- raster_annual_mean(
  monthly_biomass_all_models_rcp4.5_yft
)

#get the multi-model average for each species at a monthly time interval
multi_model_mean_rcp4.5_bet <- multi_model_mean(
  monthly_biomass_all_models_rcp4.5_bet
)
multi_model_mean_rcp4.5_skj <- multi_model_mean(
  monthly_biomass_all_models_rcp4.5_skj
)
multi_model_mean_rcp4.5_yft <- multi_model_mean(
  monthly_biomass_all_models_rcp4.5_yft
)

#get the multi-model average for each species at a monthly time interval
multi_model_mean_annual_rcp4.5_bet <- multi_model_mean(
  annual_biomass_all_models_rcp4.5_bet
)
multi_model_mean_annual_rcp4.5_skj <- multi_model_mean(
  annual_biomass_all_models_rcp4.5_skj
)
multi_model_mean_annual_rcp4.5_yft <- multi_model_mean(
  annual_biomass_all_models_rcp4.5_yft
)

#NOTE:
#can use this to some basic info on the data: time span, and spatial extent
#t <- read.txy.dym(file)

#'
#' ## 2010 - 2020 multi-model average for each species
#'
## -------------------------------------------------------
#12 months, 10 years
multi_model_mean_rcp4.5_bet_2010_2020 <- mean(multi_model_mean_rcp4.5_bet[[
  1:(12 * 10)
]])
multi_model_mean_rcp4.5_skj_2010_2020 <- mean(multi_model_mean_rcp4.5_skj[[
  1:(12 * 10)
]])
multi_model_mean_rcp4.5_yft_2010_2020 <- mean(multi_model_mean_rcp4.5_yft[[
  1:(12 * 10)
]])

#'
#' ### Bigeye tuna
#'
## -------------------------------------------------------
#set max to same as Fig 2 in paper
bet_fig2_2015 <- clamp(multi_model_mean_rcp4.5_bet_2010_2020, upper = 80)

tm_shape(bet_fig2_2015) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        0,
        round_any(cellStats(bet_fig2_2015, max), 5, f = ceiling),
        5
      ),
      values = "-brewer.spectral"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ### Skipjack
#'
## -------------------------------------------------------
#set max to same as Fig 2 in paper
skj_fig2_2015 <- clamp(multi_model_mean_rcp4.5_skj_2010_2020, upper = 300)

tm_shape(skj_fig2_2015) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        0,
        round_any(cellStats(skj_fig2_2015, max), 20, f = ceiling),
        20
      ),
      values = "-brewer.spectral"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ### Yellowfin
#'
## -------------------------------------------------------
#set max to same as Fig 2 in paper
yft_fig2_2015 <- clamp(multi_model_mean_rcp4.5_yft_2010_2020, upper = 150)

tm_shape(yft_fig2_2015) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        0,
        round_any(cellStats(yft_fig2_2015, max), 10, f = ceiling),
        10
      ),
      values = "-brewer.spectral"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ## 2020 - 2050 multi-model difference for each species
#'
#' As in paper, using 2011-2020 average and 2044 - 2053 average.
#'
## -------------------------------------------------------

multi_model_mean_rcp4.5_bet_2044_2053 <- mean(multi_model_mean_rcp4.5_bet[[
  (nlayers(multi_model_mean_rcp4.5_bet) - ((12 * 12) - 1)):(nlayers(
    multi_model_mean_rcp4.5_bet
  ) -
    (12 * 2))
]])

multi_model_mean_rcp4.5_skj_2044_2053 <- mean(multi_model_mean_rcp4.5_skj[[
  (nlayers(multi_model_mean_rcp4.5_skj) - ((12 * 12) - 1)):(nlayers(
    multi_model_mean_rcp4.5_skj
  ) -
    (12 * 2))
]])

multi_model_mean_rcp4.5_yft_2044_2053 <- mean(multi_model_mean_rcp4.5_yft[[
  (nlayers(multi_model_mean_rcp4.5_yft) - ((12 * 12) - 1)):(nlayers(
    multi_model_mean_rcp4.5_yft
  ) -
    (12 * 2))
]])

#'
#' ### Bigeye tuna
#'
## -------------------------------------------------------
multi_model_mean_diff_rcp4.5_bet_2050 <- multi_model_mean_rcp4.5_bet_2044_2053 -
  multi_model_mean_rcp4.5_bet_2010_2020
#fig2 in paper has custom max value
bet_fig2_rcp4.5_2050 <- clamp(
  multi_model_mean_diff_rcp4.5_bet_2050,
  upper = 22.5
)

tm_shape(bet_fig2_rcp4.5_2050) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        round_any(cellStats(bet_fig2_rcp4.5_2050, min), 2.5, f = floor),
        round_any(cellStats(bet_fig2_rcp4.5_2050, max), 2.5, f = ceiling),
        2.5
      ),
      values = "-brewer.rd_bu"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ### Skipjack
#'
## -------------------------------------------------------
multi_model_mean_diff_rcp4.5_skj_2050 <- multi_model_mean_rcp4.5_skj_2044_2053 -
  multi_model_mean_rcp4.5_skj_2010_2020
#fig2 in paper has custom max value
skj_fig2_rcp4.5_2050 <- clamp(
  multi_model_mean_diff_rcp4.5_skj_2050,
  lower = -100,
  upper = 100
)

tm_shape(skj_fig2_rcp4.5_2050) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        round_any(cellStats(skj_fig2_rcp4.5_2050, min), 10, f = floor),
        round_any(cellStats(skj_fig2_rcp4.5_2050, max), 10, f = ceiling),
        10
      ),
      values = "-brewer.rd_bu"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ### Yellowfin
#'
## -------------------------------------------------------
multi_model_mean_diff_rcp4.5_yft_2050 <- multi_model_mean_rcp4.5_yft_2044_2053 -
  multi_model_mean_rcp4.5_yft_2010_2020
#fig2 in paper has custom max value
yft_fig2_rcp4.5_2050 <- clamp(
  multi_model_mean_diff_rcp4.5_yft_2050,
  lower = -60,
  upper = 60
)

tm_shape(yft_fig2_rcp4.5_2050) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        round_any(cellStats(yft_fig2_rcp4.5_2050, min), 10, f = floor),
        round_any(cellStats(yft_fig2_rcp4.5_2050, max), 10, f = ceiling),
        5
      ),
      values = "-brewer.rd_bu"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' # Yearly biomass animations for each species
#'
#' ## Bigeye
#'
## ----include=FALSE--------------------------------------
tm_bet_anim_facets <- tm_shape(multi_model_mean_annual_rcp4.5_bet) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        0,
        round_any(
          cellStats(
            multi_model_mean_annual_rcp4.5_bet[[nlayers(
              multi_model_mean_annual_rcp4.5_bet
            )]],
            max
          ),
          10,
          f = ceiling
        ),
        10
      ),
      values = "-brewer.spectral"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_facets_pagewise(nrow = 1, ncol = 1) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey")

#'
## ----message=FALSE, warning=FALSE, animation.hook='gifski'----
#tmap_animation(tm_bet_anim_facets, delay = 40)
tm_bet_anim_facets

#'
#' ## Skipjack
#'
## ----include=FALSE--------------------------------------
tm_skj_anim_facets <- tm_shape(multi_model_mean_annual_rcp4.5_skj) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        0,
        round_any(
          cellStats(
            multi_model_mean_annual_rcp4.5_skj[[nlayers(
              multi_model_mean_annual_rcp4.5_skj
            )]],
            max
          ),
          10,
          f = ceiling
        ),
        10
      ),
      values = "-brewer.spectral"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_facets_pagewise(nrow = 1, ncol = 1) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey")

## ----message=FALSE, warning=FALSE, animation.hook='gifski'----
#tmap_animation(tm_skj_anim_facets, delay = 40)
tm_skj_anim_facets

#'
#' ## Yellowfin
#'
## ----include=FALSE--------------------------------------
tm_yft_anim_facets <- tm_shape(multi_model_mean_annual_rcp4.5_yft) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        0,
        round_any(
          cellStats(
            multi_model_mean_annual_rcp4.5_yft[[nlayers(
              multi_model_mean_annual_rcp4.5_yft
            )]],
            max
          ),
          10,
          f = ceiling
        ),
        10
      ),
      values = "-brewer.spectral"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_facets_pagewise(nrow = 1, ncol = 1) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey")

## ----warning=FALSE, message=FALSE, animation.hook='gifski'----
#tmap_animation(tm_yft_anim_facets, delay = 40)
tm_yft_anim_facets

#'
#' # RCP8.5
#'
#' Read in all 4 climate model outputs and average to get yearly biomass
#'
## ----include=FALSE--------------------------------------
#read all years of data for all 3 species
monthly_biomass_all_models_rcp8.5_bet <- raster_tuna_distribution(
  species = "bet",
  rcp = "8.5",
  model_outputs_dir = outputs_directory
)

monthly_biomass_all_models_rcp8.5_skj <- raster_tuna_distribution(
  species = "skj",
  rcp = "8.5",
  model_outputs_dir = outputs_directory
)

monthly_biomass_all_models_rcp8.5_yft <- raster_tuna_distribution(
  species = "yft",
  rcp = "8.5",
  model_outputs_dir = outputs_directory
)

#get annual mean rasters for each model
annual_biomass_all_models_rcp8.5_bet <- raster_annual_mean(
  monthly_biomass_all_models_rcp8.5_bet
)

annual_biomass_all_models_rcp8.5_skj <- raster_annual_mean(
  monthly_biomass_all_models_rcp8.5_skj
)

annual_biomass_all_models_rcp8.5_yft <- raster_annual_mean(
  monthly_biomass_all_models_rcp8.5_yft
)

#get the multi-model average for each species at a monthly time interval
multi_model_mean_rcp8.5_bet <- multi_model_mean(
  monthly_biomass_all_models_rcp8.5_bet
)
multi_model_mean_rcp8.5_skj <- multi_model_mean(
  monthly_biomass_all_models_rcp8.5_skj
)
multi_model_mean_rcp8.5_yft <- multi_model_mean(
  monthly_biomass_all_models_rcp8.5_yft
)

#get the multi-model average for each species at a monthly time interval
multi_model_mean_annual_rcp8.5_bet <- multi_model_mean(
  annual_biomass_all_models_rcp8.5_bet
)
multi_model_mean_annual_rcp8.5_skj <- multi_model_mean(
  annual_biomass_all_models_rcp8.5_skj
)
multi_model_mean_annual_rcp8.5_yft <- multi_model_mean(
  annual_biomass_all_models_rcp8.5_yft
)

#'
#' ## 2010 - 2020 multi-model average for each species
#'
## -------------------------------------------------------
#12 months, 10 years
multi_model_mean_rcp8.5_bet_2010_2020 <- mean(multi_model_mean_rcp8.5_bet[[
  1:(12 * 10)
]])
multi_model_mean_rcp8.5_skj_2010_2020 <- mean(multi_model_mean_rcp8.5_skj[[
  1:(12 * 10)
]])
multi_model_mean_rcp8.5_yft_2010_2020 <- mean(multi_model_mean_rcp8.5_yft[[
  1:(12 * 10)
]])

#'
#' ## 2020 - 2050 multi-model difference for each species
#'
#' As in paper, using 2011-2020 average and 2044 - 2053 average.
#'
## -------------------------------------------------------

multi_model_mean_rcp8.5_bet_2044_2053 <- mean(multi_model_mean_rcp8.5_bet[[
  (nlayers(multi_model_mean_rcp8.5_bet) - ((12 * 12) - 1)):(nlayers(
    multi_model_mean_rcp8.5_bet
  ) -
    (12 * 2))
]])

multi_model_mean_rcp8.5_skj_2044_2053 <- mean(multi_model_mean_rcp8.5_skj[[
  (nlayers(multi_model_mean_rcp8.5_skj) - ((12 * 12) - 1)):(nlayers(
    multi_model_mean_rcp8.5_skj
  ) -
    (12 * 2))
]])

multi_model_mean_rcp8.5_yft_2044_2053 <- mean(multi_model_mean_rcp8.5_yft[[
  (nlayers(multi_model_mean_rcp8.5_yft) - ((12 * 12) - 1)):(nlayers(
    multi_model_mean_rcp8.5_yft
  ) -
    (12 * 2))
]])

#'
#' ### Bigeye tuna
#'
## -------------------------------------------------------
multi_model_mean_diff_rcp8.5_bet_2050 <- multi_model_mean_rcp8.5_bet_2044_2053 -
  multi_model_mean_rcp8.5_bet_2010_2020
#fig2 in paper has custom max value
bet_fig2_rcp8.5_2050 <- clamp(
  multi_model_mean_diff_rcp8.5_bet_2050,
  upper = 22.5
)

tm_shape(bet_fig2_rcp8.5_2050) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        round_any(cellStats(bet_fig2_rcp8.5_2050, min), 2.5, f = floor),
        round_any(cellStats(bet_fig2_rcp8.5_2050, max), 2.5, f = ceiling),
        2.5
      ),
      values = "-brewer.rd_bu"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ### Skipjack
#'
## -------------------------------------------------------
multi_model_mean_diff_rcp8.5_skj_2050 <- multi_model_mean_rcp8.5_skj_2044_2053 -
  multi_model_mean_rcp8.5_skj_2010_2020
#fig2 in paper has custom max value
skj_fig2_rcp8.5_2050 <- clamp(
  multi_model_mean_diff_rcp8.5_skj_2050,
  lower = -100,
  upper = 100
)

tm_shape(skj_fig2_rcp8.5_2050) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        round_any(cellStats(skj_fig2_rcp8.5_2050, min), 10, f = floor),
        round_any(cellStats(skj_fig2_rcp8.5_2050, max), 10, f = ceiling),
        10
      ),
      values = "-brewer.rd_bu"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
#' ### Yellowfin
#'
## -------------------------------------------------------
multi_model_mean_diff_rcp8.5_yft_2050 <- multi_model_mean_rcp8.5_yft_2044_2053 -
  multi_model_mean_rcp8.5_yft_2010_2020
#fig2 in paper has custom max value
yft_fig2_rcp8.5_2050 <- clamp(
  multi_model_mean_diff_rcp8.5_yft_2050,
  lower = -60,
  upper = 60
)

tm_shape(yft_fig2_rcp8.5_2050) +
  tm_raster(
    col.scale = tm_scale_intervals(
      style = "fixed",
      breaks = seq(
        round_any(cellStats(yft_fig2_rcp8.5_2050, min), 10, f = floor),
        round_any(cellStats(yft_fig2_rcp8.5_2050, max), 10, f = ceiling),
        5
      ),
      values = "-brewer.rd_bu"
    ),
    col.legend = tm_legend(position = tm_pos_out())
  ) +
  tm_shape(natural_earth_pacific) +
  tm_fill(fill = "grey") +
  tm_graticules()

#'
## -------------------------------------------------------
#save data
#figure out which rasters are not in memory and therefore won't be saved in rdata file. Read these into memory (otherwise only a file link is saved which is computer specific)
raster_layer_list <- Filter(function(x) is(x, "RasterLayer"), mget(ls()))
for (i in names(raster_layer_list)) {
  if (inMemory(raster_layer_list[[i]]) == FALSE) {
    assign(paste(i), readAll(raster_layer_list[[i]]))
  }
}

raster_stack_list <- Filter(function(x) is(x, "RasterStack"), mget(ls()))
for (i in names(raster_stack_list)) {
  if (inMemory(raster_stack_list[[i]]) == FALSE) {
    assign(paste(i), readAll(raster_stack_list[[i]]))
  }
}

save(
  list = ls()[grepl("multi_model", ls())],
  file = file.path(
    dir_processed_data,
    "bell-biomass-rasters-extracted",
    "all_bell_tuna_rasters.Rdata"
  )
)
