## ::::::::::::::::::::::::::::::::::::::::::
## Script name: model_setup.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2023-11-21
## Purpose:
## - Source directory script
## - Load packages
## - Source model functions 
## - Define model input parameters
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## 
## ::::::::::::::::::::::::::::::::::::::::::

#### Load file paths ####

source(here("scripts", "directories.R"))

#### Load packages ####

# Make sure pracma is installed! 
if (!("pracma" %in% rownames(installed.packages()))) {
  install.packages("pracma")
}

# Install JC's startR package if not already
if (!("startR" %in% rownames(installed.packages()))) {
  remotes::install_github("emlab-ucsb/startR")
}

suppressPackageStartupMessages({
  library(startR)
  library(magrittr)
  library(here)
  library(cowplot)
  library(furrr)
  library(tidyverse)
  library(sf)
  library(nombre)
  library(pracma)
})



###########################
## Useful general values ##
###########################
# ISO3 codes for PNA nations
pna_iso3 <- c("FSM", "NRU", "PLW", "KIR", "SLB", "TKL", "MHL", "PNG", "TUV")
# Ordered model patches
model_patches <- c(sort(pna_iso3), "HS")

# Pacific-centered CRS 
pna_crs <- 3832

# PNA EEZ borders and patch 10
# Note: the transformation to pna_crs shifts the y values to not wrap at the antimeridian
pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg")) |> 
  sf::st_transform(crs = pna_crs)
# PNA EEZ borders
pna <- sf::st_read(file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg")) |> 
  dplyr::filter(iso_ter1 != "HS") |>
  sf::st_transform(crs = pna_crs)


#### Source scripts ####

# Load functions
source(here("scripts", "functions", "grow.R"))
source(here("scripts", "functions", "E_vec_fxn_updated.R"))
source(here("scripts", "functions", "solve_pi.R"))
source(here("scripts", "functions", "allocate.R"))
source(here("scripts", "functions", "allocate_wrap.R"))
source(here("scripts", "functions", "move_in_time.R"))
source(here("scripts", "functions", "move_in_time_no_trading.R"))
source(here("scripts", "functions", "run_model_now.R"))
source(here("scripts", "functions", "calculate_revenues.R"))
source(here("scripts", "functions", "calculate_rev_change.R"))

#### Load model parameters ####

update_geom_defaults("point",
                     list(
                       fill = "steelblue",
                       color = "black",
                       shape = 21,
                       size = 3
                     ))


update_geom_defaults("line", list(color = "black",
                                  size = 1))
theme_set(startR::ggtheme_plot())

rcp_colors <- viridis::viridis(4)[c(1,3)]
names(rcp_colors) <- c(4.5, 8.5)

scalar <- 1000000 #million used to scale raw revenue values
options(scipen = 10000000)

# Define number of random iterations and seeds for random sampling of years from Bell et al. (for no climate change scenarios)
num_iterations <- 100
set.seed(29573)
seeds <- sample(1:1000, size = num_iterations, replace = FALSE)

# Define gear, species, start year and RCP for Bell data
params <-
  list(fishery = "purse_seine", 
       species = "skipjack", 
       start_fvec_year = 2023L, 
       start_fvec_rcp = 4.5, 
       displaced_var = "biomass")

# Number of patches
n_patches <- 10

### Reserve properties ###

# Read in R0 data, containing biomass/effort hidden by existing MPAs in all patches. We are only using displaced biomass.
R0_vec <- read_csv(file.path(dir_processed_data, "mpa_percent_20241205.csv")) %>% 
  mutate(effort_norma = eez_area) %>% # we don't have norma effort for all countries, so just make it equal to eez area 
  filter(if(params$displaced_var == "biomass") {species == params$species}
         # if we're looking at biomass, filter for species
         else if (params$displaced_var == "effort_gfw") {gear == params$fishery}
         # if we're looking at gfw effort, filter for gear
         else {iso_ter1 == iso_ter1}) 
# otherwise, don't filter at all

R0_vec_4.5 <- R0_vec %>% 
  filter(rcp == 4.5) %>% 
  dplyr::select(iso_ter1, params$displaced_var) %>% 
  na.omit() %>% 
  arrange(iso_ter1) %>%
  arrange(iso_ter1 == "HS") %>% # Relocate nonPNA patch to the end
  deframe()

R0_vec_8.5 <- R0_vec %>% 
  filter(rcp == 8.5) %>% 
  dplyr::select(iso_ter1, params$displaced_var) %>% 
  na.omit() %>% 
  arrange(iso_ter1) %>%
  arrange(iso_ter1 == "HS") %>% # Relocate nonPNA patch to the end
  deframe()

# Read in high seas closure R, i.e. the proportion of biomass in the non-PNA patch that is within the high seas
R_HS_4.5 <- read_csv(file.path(dir_processed_data, 
                              "displaced_biomass_scenarios_HS_20250130.csv")) %>% 
  filter(rcp == 4.5 & species == "skipjack") %>% 
  pull(R_e)

R_HS_8.5 <- read_csv(file.path(dir_processed_data, 
                               "displaced_biomass_scenarios_HS_20250130.csv")) %>% 
  filter(rcp == 8.5 & species == "skipjack") %>% 
  pull(R_e)


### Parameters ###

# Read in table of several model parameters
param_table <- read_csv(file.path(dir_processed_data, "model_parameter_table.csv")) %>%
  filter(fishery == params$fishery,
         species == params$species) 

param_table %>% 
  dplyr::select(parameter, value) %>%
  deframe() %>% 
  as.list() %>% 
  list2env(envir = knitr::knit_global()) # Saves each element of list (i.e., parameter) to the environment of the code chunk)

# Read in theta parameter (tuna movement)
base_theta <- read_csv(file.path(dir_processed_data, "thetas_20240626.csv")) %>%
  filter(year >= 2017 & year <= 2021) %>%
  dplyr::select(theta) %>%
  deframe() %>%
  mean()

# Read in data frame of biomass redistribution over time
fvec <- read_csv(file.path(dir_processed_data, "pna_skj_yft_bet_bell_biomass_projections_20241206.csv")) %>%
  filter(species == params$species) %>%
  dplyr::select(rcp, year, iso_ter1, prop_biomass) %>%
  group_by(year, rcp) %>% 
  arrange(iso_ter1, .by_group = TRUE) %>%
  arrange(iso_ter1 == "HS", .by_group = TRUE) %>%  # Relocate high seas to the end
  ungroup()

# Current distribution of biomass
# We're choosing to use RCP 4.5 so that all models have the same starting point 
fvec_now <- filter(fvec, 
                   year == params$start_fvec_year,
                   rcp == params$start_fvec_rcp) %>% 
  dplyr::select(iso_ter1, prop_biomass) %>% 
  deframe()

# Read in proportional change in biomass to scale carrying capacity with
K_scalar <- read_csv(file.path(dir_processed_data, "bell_biomass_k_scalar_20241206.csv")) %>%
  filter(species == params$species)

# Make vector of current biomass per patch
# NOTE: stock assessment biomass is actually a 2018-2021 average, but let's say it's 2022

Bnow <- B_Bmsy * Bmsy

Bnow_vec <- Bnow * fvec_now # Current distribution of biomass

# Get recent distribution of biomass 2017-2022
# We are estimating the patch-level biomass in these years by multiplying Bnow 
# by the proportion of biomass in each patch according to Bell et al (fvec_now)
Bnow_df <- fvec %>% 
  filter(year >= 2017 & year <= 2022 & rcp == params$start_fvec_rcp) %>% 
  select(year, iso_ter1, prop_biomass) %>% 
  mutate(biomass_mt = prop_biomass*Bnow) %>% 
  select(-prop_biomass) %>% 
  select(iso_ter1, biomass_mt, year)

# Read in recent effort 2017-2022 from scaled GFW data
effort_pres_df <- read.csv(file.path(dir_processed_data, "gfw_pna_vds_days_gear_2017_2022_scaled_20231016.csv")) %>%
  filter(grepl(params$fishery, geartype)) %>%
  dplyr::select(year, iso_ter1, scaled_effort) %>%
  arrange(year, iso_ter1 == "HS")

# Get a "total effort" value in nonPNA patch
nonPNA_E <- effort_pres_df %>% 
  filter(year == 2022 & iso_ter1 == "HS") %>% 
  pull(scaled_effort)

# Read in relative EEZ size for use in allocation rule, and total EEZ size for q scaling
rel_area <- read.csv(file.path(dir_processed_data, "relative_area_20231015.csv"))

area_km <- rel_area %>% 
  dplyr::select(iso_ter1, area_km2) %>% 
  arrange(iso_ter1) %>%
  arrange(iso_ter1 == "HS") %>%
  deframe()

EEZi <- rel_area %>% 
  dplyr::select(iso_ter1, prop_area) %>% 
  arrange(iso_ter1) %>%
  arrange(iso_ter1 == "HS") %>%
  deframe()

EEZi_noHS <- rel_area %>% 
  filter(iso_ter1 != "HS") %>% 
  mutate(prop_area = area_km2 / sum(area_km2)) %>% 
  dplyr::select(iso_ter1, prop_area) %>% 
  arrange(iso_ter1) %>%
  deframe()

# Calculate q using basic economic mathematics with scalars
pt_curve <- function(biomass, n) { # Pella-Tomlinson curve
  ((n^(n/(n-1))) / (n-1) * msy) * ((biomass/K) - (biomass/K)^n)
}
msy <- 2648400 # Median MSY from Castillo-Jordan stock assessment, Table 4
H_star <- pt_curve(B_Bmsy*Bmsy, n = 0.35)
q_all <- H_star / ((E + nonPNA_E) * Bnow) # 0.000005965866
q <- q_all / EEZi * 1e-1 * 5 

# Calculate c using basic economic mathematics with scalars
c_all <- ((-8000 + (p * H_star))/(E + nonPNA_E))
c <- c_all * 1e-2

# Overwrite the beta value that was pulled from the parameter table
beta <- 1.25

# Calculate L (marginal profit cap to limit fishing effort in the nonPNA patch)
## First need to calculate omega
omega_calc <- function(theta, Rvec) { 
  (1-Rvec)*(1+theta*Rvec)
}

## Then calculate marginal profit
marginal_profit <- function(p, q, c, omega_vec, Xvec, E_val, beta) { 
  p*q*omega_vec*Xvec*(1-q*E_val) - beta*c*E_val^(beta-1)
}

## And run the calculation using the starting conditions
nonPNA_L <- marginal_profit(p = p, 
                            q = q[["HS"]], 
                            omega_vec = omega_calc(base_theta, R0_vec_4.5[["HS"]]), 
                            Xvec = Bnow_vec[["HS"]], # 2022 biomass
                            E_val = nonPNA_E, # 2022 scaled effort in nonPNA
                            beta = beta, 
                            c = c)

# Add relative transaction cost for sold/traded vessel days as a proportion of vessel day price
rel_transaction_cost <- 0

# Define default allocation rule
alphas <- 0.6 

# Define simulation length
time_horizon <- 30 

# Define discount rate
disc_rate <- 0.10
delta <- 1 / (1 + disc_rate)

