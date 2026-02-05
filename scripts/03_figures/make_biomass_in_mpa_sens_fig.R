#' ::::::::::::::::::::::::::::::::::::::::::
#' Script name: make_biomass_in_mpa_sens_fig.R
#' Author: Danielle Ferraro, emLab, UC Santa Barbara
#' Date: 2026-02-03
#' Purpose:
#'
#' ::::::::::::::::::::::::::::::::::::::::::
#' Notes:
#'
#' ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here)
library(tidyverse)

# Set directories, load libraries, read in model parameters
source(here::here("scripts", "02_model", "00_model_setup.R"))

#### Load data ####

# Read in biomass in MPA sensitivity outputs
biomass_sens_output <- readRDS(file.path(dir_tables, "supporting-analyses", "biomass-in-mpa-sensitivity", "biomass_in_mpa_sens.rds")) |> 
  mutate(PNA_R_target = 0.3) # Makes plotting easier
# Read in base case -- RCP 4.5 only
base_case_output <- readRDS(file.path(dir_tables, "hs_and_pna_incremental_protection.rds")) |> # This is the main "base case" model output - in the main folder
  filter(expected_rcp == 4.5) |> 
  mutate(scenario = "Base case",
         scenario_clean = "base_case")

#### Process data ####

##############
# PROCESS BASE CASE - just a gut check to make sure code works correctly and we can reproduce our results

# Calculate country-level annual revenues
revenues <- calculate_revenues(base_case_output)

# Plot to check
revenues |>
  filter(year >= 0, expected_rcp == 4.5, country != "HS", nonPNA_R_target == 0) |>
  group_by(year, scenario, nonPNA_R_target, PNA_R_target) |> 
  summarize(sum_rev_tot = sum(rev_tot)) |>
  ggplot(aes(x = year, y = sum_rev_tot/1e6, color = PNA_R_target, group = interaction(nonPNA_R_target, PNA_R_target))) +
  geom_line()

# Calculate total cumulative PNA revenue
revenues_tot <- revenues %>% 
  filter(year >= 0, country != "HS") %>% 
  group_by(scenario, scenario_id, PNA_R_target, nonPNA_R_target, trade, alpha,theta, expected_rcp, time_horizon) %>% 
  summarize(rev = sum(rev_tot),
            disc_rev = sum(rev_tot_disc)) %>%
  ungroup() 

# Calculate total cumulative PNA revenue for BAU scenarios
reveues_tot_bau <- revenues_tot %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(baseline_rev = rev,
         baseline_disc_rev = disc_rev) %>% 
  dplyr::select(expected_rcp, contains("rev"))

rev_change <- revenues_tot %>% 
  left_join(reveues_tot_bau, by = "expected_rcp") %>% 
  mutate(rev_change = rev - baseline_rev,
         disc_rev_change = disc_rev - baseline_disc_rev,
         rev_change_perc = (rev - baseline_rev) / baseline_rev,
         disc_rev_change_perc = (disc_rev - baseline_disc_rev) / baseline_disc_rev) %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))
# Everything looks correct here!

########################

# Combine all model outputs 
model_outputs <- bind_rows(biomass_sens_output, 
                           base_case_output
                          )

# Calculate country-level annual revenues
revenues <- calculate_revenues(model_outputs)

# Plot to check - something is off.
# Revenue in year 0 for the high/low biomass scenarios
# are exactly 1 order of magnitude off from base case.
# Year 0 values should be the same across scenarios.
revenues |>
  filter(year >= 0, 
        country != "HS", 
        nonPNA_R_target == 0,
        PNA_R_target == 0.3) |>
  group_by(year, scenario, scenario_id, nonPNA_R_target, PNA_R_target) |> 
  summarize(sum_rev_tot = sum(rev_tot)) |>
  ungroup() |> 
  ggplot(aes(x = year, y = sum_rev_tot/1e6, color = scenario, group = interaction(scenario, nonPNA_R_target, PNA_R_target))) +
  geom_line()

# Look at the model output time series of variables
# ...something is amiss with the order of magnitude..
model_outputs |> 
  group_by(year, scenario, scenario_id, nonPNA_R_target, PNA_R_target) |>
  summarize(Ea = sum(Ea, na.rm = TRUE),
            Ei = sum(Ei),
            Hi = sum(Hi),
            Xi = sum(Xi),
            pi = mean(pi, na.rm = TRUE)) |>
  pivot_longer(cols = c(Ea, Ei, Hi, Xi, pi), 
               names_to = "variable", 
               values_to = "value") |> 
  filter(PNA_R_target == 0.3,
         nonPNA_R_target == 0) |> 
  ggplot(aes(x = year, y = value, color = nonPNA_R_target)) +
  geom_line() +
  facet_grid(variable~scenario, scales = "free_y")

# Look at year 1 for one scenario - ahhh there are 10x duplicate rows per observation!
biomass_sens_output  |> filter(year == 1, scenario_id==1)  |> View()

# Calculate total cumulative PNA revenue
revenues_tot <- revenues %>% 
  filter(year >= 0 & country != "HS") %>% 
  group_by(scenario, scenario_clean, scenario_id, PNA_R_target, nonPNA_R_target, trade, alpha,theta, expected_rcp, time_horizon) %>% 
  summarize(rev = sum(rev_tot),
            disc_rev = sum(rev_tot_disc)) %>%
  ungroup() 

# Calculate total cumulative PNA revenue for BAU scenarios
revenues_tot_bau <- revenues_tot %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(baseline_rev = rev,
         baseline_disc_rev = disc_rev) %>% 
  dplyr::select(expected_rcp, contains("rev"))

# Calculate revenue changes compared to BAU
rev_change <- revenues_tot %>% 
  left_join(revenues_tot_bau, by = c("expected_rcp")) %>% 
  mutate(rev_change = rev - baseline_rev,
         disc_rev_change = disc_rev - baseline_disc_rev,
         rev_change_perc = (rev - baseline_rev) / baseline_rev,
         disc_rev_change_perc = (disc_rev - baseline_disc_rev) / baseline_disc_rev) %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

# Plot result
 rev_change |> 
  filter(PNA_R_target == 0.3) |>
  ggplot(aes(x = HS_R_target, y = disc_rev_change_perc, color = scenario)) +
  geom_line()
