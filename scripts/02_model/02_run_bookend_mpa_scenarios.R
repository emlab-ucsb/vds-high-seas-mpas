## :::::::::::::::::::::::::::::::::::::::::::::
## Script name: run_bookend_mpa_scenarios.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2026-01-31
## Purpose:
## Run the model using bookend MPA scenarios that 
## protect 30% of the area of each EEZ while targeting 
## either the areas of minimum or maximum biomass.
#' ::::::::::::::::::::::::::::::::::::::::::
#' Notes:
#'
#' ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load libraries
library(here)

# Set directories, load libraries, read in model parameters
source(here("scripts", "02_model", "00_model_setup.R"))

#### Load data ####

# Proportions of biomass within each EEZ that are displaced by each bookend scenario (min/max biomass)
bookends <- read_csv(here(dir_processed_data, "displaced_biomass_bookends.csv"))

# Separate high and low biomass scenarios
bookends_high <- bookends |> 
  filter(scenario == "High biomass" & species == "skj" & rcp == 4.5) |> 
  dplyr::select(scenario, scenario_clean, iso_ter1, displaced_biomass_prop)

bookends_low <- bookends |> 
  filter(scenario == "Low biomass" & species == "skj" & rcp == 4.5) |> 
  dplyr::select(scenario, scenario_clean, iso_ter1, displaced_biomass_prop)

# The bookends already consider existing protection in the PNA. Our model function
# allocate_wrap() uses R0 vectors that also consider existing protection, so to avoid 
# this, we can set the PNA's R0 values to 0. 

R0_vec_4.5[names(R0_vec_4.5) %in% pna_iso3] <- 0

#### Run model ####

 #### Set up protection data frame ####
  
  # We want a data frame that gives R values (prop. biomass within a closure in a patch) 
  # for a 0-100% closure in the high seas combined with the 30% closure bookend scenarios
  # in the PNA. We want all combinations of these two closures. We will only use RCP 4.5 
  # for this analysis.

# First define R values for the high seas (non-PNA patch)

increments <- 0.01

nonPNA_R_values <- tibble(HS_R = seq(0, 1, by = increments)) |> 
  mutate(nonPNA_R = HS_R * R_HS_4.5,
         iso_ter1 = "HS") |> 
  select(iso_ter1, displaced_biomass_prop = nonPNA_R)

# Now combine with the bookend PNA values to create all scenarios
R_input_high <- map(.x = seq_len(nrow(nonPNA_R_values)),
    ~ bind_rows(bookends_high, nonPNA_R_values[.x, ]) |> 
      # Add a unique scenario_id for each combination of bookend + HS R
      mutate(scenario_id = .x,
      # Add scenario info to the HS rows that don't have it
            scenario = unique(scenario[!is.na(scenario)]),
            scenario_clean = unique(scenario_clean[!is.na(scenario_clean)])) |> 
      # The order of the Rs as they are fed into the model is critical -
      # must be PNA countries first in alphabetical order, then HS
      group_by(scenario_id) %>% 
      arrange(match(iso_ter1, model_patches), .by_group = TRUE) %>% 
      ungroup()
    ) |> 
  bind_rows() 

R_input_low <- map(.x = seq_len(nrow(nonPNA_R_values)),
    ~ bind_rows(bookends_low, nonPNA_R_values[.x, ]) |> 
      # Add a unique scenario_id for each combination of bookend + HS R
      # Continue counting up from last scenario_id in high biomass scenarios (kinda hacky)
      mutate(scenario_id = max(R_input_high$scenario_id) + .x,
      # Add scenario info to the HS rows that don't have it
             scenario = unique(scenario[!is.na(scenario)]),
             scenario_clean = unique(scenario_clean[!is.na(scenario_clean)])) |>
      # The order of the Rs as they are fed into the model is critical -
      # must be PNA countries first in alphabetical order, then HS
      group_by(scenario_id) %>% 
      arrange(match(iso_ter1, model_patches), .by_group = TRUE) %>% 
      ungroup()
    ) |> 
  bind_rows() 

R_input <- bind_rows(R_input_high, R_input_low) |> 
  mutate(rcp = 4.5)

# Run the model. Took ~3 minutes with 10 workers on my laptop.
plan(multisession, workers = 10)
  tictoc::tic()

  output <- map(.x = unique(R_input$scenario_id),
                    .f = ~ run_model_now(
                      expanded_grid = data.frame(
                        scenario = unique(R_input$scenario[R_input$scenario_id == .x]), # unique() is needed, otherwise we get duplicate rows
                        scenario_clean = unique(R_input$scenario_clean[R_input$scenario_id == .x]),
                        alpha = alphas,
                        theta = base_theta,
                        trade = TRUE,
                        expected_rcp = unique(R_input$rcp), # RCP is always 4.5 here
                        time_horizon = time_horizon),
                      q = q,
                      p = p,
                      R = pull(filter(R_input, scenario_id == .x), displaced_biomass_prop)) %>% # Iterate through the different Rvecs
                      mutate(scenario_id = .x)
  ) %>%
    list_rbind()
  tictoc::toc()
 plan(sequential)

  # Join the HS R targets to the output
  # (Must join by expected_rcp so that years<0 get joined correctly)
  model_output <- output %>% 
    left_join(dplyr::distinct(filter(R_input, iso_ter1 == "HS"),
                              expected_rcp = rcp, 
                              nonPNA_R_target = displaced_biomass_prop, 
                              scenario,
                              scenario_clean,
                              scenario_id), 
              by = c("scenario", "scenario_clean", "scenario_id", "expected_rcp"))

  saveRDS(model_output, file.path(dir_tables, "supporting-analyses", "biomass-in-mpa-sensitivity", "biomass_in_mpa_sens.rds"))
