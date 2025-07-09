## ::::::::::::::::::::::::::::::::::::::::::
## Script name: run_hs_closure_incremental_protection.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2024-11-12
## Purpose:
## Run model in the following iterations:
## All combinations of 0-30% protection in the EEZs of 
## the PNA and 0-100% protection in the high seas
## (in 1% increments, n = 6,262 model runs).
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Model takes ~2 hours to run (not optimized). 
## The output file is saved in model_outputs 
## folder and is ignored by git due to its size.
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here)

# Set directories, load libraries, read in model parameters
source(here("scripts", "02_model", "00_model_setup.R"))

#### Run model if desired or load model output ####

rerun_model <- FALSE
save <- FALSE
existing_model_output <- "hs_and_pna_incremental_protection.csv"

if(rerun_model) {
  tictoc::tic()
  #### Set up protection data frame ####
  
  # We want a data frame that gives R values (prop. biomass within a closure in a patch) 
  # for a 0-100% closure in the high seas along with a 0-30% closure in the PNA. We want 
  # all combinations of these two closures and to repeat this for both RCP 4.5 and 8.5.
  
  # Define protection targets in increments of 1%
  increments <- 0.01
  
  R_targets <- expand_grid(rcp = c(4.5, 8.5),
                           PNA_R_target = seq(0, 0.3, by = increments), 
                           HS_R_target = seq(0, 1, by = increments)) %>% 
    mutate(nonPNA_R_target = case_when(rcp == 4.5 ~ HS_R_target * R_HS_4.5, # Convert the 0-100% HS protection to a nonPNA % 
                                       rcp == 8.5 ~ HS_R_target * R_HS_8.5,
                                       TRUE ~ NA_real_)) %>% 
    crossing(patch = model_patches) %>% 
    mutate(R_target = if_else(patch == "HS", nonPNA_R_target, PNA_R_target)) # Get target relevant for that patch
  
  # Calculate R values for each protection target and patch based on amount of existing protection (R0)
  R_input <- R0_vec %>% 
    dplyr::select(iso_ter1, rcp, R0 = biomass) %>% 
    left_join(R_targets, by = c("iso_ter1" = "patch", "rcp")) %>% 
    mutate(R_new = if_else(R_target - R0 > 0, R_target - R0, 0)) %>% 
    arrange(PNA_R_target, nonPNA_R_target, rcp) %>% 
    group_by(PNA_R_target, nonPNA_R_target, rcp) %>% 
    mutate(scenario_id = cur_group_id()) %>% 
    ungroup() %>% 
    # The order of the Rs as they are fed into the model is critical -
    # must be PNA countries first in alphabetical order, then HS
    group_by(scenario_id) %>% 
    arrange(match(iso_ter1, model_patches), .by_group = TRUE) %>% 
    ungroup()
  
  #### Run model ####
  
  # The BAU scenario is embedded in the Rs dataframe above, 
  # so we don't need to run a BAU model separately.
  
  plan(multisession, workers = 10)
  tictoc::tic()
  # RCP 4.5
  rcp <- 4.5
  output_4.5 <- map(.x = unique(R_input$scenario_id[R_input$rcp == rcp]),
                    .f = ~ run_model_now(
                      expanded_grid = data.frame(
                        scenario = "PNA and HS MPAs",
                        scenario_clean = "PNA and HS MPAs",
                        alpha = alphas,
                        theta = base_theta,
                        trade = TRUE,
                        expected_rcp = rcp,
                        time_horizon = time_horizon),
                      q = q,
                      p = p,
                      R = pull(filter(R_input, scenario_id == .x), R_new)) %>% # Iterate through the different Rvecs
                      mutate(scenario_id = .x)
  ) %>%
    list_rbind()
  
  # Repeat for RCP 8.5
  rcp <- 8.5
  output_8.5 <- map(.x = unique(R_input$scenario_id[R_input$rcp == rcp]),
                    .f = ~ run_model_now(
                      expanded_grid = data.frame(
                        scenario = "PNA and HS MPAs",
                        scenario_clean = "PNA and HS MPAs",
                        alpha = alphas,
                        theta = base_theta,
                        trade = TRUE,
                        expected_rcp = rcp,
                        time_horizon = time_horizon),
                      q = q,
                      p = p,
                      R = pull(filter(R_input, scenario_id == .x), R_new)) %>% # Iterate through the different Rvecs
                      mutate(scenario_id = .x)
  ) %>%
    list_rbind()
  tictoc::toc()
  rm(rcp)
  plan(sequential)
  
  # Bind the two outputs and join the PNA and nonPNA R targets 
  # (Must join by expected_rcp so that years<0 get joined correctly)
  model_output <- output_4.5 %>% 
    bind_rows(output_8.5) %>%
    left_join(dplyr::distinct(R_input, 
                              expected_rcp = rcp, 
                              PNA_R_target, 
                              nonPNA_R_target, 
                              scenario_id), 
              by = c("scenario_id", "expected_rcp"))
  
  # Save results
  if(save) {
    write_csv(model_output, file.path(dir_tables, "hs_and_pna_incremental_protection.csv"))
  }
  
  tictoc::toc()
  
} else {
  
  # Read in existing results
  model_output <- read_csv(file.path(dir_tables, existing_model_output))
  
}
