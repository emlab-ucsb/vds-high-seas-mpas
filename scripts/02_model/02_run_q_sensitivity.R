## ::::::::::::::::::::::::::::::::::::::::::
## Script name: run_q_sensitivity.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2025-02-20
## Purpose:
## Run sensitivity analysis for the catchability 
## parameter (q) in the VDS model
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## 
## ::::::::::::::::::::::::::::::::::::::::::

###
# Setup 
###

run_q_sensitivity <- function() { 
  
  ### 
  # Setup 
  ### 
  
  # Source files
  source(here::here("scripts", "02_model", "00_model_setup.R"))
  
  ###
  # Run sensitivity 
  ###
  
  # Play around with sensitivity around q.
  # Calculate random values for q
  cv <- 0.2
  mean_q <-  q_all
  sd_q <- mean_q*cv
  
  # Grab random samples
  n <- 100
  logmean_q <- log(mean_q^2 / sqrt(sd_q^2 + mean_q^2))
  logsd_q <- sqrt(log(1 + (sd_q^2 / mean_q^2)))
  set.seed(1233)
  rand_q <- rlnorm(n = n, logmean_q, logsd_q)
  
  # Calculate q
  q_s <- data.frame(
    "q_all" = rep(rand_q, each = n_patches),
    "iteration" = rep(1:n, each = n_patches),
    "iso_ter1" = names(area_km)) %>%
    left_join(area_km %>% enframe() %>% rename(iso_ter1 = name, area_km = value)) %>%
    mutate(q = q_all / EEZi * 1e-1 * 5)
  
  set.seed(1238)
  shuffled_rows <- data.frame("iteration" = sample(1:n, 100*10, replace = TRUE),
                              "order" = rep(1:100, each = 10),
                              "iso_ter1" = names(area_km))
  
  shuffled_q_s <- shuffled_rows %>%
    left_join(q_s) %>%
    arrange(order, iso_ter1)
  
  ###
  # Run model for each q option
  ###
  
  # if(rerun_model) { 
    
    # Scenarios for protection
    HS_options <- seq(0, 1, 0.01)
    PNA_options <- c(0, 0.3)
    
    R_targets <- expand_grid(rcp = c(4.5, 8.5),
                             PNA_R_target = PNA_options, 
                             HS_R_target = HS_options, 
                             q_iteration = unique(shuffled_q_s$order)) %>% 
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
      group_by(PNA_R_target, nonPNA_R_target, rcp, q_iteration) %>% 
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
    tictoc::tic()
      
      # RCP 4.5
      rcp <- 4.5
      output_4.5 <- suppressMessages(map(.x = unique(R_input$scenario_id[R_input$rcp == rcp & R_input$q_iteration == qs]),
                        .f = ~ run_model_now(
                          expanded_grid = expand_grid(
                            scenario = "PNA and HS MPAs",
                            scenario_clean = "PNA and HS MPAs",
                            alpha = alphas,
                            theta = base_theta,
                            trade = TRUE,
                            expected_rcp = rcp,
                            time_horizon = time_horizon),
                          p = p,
                          q = (shuffled_q_s %>%
                                 filter(order == unique(pull(filter(R_input, scenario_id == .x), q_iteration))) %>%
                                 arrange(match(iso_ter1, model_patches)) %>%
                                 pull(q)),
                          R = pull(filter(R_input, scenario_id == .x), R_new)) %>% # Iterate through the different Rvecs
                          mutate(scenario_id = .x)
      )) %>%
        list_rbind()
      
      # Repeat for RCP 8.5
      rcp <- 8.5
      output_8.5 <- suppressMessages(map(.x = unique(R_input$scenario_id[R_input$rcp == rcp & R_input$q_iteration == qs]),
                        .f = ~ run_model_now(
                          expanded_grid = expand_grid(
                            scenario = "PNA and HS MPAs",
                            scenario_clean = "PNA and HS MPAs",
                            alpha = alphas,
                            theta = base_theta,
                            trade = TRUE,
                            expected_rcp = rcp,
                            time_horizon = time_horizon),
                          p = p,
                          q = (shuffled_q_s %>%
                                 filter(order == unique(pull(filter(R_input, scenario_id == .x), q_iteration))) %>%
                                 arrange(match(iso_ter1, model_patches)) %>%
                                 pull(q)),
                          R = pull(filter(R_input, scenario_id == .x), R_new)) %>% # Iterate through the different Rvecs
                          mutate(scenario_id = .x), 
                      .inherits = TRUE
        )) %>%
          list_rbind()
        tictoc::toc()
        rm(rcp)
    
      # Bind the two outputs and join the PNA and nonPNA R targets 
      # (Must join by expected_rcp so that years<0 get joined correctly)
      model_output <- suppressMessages(output_4.5 %>% 
        bind_rows(output_8.5) %>%
        left_join(dplyr::distinct(R_input, 
                                  expected_rcp = rcp, 
                                  PNA_R_target, 
                                  nonPNA_R_target, 
                                  scenario_id, 
                                  q_iteration), 
                  by = c("scenario_id", "expected_rcp")))
      
      # Save results
      saveRDS(model_output, file.path(dir_tables, "supporting-analyses", "q-sensitivity", paste0("hs_and_pna_incremental_protection_q_sens_", str_remove_all(Sys.Date(), "-"), "_q_iteration_", qs, ".rds")))
} 

### 
# Setup 
### 

# Load libraries
library(foreach)
library(doParallel)
library(here)

# Source files
source(here::here("scripts", "02_model", "00_model_setup.R"))

# Whether to save outputs and re-run models
rerun_model <- TRUE
#run_date <- "20250627"

if(rerun_model) { 
  
  # Register cluster
  n_cores <- 10
  cluster <- makeCluster(n_cores)
  registerDoParallel(cluster)
  
  # Run this for groups of closure scenarios
  foreach(qs = 1:100, .packages = c("here")) %dopar% {
    run_q_sensitivity()
  } 

  # Stop cluster
  stopCluster(cl = cluster)

}
