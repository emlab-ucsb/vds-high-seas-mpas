## ::::::::::::::::::::::::::::::::::::::::::
## Script name: run_theta_sensitivity.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2025-02-13
## Purpose:
## Run sensitivity analysis for the tuna movement 
## parameter (theta) in the VDS model
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##   
## ::::::::::::::::::::::::::::::::::::::::::

###
# Setup 
###

# Source files
source(file.path(here::here(), "scripts", "02_model", "00_model_setup.R"))

# Whether to save outputs and re-run models
rerun_model <- FALSE
existing_model_output <- "hs_and_pna_incremental_protection_theta_sens_20250627.csv" # This is the theta sensitivity analysis - in the theta-sensitivity folder
base_case <- file.path(dir_tables, "hs_and_pna_incremental_protection_20250627.csv") # This is the main "base case" model output - in the main folder

###
# Model setup 
###

thetas <- seq(0, 1, 0.25)

# Scenarios for protection
HS_options <- seq(0, 1, 0.01)
PNA_options <- c(0, 0.3)

R_targets <- expand_grid(rcp = c(4.5, 8.5),
                         PNA_R_target = PNA_options, 
                         HS_R_target = HS_options) %>% 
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

###
# Run models
###

if(rerun_model) {
  #### Run model ####
  
  # The BAU scenario is embedded in the Rs dataframe above, 
  # so we don't need to run a BAU model separately.
  
  plan(multisession, workers = 10)
  tictoc::tic()
  # RCP 4.5
  rcp <- 4.5
  output_4.5 <- map(.x = unique(R_input$scenario_id[R_input$rcp == rcp]),
                    .f = ~ run_model_now(
                      expanded_grid = expand_grid(
                        scenario = "PNA and HS MPAs",
                        scenario_clean = "PNA and HS MPAs",
                        alpha = alphas,
                        theta = thetas,
                        trade = TRUE,
                        expected_rcp = rcp,
                        time_horizon = time_horizon),
                      p = p,
                      q = q,
                      R = pull(filter(R_input, scenario_id == .x), R_new)) %>% # Iterate through the different Rvecs
                      mutate(scenario_id = .x)
  ) %>%
    list_rbind()
  
  # Repeat for RCP 8.5
  rcp <- 8.5
  output_8.5 <- map(.x = unique(R_input$scenario_id[R_input$rcp == rcp]),
                    .f = ~ run_model_now(
                      expanded_grid = expand_grid(
                        scenario = "PNA and HS MPAs",
                        scenario_clean = "PNA and HS MPAs",
                        alpha = alphas,
                        theta = thetas,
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
  write_csv(model_output, file.path(dir_tables, "supporting-analyses", "theta-sensitivity", paste0("hs_and_pna_incremental_protection_theta_sens_", str_remove_all(Sys.Date(), "-"), ".csv")))
} else {
  
  # Read in existing results
  model_output <- read_csv(file.path(dir_tables, "supporting-analyses", "theta-sensitivity", existing_model_output))
  
}

# Grab basecase
basecase_output <- read_csv(base_case)

# Combine with model_output
basecase_output <- basecase_output %>% 
  mutate(PNA_R_target = round(PNA_R_target, digits = 5), # silly hidden decimals
         nonPNA_R_target = round(nonPNA_R_target, digits = 5)) %>% 
  filter(PNA_R_target %in% unique(round(R_input$PNA_R_target, digits = 5)) & 
           nonPNA_R_target %in% unique(round(R_input$nonPNA_R_target, digits = 5))) %>% 
  mutate(scenario_id = scenario_id + max(R_input$scenario_id)) # add additional scenarios

model_output <- model_output %>% 
  bind_rows(basecase_output)

###
# Process revenue results 
###

# Calculate country-level annual revenues
revenues <- calculate_revenues(model_output)

# Calculate total cumulative PNA revenue
revenues_tot <- revenues %>% 
  filter(year >= 0 & country != "HS") %>% 
  group_by(scenario_id, PNA_R_target, nonPNA_R_target, trade, alpha,theta, expected_rcp, time_horizon) %>% 
  summarize(rev = sum(rev_tot),
            disc_rev = sum(rev_tot_disc)) %>%
  ungroup() 

# Calculate total cumulative PNA revenue for BAU scenarios
revenues_tot_bau <- revenues_tot %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(baseline_rev = rev,
         baseline_disc_rev = disc_rev) %>% 
  dplyr::select(expected_rcp, contains("rev"), theta)

rev_change <- revenues_tot %>% 
  left_join(revenues_tot_bau, by = c("expected_rcp", "theta")) %>% 
  mutate(rev_change = rev - baseline_rev,
         disc_rev_change = disc_rev - baseline_disc_rev,
         rev_change_perc = (rev - baseline_rev) / baseline_rev,
         disc_rev_change_perc = (disc_rev - baseline_disc_rev) / baseline_disc_rev) %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

###
# Plot results
###

# One idea is to do lines
ggplot() + 
  geom_line(data = rev_change %>% filter(expected_rcp == 4.5 & round(theta, digits = 2) == round(base_theta, digits = 2)) %>% 
             mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))), 
           mapping = aes(x = HS_R_target, y = disc_rev_change_perc, linewidth = "Base case model"), color = "gray") + 
  geom_line(data = rev_change %>% filter(expected_rcp == 4.5) %>% 
              mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))), 
            mapping = aes(x = HS_R_target, y = disc_rev_change_perc, group = factor(round(theta, digits = 2)), color = factor(round(theta, digits = 2)))) + 
  facet_wrap(~PNA_R_target_label) + 
  scale_linetype_manual(values = 1, guide = guide_legend(order = 1)) +
  scale_color_viridis_d(guide = guide_legend(order = 2, nrow = 1)) +
  scale_y_continuous(label = scales::percent) + 
  scale_x_continuous(label = scales::percent) + 
  geom_hline(yintercept = 0, linetype = "dashed") + 
  labs(x = "High seas protection (%)", 
       y = "Change in VDS revenue relative to BAU (%)", 
       color = "Movement parameter (θ)", 
       linewidth = NULL) +
  theme_classic() + 
  theme(legend.position = "bottom", 
        legend.box = "vertical", 
        text = element_text(family = "Helvetica"))

# Save the result 
walk(.x = c(".png", ".tiff"),
     ~ggsave(filename = paste0(file.path(dir_figures, "theta_sensitivity_rcp4.5"), .x), 
             width = 6, height = 4.5, bg = "white", dpi = 400))
  
# Check the biomass outputs for each of the models to see if it's working properly
model_output_annual <- model_output %>% 
  # mutate(PNA = ifelse(country == "HS", "nonPNA", "PNA")) %>% 
  group_by(year,  expected_rcp, PNA_R_target, nonPNA_R_target, theta) %>% 
  summarise(sum_Xi = sum(Xi)) %>% 
  ungroup() %>% 
  group_by(expected_rcp, PNA_R_target, nonPNA_R_target, theta) %>% 
  summarise(mean_Xi = mean(sum_Xi)) %>% 
  ungroup() %>% 
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

bau_annual <- model_output_annual %>% 
  filter(PNA_R_target == 0 & HS_R_target == 0)

comparison_Xi <- model_output_annual %>% 
  left_join(bau_annual %>% select(expected_rcp, mean_Xi, theta) %>% 
              rename(baseline_Xi = mean_Xi)) %>% 
  mutate(Xi_change = mean_Xi - baseline_Xi,
         Xi_change_perc = (mean_Xi - baseline_Xi) / baseline_Xi)

ggplot() + 
  geom_line(data = comparison_Xi %>% 
              filter(expected_rcp == 4.5 & PNA_R_target %in% c(0, 0.3) & round(theta, digits = 2) == round(base_theta, digits = 2)) %>% 
              mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))), 
            mapping = aes(x = HS_R_target, y = Xi_change_perc, linewidth = "Base case model"), color = "gray") + 
  geom_line(data = comparison_Xi %>% 
              filter(PNA_R_target %in% c(0, 0.3) & expected_rcp == 4.5) %>% 
              mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))), 
            mapping = aes(x = HS_R_target, y = Xi_change_perc, group = factor(round(theta, digits = 2)), color = factor(round(theta, digits = 2)))) + 
  facet_wrap(vars(PNA_R_target)) + 
  scale_linetype_manual(values = 1, guide = guide_legend(order = 1)) +
  scale_color_viridis_d(guide = guide_legend(order = 2, nrow = 1)) +
  scale_y_continuous(label = scales::percent) + 
  scale_x_continuous(label = scales::percent) + 
  geom_hline(yintercept = 0, linetype = "dashed") + 
  labs(x = "High seas protection (%)", 
       y = "Change in total biomass relative to BAU (%)", 
       color = "Movement parameter (θ)", 
       linewidth = NULL) +
  theme_classic() + 
  theme(legend.position = "bottom", 
        legend.box = "vertical", 
        text = element_text(family = "Helvetica"))
