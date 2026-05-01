## ::::::::::::::::::::::::::::::::::::::::::
## Script name: fig_s5_q_sensitivity.R
## Author: Echelle Burns, emLab, UC Santa Barbara
## Date: 2025-02-20
## Purpose:
## Generate supplementary figure displaying catchability
## parameter sensitivity analysis results
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##   
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

source(here::here("scripts", "02_model", "00_model_setup.R"))

# Define path to base case
base_case <- file.path(dir_tables, "hs_and_pna_incremental_protection.rds") # Main model results - this is in the main folder

#### Define parameters - copied from 02_run_sensitivity ####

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

rev_change <- map_df(.x = list.files(file.path(dir_tables, "supporting-analyses", "q-sensitivity"), 
                                     pattern = ".rds",
                                     # pattern = paste0(run_date, ".*\\.rds$"), 
                                     full.names = TRUE), 
                     .f = ~{ 
                       t_output <- readRDS(.x) 
                       
                       ###
                       # Process revenue results 
                       ###
                       
                       revenues <- calculate_revenues(t_output)
                       
                       # Calculate total cumulative PNA revenue
                       revenues_tot <- revenues %>% 
                         filter(year >= 0 & country != "HS") %>% 
                         group_by(scenario_id, PNA_R_target, nonPNA_R_target, q_iteration, trade, alpha,theta, expected_rcp, time_horizon) %>% 
                         summarize(rev = sum(rev_tot),
                                   disc_rev = sum(rev_tot_disc)) %>%
                         ungroup() 
                       
                       # Calculate total cumulative PNA revenue for BAU scenarios
                       revenues_tot_bau <- revenues_tot %>% 
                         filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
                         rename(baseline_rev = rev,
                                baseline_disc_rev = disc_rev) %>% 
                         dplyr::select(expected_rcp, contains("rev"), q_iteration)
                       
                       revenues_tot %>% 
                         left_join(revenues_tot_bau, by = c("expected_rcp", "q_iteration")) %>% 
                         mutate(rev_change = rev - baseline_rev,
                                disc_rev_change = disc_rev - baseline_disc_rev,
                                rev_change_perc = (rev - baseline_rev) / baseline_rev,
                                disc_rev_change_perc = (disc_rev - baseline_disc_rev) / baseline_disc_rev) %>% 
                         # Add a column with the HS R target (by RCP) so it's ready for plotting
                         mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                                                      nonPNA_R_target/R_HS_4.5, 
                                                      nonPNA_R_target/R_HS_8.5))
                       
                     } 
)

# Calculate base case revenues for comparison 
basecase_output <- readRDS(base_case)
basecase_revenues <- calculate_revenues(basecase_output)

# Calculate total cumulative PNA revenue
basecase_revenues_tot <- basecase_revenues %>% 
  filter(year >= 0 & country != "HS") %>% 
  group_by(scenario_id, PNA_R_target, nonPNA_R_target, trade, alpha,theta, expected_rcp, time_horizon) %>% 
  summarize(rev = sum(rev_tot),
            disc_rev = sum(rev_tot_disc)) %>%
  ungroup() 

# Calculate total cumulative PNA revenue for BAU scenarios
basecase_revenues_tot_bau <- basecase_revenues_tot %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(baseline_rev = rev,
         baseline_disc_rev = disc_rev) %>% 
  dplyr::select(expected_rcp, contains("rev"))

basecase_rev_change <- basecase_revenues_tot %>% 
  left_join(basecase_revenues_tot_bau, by = c("expected_rcp")) %>% 
  mutate(rev_change = rev - baseline_rev,
         disc_rev_change = disc_rev - baseline_disc_rev,
         rev_change_perc = (rev - baseline_rev) / baseline_rev,
         disc_rev_change_perc = (disc_rev - baseline_disc_rev) / baseline_disc_rev) %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

# Only keep the iterations we care about
basecase_rev_change <- basecase_rev_change %>%
  mutate(PNA_R_target = round(PNA_R_target, digits = 5), # silly hidden decimals
         nonPNA_R_target = round(nonPNA_R_target, digits = 5)) %>% 
  filter(PNA_R_target %in% unique(round(R_input$PNA_R_target, digits = 5)) & 
           nonPNA_R_target %in% unique(round(R_input$nonPNA_R_target, digits = 5))) %>% 
  mutate(scenario_id = scenario_id + max(R_input$scenario_id)) # add additional scenarios

###
# Plot results
###

# Plot averages I guess 
rev_change_summary <- rev_change %>% 
  group_by(PNA_R_target, HS_R_target, nonPNA_R_target, expected_rcp) %>% 
  summarise(mid_point = quantile(disc_rev_change_perc, 0.5), 
            # sd_disc_rev_change_perc = sd(disc_rev_change_perc), 
            # n = n(), 
            lower_bound = quantile(disc_rev_change_perc, 0.025), 
            upper_bound = quantile(disc_rev_change_perc, 0.975)) %>% 
  ungroup()

# One idea is to do lines
ggplot() + 
  geom_ribbon(data = rev_change_summary %>% filter(expected_rcp == 4.5) %>%
                mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))),
              mapping = aes(x = HS_R_target, ymin = lower_bound, ymax = upper_bound, fill = "95% quantile interval"), alpha = 0.2) +
  geom_line(data = basecase_rev_change %>% filter(expected_rcp == 4.5) %>%
              mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))),
            mapping = aes(x = HS_R_target, y = disc_rev_change_perc, color = "Base case model")) + 
  facet_wrap(~PNA_R_target_label) + 
  scale_fill_manual(values = "dodgerblue4", guide = guide_legend(order = 3)) +
  scale_linetype_manual(values = 1, guide = guide_legend(order = 2)) + 
  scale_color_manual(values = "black", guide = guide_legend(order = 1)) + 
  scale_y_continuous(label = scales::percent) + 
  scale_x_continuous(label = scales::percent) + 
  geom_hline(yintercept = 0, linetype = "dashed") + 
  labs(x = "High seas protection (%)", 
       y = "Change in VDS revenue relative to BAU (%)", 
       fill = NULL, 
       linetype = NULL, 
       color = NULL) + 
  theme_classic() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8), 
        text = element_text(family = "Helvetica"))

# Save the result 
walk(.x = c(".png", ".tiff"),
     ~ggsave(filename = paste0(file.path(dir_figures, "q_sensitivity_rcp4.5"), .x), 
             width = 6, height = 4.5, bg = "white", dpi = 400))