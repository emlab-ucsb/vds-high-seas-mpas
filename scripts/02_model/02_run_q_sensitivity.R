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

# Source files
source(here::here("scripts", "02_model", "00_model_setup.R"))

# Load libraries
library(foreach)
library(doParallel)

# Whether to save outputs and re-run models
rerun_model <- FALSE
#run_date <- "20250627"
base_case <- file.path(dir_tables, "hs_and_pna_incremental_protection.rds") # Main model results - this is in the main folder

if(rerun_model) { 
  
  # Register cluster
  n_cores <- 10
  cluster <- makeCluster(n_cores)
  registerDoParallel(cluster)
  
  # Run this for groups of closure scenarios
  foreach(qs = 1:100) %dopar% {
    run_q_sensitivity()
  } 

  # Stop cluster
  stopCluster(cl = cluster)

}
  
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

# # Create a figure to inspect variables relative to BAU over time
# inspect_element <- function(element_name, PNA_nonPNA = FALSE, include_nonPNA = FALSE) { 
#   # Function chosen
#   f <- match.fun(ifelse(element_name == "pi", "mean", "sum"))
#   
#   # Calculate the change
#   change <- map_df(.x = list.files(file.path(dir_tables, "supporting-analyses", "q-sensitivity"), pattern = ".rds", full.names = TRUE), 
#                    .f = ~{ 
#                      t_output <- readRDS(.x)
#                      
#                      t_output$value_of_interest <- t_output[[element_name]]
#                      
#                      # Include the nonPNA? 
#                      if(!include_nonPNA) { 
#                        t_output <- t_output %>% 
#                          filter(country != "HS")
#                      }
#                      
#                      # Calculate mean value over time
#                      output <- t_output %>% 
#                        filter(year > 0) %>% 
#                        mutate(is_PNA = ifelse(country == "HS", "nonPNA", "PNA")) %>% 
#                        distinct(PNA_R_target, nonPNA_R_target, year, value_of_interest, expected_rcp, q_iteration, is_PNA) %>%
#                        group_by(PNA_R_target, nonPNA_R_target, expected_rcp, q_iteration, is_PNA, year) %>% 
#                        summarise(val = f(value_of_interest)) %>% 
#                        ungroup() %>% 
#                        group_by(PNA_R_target, nonPNA_R_target, expected_rcp, q_iteration, is_PNA) %>% 
#                        summarise(val = mean(val)) %>% 
#                        ungroup()
#                      
#                      # Calculate total cumulative PNA revenue for BAU scenarios
#                      output_bau <- output %>% 
#                        filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
#                        rename(baseline_val = val) %>% 
#                        dplyr::select(expected_rcp, baseline_val, q_iteration, is_PNA)
#                      
#                      output %>% 
#                        left_join(output_bau, by = c("expected_rcp", "q_iteration", "is_PNA")) %>% 
#                        mutate(val_change = val - baseline_val,
#                               val_change_perc = (val - baseline_val) / baseline_val) %>% 
#                        # Add a column with the HS R target (by RCP) so it's ready for plotting
#                        mutate(HS_R_target = if_else(expected_rcp == 4.5, 
#                                                     nonPNA_R_target/R_HS_4.5, 
#                                                     nonPNA_R_target/R_HS_8.5))
#                      
#                         } ) 
#     
#     # Calculate the quantiles of these results 
#     change_summary <- change %>% 
#       group_by(PNA_R_target, HS_R_target, nonPNA_R_target, expected_rcp, is_PNA) %>% 
#       summarise(mid_point = quantile(val_change_perc, 0.5), 
#                 lower_bound = quantile(val_change_perc, 0.025), 
#                 upper_bound = quantile(val_change_perc, 0.975)) %>% 
#       ungroup()
#     
#     # Add some for the base case
#     output_basecase <- basecase_output
#     output_basecase$value_of_interest <- basecase_output[[element_name]]
#     
#     if(!include_nonPNA) { 
#       output_basecase <- output_basecase %>% filter(country != "HS") 
#     }
#     
#     output_basecase <- output_basecase %>% 
#       filter(year > 0) %>%
#       mutate(is_PNA = ifelse(country == "HS", "nonPNA", "PNA")) %>% 
#       distinct(PNA_R_target, nonPNA_R_target, year, value_of_interest, expected_rcp, is_PNA) %>%
#       group_by(PNA_R_target, nonPNA_R_target, expected_rcp, is_PNA, year) %>% 
#       summarise(val = f(value_of_interest)) %>% 
#       ungroup() %>% 
#       group_by(PNA_R_target, nonPNA_R_target, expected_rcp, is_PNA) %>% 
#       summarise(val = mean(val)) %>% 
#       ungroup()
#     
#     # Calculate total cumulative PNA revenue for BAU scenarios
#     output_basecase_bau <- output_basecase %>% 
#       filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
#       rename(baseline_val = val) %>% 
#       dplyr::select(expected_rcp, baseline_val, is_PNA)
#     
#     change_basecase <- output_basecase %>% 
#       left_join(output_basecase_bau, by = c("expected_rcp", "is_PNA")) %>% 
#       mutate(val_change = val - baseline_val,
#              val_change_perc = (val - baseline_val) / baseline_val) %>% 
#       # Add a column with the HS R target (by RCP) so it's ready for plotting
#       mutate(HS_R_target = if_else(expected_rcp == 4.5, 
#                                    nonPNA_R_target/R_HS_4.5, 
#                                    nonPNA_R_target/R_HS_8.5))
#     
#     # Only keep the iterations we care about
#     change_basecase <- change_basecase %>%
#       mutate(PNA_R_target = round(PNA_R_target, digits = 5), # silly hidden decimals
#              nonPNA_R_target = round(nonPNA_R_target, digits = 5)) %>% 
#       filter(PNA_R_target %in% unique(round(R_input$PNA_R_target, digits = 5)) & 
#                nonPNA_R_target %in% unique(round(R_input$nonPNA_R_target, digits = 5)))
#     
#     # One idea is to do lines
#     fig <- ggplot() + 
#       geom_ribbon(data = change_summary %>% filter(expected_rcp == 4.5) %>%
#                     mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))),
#                   mapping = aes(x = HS_R_target, ymin = lower_bound, ymax = upper_bound, fill = "95% quantile interval"), alpha = 0.3) +
#       geom_line(data = change_summary %>% filter(expected_rcp == 4.5) %>%
#                   mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))),
#                 mapping = aes(x = HS_R_target, y = mid_point, linetype = "50% quantile")) +
#       geom_line(data = change_basecase %>% filter(expected_rcp == 4.5) %>%
#                   mutate(PNA_R_target_label = paste0("PNA protection: ", scales::percent(PNA_R_target))),
#                 mapping = aes(x = HS_R_target, y = val_change_perc, color = "Base case")) +
#       facet_wrap(vars(PNA_R_target_label, is_PNA)) + 
#       scale_fill_manual(values = "olivedrab", guide = guide_legend(order = 3)) +
#       scale_linetype_manual(values = 1, guide = guide_legend(order = 2)) + 
#       scale_color_manual(values = "gray", guide = guide_legend(order = 1)) +
#       scale_y_continuous(label = scales::percent) + 
#       scale_x_continuous(label = scales::percent) + 
#       geom_hline(yintercept = 0, linetype = "dashed") + 
#       labs(x = "High seas protection (%)", 
#            y = paste0("Change in mean", element_name, " relative to BAU (%)"), 
#            fill = NULL, 
#            linetype = NULL, 
#            color = NULL) + 
#       theme_classic() + 
#       theme(legend.position = "bottom", 
#             legend.title = element_text(vjust = 0.8))
#     
#     return(list("change" = change, "change_summary" = change_summary, "fig" = fig))
#   
#   
# }
# 
# # Inspect elements
# inspect_pi <- inspect_element("pi")
# inspect_pi$fig
# 
# inspect_Hi <- inspect_element("Hi", PNA_nonPNA = TRUE, include_nonPNA = TRUE)
# inspect_Hi$fig
# 
# inspect_Xi <- inspect_element("Xi", PNA_nonPNA = TRUE, include_nonPNA = TRUE)
# inspect_Xi$fig
# 
# inspect_Ei <- inspect_element("Ei", PNA_nonPNA = TRUE, include_nonPNA = TRUE)
# inspect_Ei$fig
# 
# # The only thing that looks wonky is pi, everything else looks normal
# # We should look at pi individually, before and after we compare to BAU
# out <- map_df(.x = list.files(file.path(dir_tables, "supporting-analyses", "q-sensitivity"), pattern = ".rds", full.names = TRUE), 
#               .f = ~{ 
#                 t_output <- readRDS(.x)
#                 t_output %>% 
#                   filter(country != "HS" & expected_rcp == 4.5 & year > 0) %>% 
#                   distinct(year, pi, PNA_R_target, nonPNA_R_target, q_iteration)
#               })
# 
# ribbon <- out %>% 
#   filter(nonPNA_R_target %in% c(0, max(out$nonPNA_R_target), unique(out$nonPNA_R_target)[50])) %>% 
#   group_by(nonPNA_R_target, PNA_R_target, year) %>% 
#   summarise(lower = quantile(pi, 0.025), 
#             upper = quantile(pi, 0.975)) %>% 
#   ungroup() 
# 
# ggplot() + 
#   geom_ribbon(data = ribbon %>% 
#                 mutate(PNA_R_target = paste0("PNA = ", scales::percent(PNA_R_target)), 
#                        nonPNA_R_target = paste0("nonPNA = ", scales::percent(nonPNA_R_target))), 
#               mapping = aes(x = year, ymin = lower, ymax = upper, fill = "95% quantiles"), alpha = 0.3) + 
#   geom_line(data = out %>% 
#               filter(nonPNA_R_target %in% c(0, max(out$nonPNA_R_target), unique(out$nonPNA_R_target)[50])) %>% 
#               mutate(PNA_R_target = paste0("PNA = ", scales::percent(PNA_R_target)), 
#                      nonPNA_R_target = paste0("nonPNA = ", scales::percent(nonPNA_R_target))), 
#             mapping = aes(x = year, y = pi, group = q_iteration, color = q_iteration), alpha = 0.5) +
#   facet_wrap(vars(PNA_R_target, nonPNA_R_target)) + 
#   labs(fill = NULL)
# 
# # The above all looks normal, so it must be something happening when we 
# # scale the pi to the BAU pi
# 
# # Compare to baseline
# bau_out <- out %>%
#   filter(nonPNA_R_target == 0 & PNA_R_target == 0) %>%
#   group_by(nonPNA_R_target, PNA_R_target, q_iteration) %>% 
#   summarise(bau_pi = mean(pi)) %>% 
#   ungroup()
# 
# ggplot() + 
#   geom_histogram(data = out %>%
#                    filter(nonPNA_R_target == 0 & PNA_R_target == 0) %>%
#                    mutate(PNA_R_target = paste0("PNA = ", scales::percent(PNA_R_target)), 
#                           nonPNA_R_target = paste0("nonPNA = ", scales::percent(nonPNA_R_target))) %>% 
#                    group_by(q_iteration) %>% 
#                    summarise(mean_pi = mean(pi)) %>% 
#                    ungroup(), 
#                  mapping = aes(x = mean_pi, fill = "BAU")) + 
#   geom_histogram(data = out %>%
#                    filter(nonPNA_R_target %in% c(0, max(out$nonPNA_R_target), unique(out$nonPNA_R_target)[50])) %>%
#                    mutate(PNA_R_target = paste0("PNA = ", scales::percent(PNA_R_target)), 
#                           nonPNA_R_target = paste0("nonPNA = ", scales::percent(nonPNA_R_target))) %>% 
#                    group_by(nonPNA_R_target, PNA_R_target, q_iteration) %>% 
#                    summarise(mean_pi = mean(pi)) %>% 
#                    ungroup(), 
#                  mapping = aes(x = mean_pi, fill = "Varying protection"), alpha = 0.5) + 
#   facet_wrap(vars(PNA_R_target, nonPNA_R_target)) + 
#   scale_fill_manual(values = c("BAU" = "darkgray", 
#                                "Varying protection" = "firebrick4")) + 
#   labs(y = "Frequency of points", 
#        x = "Mean estimated vessel day price", 
#        fill = NULL)
# 
# compare_bau <- out %>% 
#   group_by(nonPNA_R_target, PNA_R_target, q_iteration) %>% 
#   summarise(mean_pi = mean(pi)) %>% 
#   ungroup() %>%
#   left_join(bau_out %>% select(bau_pi, q_iteration)) %>% 
#   mutate(diff = (mean_pi-bau_pi)/bau_pi) 
# 
# ggplot() + 
#   geom_histogram(data = compare_bau %>%
#                    filter(nonPNA_R_target %in% c(0, max(out$nonPNA_R_target), unique(out$nonPNA_R_target)[50])) %>%
#                    mutate(PNA_R_target = paste0("PNA = ", scales::percent(PNA_R_target)), 
#                           nonPNA_R_target = paste0("nonPNA = ", scales::percent(nonPNA_R_target))) %>% 
#                    group_by(nonPNA_R_target, PNA_R_target, q_iteration) , 
#                  mapping = aes(x = diff), alpha = 0.5, fill = "firebrick4") + 
#   facet_wrap(vars(PNA_R_target, nonPNA_R_target)) + 
#   labs(y = "Frequency of points", 
#        x = "Mean estimated vessel day price compared to BAU", 
#        fill = NULL)
# 
# # These plots show us that as we increase the nonPNA protection (and keep PNA protection
# # at 0, the distribution of pis across q_iterations shifts to the right compared to the BAU
# # distribution). If we look under the 30% PNA protection, we see that the distribution starts
# # to the left of the BAU distribution, and also shifts to the right under higher nonPNA protection. 
# # If we then look at the difference between the BAU and protection plots as mean pi/mean BAU pi, 
# # we see more variation at the PNA = 30%; nonPNA = 0% protection comapred to the PNA 30%; nonPNA 25%
# # protection. Effectively, this shows our tradeoff between PNA and nonPNA protection in action.
# 
