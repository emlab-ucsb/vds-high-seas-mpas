#' ::::::::::::::::::::::::::::::::::::::::::
#' Script name: fig_s9_biomass_in_mpa_sensitivity.R
#' Author: Danielle Ferraro, emLab, UC Santa Barbara
#' Date: 2026-02-03
#' Purpose:
#' Generate figure showing how predicted changes in VDS revenue
#' change depending on how much biomass is within a 30% area
#' closure of the PNA EEZs, and how this interacts with HS 
#' protection levels. 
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
  mutate(scenario = "base_case",
         scenario_clean = "Base case")

#### Inspect ####

# Combine all model outputs 
model_outputs <- bind_rows(biomass_sens_output, 
                           base_case_output)

# Re-code scenario ids because there are duplicates across the two datasets
model_outputs <- model_outputs |> 
  group_by(scenario_clean, scenario, expected_rcp, PNA_R_target, nonPNA_R_target) |>
  mutate(scenario_id = cur_group_id()) |>
  ungroup()

# Colors 
pal <- c("#987284", "#9DBF9E", "#FCC981", "gray75") 

# Quick plot of time series data
model_outputs |> 
  group_by(year, scenario, scenario_clean, scenario_id, nonPNA_R_target, PNA_R_target) |>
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
  ggplot(aes(x = year, y = value, color = scenario_clean)) +
  geom_line() +
  scale_color_manual(values = c("Base case" = pal[3],
                                "High biomass" = pal[1],
                                "Low biomass" = pal[2])) +  
  ggtitle("30% PNA protection scenarios, with 0% HS protection") +
  facet_wrap(vars(variable), scales = "free_y")

# Make region-disaggregated time series plots (incl. BAU) as in paper
# First identify which scenarios to plot
scenarios_to_plot <- model_outputs %>% 
  filter(
    (near(PNA_R_target, 0) & near(nonPNA_R_target, 0)) | # Get BAU for both RCPs, OR
      (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_4.5, 0) | near(nonPNA_R_target/R_HS_4.5, 1))) | # Get PNA 30% and HS 0 and 100% for RCP 4.5, OR
      (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_8.5, 0) | near(nonPNA_R_target/R_HS_8.5, 1)))) %>% # Get PNA 30% and HS 0 and 100% for RCP 8.5
  distinct(scenario_id, scenario, expected_rcp, PNA_R_target, nonPNA_R_target) %>%
  # Just HS closed for now actually
  filter(nonPNA_R_target == 0) %>%
  print() %>% # Visual check that we indexed what we wanted
  pull(scenario_id)

# Wrangle data for plotting
ts_data <- model_outputs %>% 
  filter(scenario_id %in% scenarios_to_plot,
         year >= 0) %>% 
  # Label the BAU scenario
  mutate(scenario_clean = if_else((near(PNA_R_target, 0) & near(nonPNA_R_target, 0)), 
                                  "BAU",
                                scenario_clean),
         region = case_match(country,
                        pna_iso3 ~ "PNA",
                        "HS" ~ "nonPNA")) %>%
  # Calculate fishable biomass: scale patch-wise biomass by its respective omega value
  rowwise() %>% 
  mutate(Xi_fishable = if_else(expected_rcp == 4.5,
                               Xi * omega_calc(base_theta, R0_vec_4.5[[country]]),
                               Xi * omega_calc(base_theta, R0_vec_8.5[[country]]))) %>% 
  ungroup() %>% 
  group_by(year, region, scenario_clean, scenario_id, expected_rcp, PNA_R_target, nonPNA_R_target) %>%
  summarize(pi = unique(pi),
            sum_biomass_mmt = sum(Xi)/1e6,
            sum_fishable_biomass_mmt = sum(Xi_fishable)/1e6,
            sum_harvest_mmt = sum(Hi)/1e6,
            sum_effort = sum(Ei)) %>%
  ungroup() %>% 
  mutate(pi = if_else(region == "nonPNA", NA_real_, pi)) %>%  # Only keep VD price data for PNA
  pivot_longer(cols = c(pi, sum_biomass_mmt, sum_fishable_biomass_mmt, sum_harvest_mmt, sum_effort), names_to = "variable", values_to = "value") %>% 
  mutate(variable_label = case_match(variable,
                                     "pi" ~ "Vessel-day\nprice (USD)",
                                     "sum_biomass_mmt" ~ "Biomass\n(MMT)",
                                     "sum_fishable_biomass_mmt" ~ "Fishable biomass\n(MMT)",
                                     "sum_harvest_mmt" ~ "Harvest\n(MMT)",
                                     "sum_effort" ~ "Effort\n(vessel-days)"),
         # Prep HS protection column for easier plotting
         HS_R_target = if_else(expected_rcp == 4.5,
                               scales::percent(nonPNA_R_target/R_HS_4.5, accuracy = 2),
                               scales::percent(nonPNA_R_target/R_HS_8.5, accuracy = 2))) 

ts_data_bau <- ts_data %>% 
  filter(str_detect(scenario_clean, "BAU")) %>% 
  rename(value_bau = value) %>% 
  select(-scenario_id, -scenario_clean, -PNA_R_target, -nonPNA_R_target, -HS_R_target)

plot_data <- ts_data %>% 
  left_join(ts_data_bau, by = c("expected_rcp", "year", "region", "variable", "variable_label")) %>% 
  mutate(value_rel = (value - value_bau) / value_bau,
         variable_label_rel = case_match(variable,
                                         "pi" ~ "Change in\nvessel-day price",
                                         "sum_biomass_mmt" ~ "Change in\nbiomass",
                                         "sum_fishable_biomass_mmt" ~ "Change in\nfishable biomass",
                                         "sum_harvest_mmt" ~ "Change in\nharvest",
                                         "sum_effort" ~ "Change in\neffort"))


# Colors 
pal <- c("#987284", "#9DBF9E", "#FCC981", "gray75") 

# Define the variables to plot
vars_to_plot <- c("pi",
                  "sum_effort",
                  "sum_harvest_mmt", 
                  "sum_biomass_mmt")

# Define plotting function
plot_time_series <- function(rcp, var, var_label) {
  ggplot(filter(plot_data, variable == var, expected_rcp == rcp),
         aes(x = year, y = value, color = scenario_clean, linetype = region, size = scenario_clean, group = interaction(scenario_clean, region, scenario_id))) +
    geom_line(alpha = 0.9) +
    geom_vline(xintercept = 1, color = "black", linetype = "dashed") +
    scale_size_manual(values = c("BAU" = 1.5,
                                 "Base case" = 0.5,
                                 "High biomass" = 0.5,
                                 "Low biomass" = 0.5)) +
    scale_x_continuous(breaks = seq(0, time_horizon, 5)) +
    scale_y_continuous(limits = c(NA, NA)) +
    scale_color_manual(values = c("BAU" = pal[4],
                                  "Base case" = pal[3],
                                  "High biomass" = pal[1],
                                  "Low biomass" = pal[2])) +
    labs(x = "Year", 
         y = var_label,
         color = "MPA scenario",
         size = "MPA scenario",
         linetype = "Region")
}

# Look up the axis label for each variable
var_labels <- plot_data %>% 
  distinct(variable, variable_label) %>% 
  deframe()

# RCP 4.5 plots (in the order given by vars_to_plot)
plots_absolute_4.5 <- map(
  .x = vars_to_plot,
  ~plot_time_series(rcp = 4.5, var = .x, var_label = var_labels[[.x]]))

(absolute_fig_4.5 <- ggpubr::ggarrange(plotlist = plots_absolute_4.5,
                                       labels = "auto", 
                                       font.label = list(face = "bold.italic"), # To match the fig in SI using egg::ggarrange()
                                       nrow = length(plots_absolute_4.5), 
                                       common.legend = TRUE, 
                                       align = "hv",
                                       legend = "right",
                                       vjust = 1)
)

#### Process data ####

# Calculate revenues
revenues <- calculate_revenues(model_outputs)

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

#### Plot ####

# Ribbon plot

rev_change_ribbon <- rev_change |> 
  filter(PNA_R_target == 0.3,
         scenario_clean %in% c("Base case", "High biomass", "Low biomass")) |>
  select(expected_rcp, HS_R_target, scenario_clean, disc_rev_change_perc) |>
  pivot_wider(names_from = scenario_clean, values_from = disc_rev_change_perc) |>
  arrange(expected_rcp, HS_R_target) 

# Get the range between the high biomass and low biomass scenarios for the 0% HS closure scenario
rev_change_ribbon |> 
  filter(HS_R_target == 0)

ggplot(rev_change_ribbon, aes(x = HS_R_target)) +
  geom_ribbon(aes(ymin = `Low biomass`, ymax = `High biomass`, 
                  fill = "Range between high biomass & low biomass bookend scenarios"),
              alpha = 0.2, inherit.aes = TRUE) +
  geom_line(aes(y = `Base case`, color = "Base case scenario")) +
  scale_fill_manual(values = c("Range between high biomass & low biomass bookend scenarios" = "dodgerblue4")) +
  scale_color_manual(values = c("Base case scenario" = "black")) +
  guides(fill = guide_legend(override.aes = list(alpha = 0.2)),
         color = guide_legend(override.aes = list(linetype = "solid"))) +
  scale_y_continuous(label = scales::percent) + 
  scale_x_continuous(label = scales::percent) + 
  geom_hline(yintercept = 0, linetype = "dashed") + 
  labs(x = "High seas protection (%)",
       y = "Change in VDS revenue relative to BAU (%)",
      fill = NULL,
    color = NULL) +
  theme_classic() + 
  theme(legend.position = "bottom", 
        legend.title = element_text(vjust = 0.8), 
        text = element_text(family = "Helvetica"))

# Save 
walk(.x = c(".png", ".tiff"),
     ~ggsave(filename = paste0(file.path(dir_figures, "biomass_in_mpa_sensitivity_4.5"), .x), 
             width = 6.5, height = 4.5, bg = "white", dpi = 400))

#### Get results values ####

# Range of PNA revenue change (vs. BAU) in a 30% protection scenario with 0% HS protection
# across the low/high biomass bookend scenarios (and base case), by RCP
rev_change |> 
  filter(near(PNA_R_target, 0.3),
         near(HS_R_target, 0),
         scenario_clean %in% c("Base case", "High biomass", "Low biomass")) |> 
  select(expected_rcp, scenario_clean, rev_change, disc_rev_change, rev_change_perc, disc_rev_change_perc) |> 
  arrange(expected_rcp, disc_rev_change_perc)
