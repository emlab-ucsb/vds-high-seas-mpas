## ::::::::::::::::::::::::::::::::::::::::::
## Script name: fig_3_fig_s8_model_time_series.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-02-04
## Purpose:
## Create a time series figure of our simulations
## including biomass, effort, harvest, and vessel-day price
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Include both RCPs for supplemental information   
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here)

source(here("scripts", "02_model", "00_model_setup.R"))

#### Load and process data ####

# Read in model output
model_output <- readRDS(file.path(dir_tables, "hs_and_pna_incremental_protection.rds"))

# Choose scenarios to plot
# Both RCPS:
# 1. BAU
# 2. PNA 30%, HS 0% 
# 3. PNA 30%, HS 100%
scenarios_to_plot <- model_output %>% 
  filter(
    (near(PNA_R_target, 0) & near(nonPNA_R_target, 0)) | # Get BAU for both RCPs, OR
      (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_4.5, 0) | near(nonPNA_R_target/R_HS_4.5, 1))) | # Get PNA 30% and HS 0 and 100% for RCP 4.5, OR
      (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_8.5, 0) | near(nonPNA_R_target/R_HS_8.5, 1)))) %>% # Get PNA 30% and HS 0 and 100% for RCP 8.5
  distinct(scenario_id, expected_rcp, PNA_R_target, nonPNA_R_target) %>%
  print() %>% # Visual check that we indexed what we wanted
  pull(scenario_id)

# Wrangle data for plotting
ts_data <- model_output %>% 
  filter(scenario_id %in% scenarios_to_plot,
         year >= 0) %>% 
  # Give each scenario a clean name, and add a region column
  mutate(scenario_clean = case_when(
    (near(PNA_R_target, 0) & near(nonPNA_R_target, 0)) ~ "PNA 0%, HS 0% (BAU)",
    (near(PNA_R_target, 0.3) & near(nonPNA_R_target, 0)) ~ "PNA 30%, HS 0%",
    (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_4.5, 1)|near(nonPNA_R_target/R_HS_8.5, 1)) ~ "PNA 30%, HS 100%")),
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

#### Make plots ####

# Colors to match the raster plots
pal <- c(scales::muted("blue"), scales::muted("red")) 

# Define the variables to plot
vars_to_plot <- c("pi",
                  "sum_effort",
                  "sum_harvest_mmt", 
                  "sum_biomass_mmt")

# Define plotting function
plot_time_series <- function(rcp, var, var_label) {
  ggplot(filter(plot_data, variable == var, expected_rcp == rcp),
         aes(x = year, y = value, color = scenario_clean, linetype = region, size = scenario_clean)) +
    geom_line(alpha = 0.75) +
    geom_vline(xintercept = 1, color = "black", linetype = "dashed") +
    scale_size_manual(values = c("PNA 0%, HS 0% (BAU)" = 1.5,
                                 "PNA 30%, HS 0%" = 0.5,
                                 "PNA 30%, HS 100%" = 0.5)) +
    scale_x_continuous(breaks = seq(0, time_horizon, 5)) +
    scale_y_continuous(limits = c(0, NA)) +
    scale_color_manual(values = c("PNA 0%, HS 0% (BAU)" = "gray75",
                                  "PNA 30%, HS 0%" = pal[1],
                                  "PNA 30%, HS 100%" = pal[2])) +
    labs(x = "Year", 
         y = var_label,
         color = "MPA scenario",
         size = "MPA scenario",
         linetype = "Region")
}

# RCP 4.5 plots
plots_absolute_4.5 <- map2(
  .x = unique(plot_data$variable[plot_data$variable %in% vars_to_plot]), 
  .y = unique(plot_data$variable_label[plot_data$variable %in% vars_to_plot]),
  ~plot_time_series(rcp = 4.5, var = .x, var_label = .y))


# RCP 8.5 plots
plots_absolute_8.5 <- map2(
  .x = unique(plot_data$variable[plot_data$variable %in% vars_to_plot]), 
  .y = unique(plot_data$variable_label[plot_data$variable %in% vars_to_plot]),
  ~plot_time_series(rcp = 8.5, var = .x, var_label = .y))

# Add an arrow to what will become the bottom panel to indicate year of MPA implementation
plots_absolute_4.5[[2]] <- plots_absolute_4.5[[2]] +
  geom_segment(x = 7, y = 0.5, xend = 1.5, yend = 0.5,
               color = "black",
               arrow = arrow(length = unit(0.2, "cm"), type = "open"),
               size = 0.4, show.legend = FALSE) +
  annotate("text", size = 3.5, x = 5, y = 0.5, label = "MPA implementation", hjust = -0.1)
  
plots_absolute_8.5[[2]] <- plots_absolute_8.5[[2]] +
  geom_segment(x = 7, y = 0.5, xend = 1.5, yend = 0.5,
               color = "black",
               arrow = arrow(length = unit(0.2, "cm"), type = "open"),
               size = 0.4, show.legend = FALSE) +
  annotate("text", size = 3.5, x = 5, y = 0.5, label = "MPA implementation", hjust = -0.1)

#### Arrange and save plots ####

# Suppress redundant x labels

# 4.5
(absolute_fig_4.5 <- ggpubr::ggarrange(plots_absolute_4.5[[1]] + xlab(NULL),
                                       plots_absolute_4.5[[4]] + xlab(NULL),
                                       plots_absolute_4.5[[3]] + xlab(NULL),
                                       plots_absolute_4.5[[2]],
                                       labels = "auto", 
                                       font.label = list(face = "bold.italic"), # To match the fig in SI using egg::ggarrange()
                                       nrow = length(plots_absolute_4.5), 
                                       common.legend = TRUE, 
                                       align = "hv",
                                       legend = "right",
                                       vjust = 1)
)
walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = absolute_fig_4.5,
             filename = paste0(file.path(dir_figures, "model_time_series_4.5"), .x), 
             height = 5, width = 3.42, scale = 1.25, bg = "white"))


# 8.5
(absolute_fig_8.5 <- ggpubr::ggarrange(plots_absolute_8.5[[1]] + xlab(NULL),
                                       plots_absolute_8.5[[4]] + xlab(NULL),
                                       plots_absolute_8.5[[3]] + xlab(NULL),
                                       plots_absolute_8.5[[2]],
                                       labels = "auto", 
                                       font.label = list(face = "bold.italic"), # To match the fig in SI using egg::ggarrange()
                                       nrow = length(plots_absolute_8.5), 
                                       common.legend = TRUE, 
                                       align = "hv",
                                       legend = "right",
                                       vjust = 1)
)
walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = absolute_fig_8.5,
             filename = paste0(file.path(dir_figures, "model_time_series_8.5"), .x), 
             height = 5, width = 3.42, scale = 1.25, bg = "white"))

# Both RCPs
(absolute_fig_4.5_8.5 <- egg::ggarrange(plots = list(plots_absolute_4.5[[1]] + labs(title = "RCP 4.5", x = NULL,) + theme(legend.position = "none"),
                                                     plots_absolute_8.5[[1]] + labs(title = "RCP 8.5", x = NULL, y = NULL) + theme(legend.position = "none"),
                                                     plots_absolute_4.5[[4]] + labs(title = NULL, x = NULL) + theme(legend.position = "none"),
                                                     plots_absolute_8.5[[4]] + labs(title = NULL, x = NULL, y = ""),
                                                     plots_absolute_4.5[[3]] + labs(title = NULL, x = NULL) + theme(legend.position = "none"),
                                                     plots_absolute_8.5[[3]] + labs(title = NULL, x = NULL, y = NULL) + theme(legend.position = "none"),
                                                     plots_absolute_4.5[[2]] + labs(title = NULL, x = NULL) + theme(legend.position = "none"),
                                                     plots_absolute_8.5[[2]] + labs(title = NULL, y = NULL) + theme(axis.title.x = element_text(hjust=-0.5), legend.position = "none")),
                                        labels = letters[1:8], 
                                        font.label = list(face = "bold.italic"), # To match the fig in SI using egg::ggarrange()
                                        nrow = length(plots_absolute_4.5), 
                                        ncol = 2,
                                        legend = "right",
                                        vjust = 1)
)
walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = absolute_fig_4.5_8.5,
             filename = paste0(file.path(dir_figures, "model_time_series_4.5_8.5"), .x), 
             height = 5, width = 5.6, scale = 1.25, bg = "white")) # Specific width to match the scale in the smaller figs

# # Relative changes (no BAU curve) - not using these as of 2/2025, so no longer updating
# plot_data_no_bau <- filter(plot_data, scenario_clean != "PNA 0%, HS 0% (BAU)")
# 
# plots_relative <- map2(
#   .x = unique(plot_data$variable[plot_data$variable %in% vars_to_plot]), 
#   .y = unique(plot_data$variable_label_rel[plot_data$variable %in% vars_to_plot]),
#   ~{ggplot(filter(plot_data_no_bau, variable == .x),
#            aes(x = year, y = value_rel, linetype = scenario_clean, color = region)) +
#       geom_hline(yintercept = 0, linetype = "longdash", color = "gray75") +
#       geom_line() +
#       geom_vline(xintercept = 1, color = "black", linetype = "dashed") +
#       scale_x_continuous(breaks = seq(0, time_horizon, 5)) +
#       scale_color_manual(values = pal) +
#       labs(x = "Year", 
#            y = .y,
#            linetype = "MPA scenario",
#            color = "Region",
#            size = "MPA scenario")}
# )
# 
# # Add an arrow to what will become the bottom panel to indicate year of MPA implementation
# plots_relative[[2]] <- plots_relative[[2]] +
#   geom_segment(x = 7, y = 0.05, xend = 1.5, yend = 0.05,
#                color = "black",
#                arrow = arrow(length = unit(0.2, "cm"), type = "open"),
#                size = 0.4, show.legend = FALSE) +
#   annotate("text", size = 3.5, x = 5, y = 0.05, label = "MPA implementation", hjust = -0.1)
# 
# # Arrange plots in the desired order
# (relative_fig <- ggpubr::ggarrange(plots_relative[[1]], 
#                                    plots_relative[[4]], 
#                                    plots_relative[[3]], 
#                                    plots_relative[[2]], 
#                                    labels = "auto", 
#                                    font.label = list(face = "bold.italic"), # To match the fig in SI using egg::ggarrange()
#                                    nrow = length(plots_relative),
#                                    align = "hv",
#                                    common.legend = TRUE, 
#                                    legend = "right",
#                                    vjust = 1)
# )
# 
# walk(.x = c(".png", ".tiff"),
#      ~ggsave(plot = relative_fig,
#              filename = paste0(file.path(dir_figures, "model_time_series_relative"), .x),
#              height = 5, width = 3.42, scale = 1.25, bg = "white"))
