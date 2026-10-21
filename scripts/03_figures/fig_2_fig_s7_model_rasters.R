## ::::::::::::::::::::::::::::::::::::::::::
## Script name: fig_2_fig_s7_model_rasters.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-04-01
## Purpose:
## Generate raster plots for paper and pull results numbers
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Include both RCPs for supplemental information   
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here)
library(geomtextpath) # For geom_textcontour() function to label contour lines. Installation errors were resolved with: brew install harfbuzz fribidi
library(ggh4x)        # For facet_wrap2() function allowing x and y axes to all facets
library(egg)          # For ggarrange function to arrange plots (does spacing a little bit better than {ggpubr})

source(here("scripts", "02_model", "00_model_setup.R"))

# Load model output
model_output <- readRDS(file.path(dir_tables, "hs_and_pna_incremental_protection.rds"))

#### Process revenue results ####

# Calculate country-level annual revenues
revenues <- calculate_revenues(model_output)

# Calculate total cumulative PNA revenue
revenues_tot <- revenues %>% 
  filter(year >= 0, country != "HS") %>% 
  group_by(scenario_id, PNA_R_target, nonPNA_R_target, trade, alpha,theta, expected_rcp, time_horizon) %>% 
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

#### Process biomass results ####

# PNA biomass at the end of the simulation
biomass_pna_end <- model_output %>% 
  filter(year == max(year),
         country != "HS") %>% 
  group_by(scenario_id, PNA_R_target, nonPNA_R_target, expected_rcp) %>%
  summarize(biomass = sum(Xi)) %>% 
  ungroup() %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

# PNA biomass under BAU
biomass_pna_bau <- biomass_pna_end %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(biomass_pna_bau = biomass)

# Change in PNA biomass relative to BAU
biomass_change <- biomass_pna_end %>% 
  left_join(dplyr::select(biomass_pna_bau, expected_rcp, biomass_pna_bau)) %>%
  mutate(biomass_change = biomass - biomass_pna_bau,
         biomass_change_perc = (biomass - biomass_pna_bau) / biomass_pna_bau)

#### Process harvest results ####

# PNA harvest at the end of the simulation
harvest_pna_end <- model_output %>% 
  filter(year == max(year),
         country != "HS") %>% 
  group_by(scenario_id, PNA_R_target, nonPNA_R_target, expected_rcp) %>%
  summarize(harvest = sum(Hi)) %>% 
  ungroup() %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

# PNA harvest under BAU
harvest_pna_bau <- harvest_pna_end %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(harvest_pna_bau = harvest)

# Change in PNA harvest relative to BAU
harvest_change <- harvest_pna_end %>% 
  left_join(dplyr::select(harvest_pna_bau, expected_rcp, harvest_pna_bau)) %>%
  mutate(harvest_change = harvest - harvest_pna_bau,
         harvest_change_perc = (harvest - harvest_pna_bau) / harvest_pna_bau)

#### Define plotting function ####

# Identify scenario ids that we want to highlight on the raster
highlight_scenarios <- model_output %>% 
  filter(
    (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_4.5, 0) | near(nonPNA_R_target/R_HS_4.5, 1))) | # Get PNA 30% and HS 0 and 100% for RCP 4.5, OR
      (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_8.5, 0) | near(nonPNA_R_target/R_HS_8.5, 1))) # Get PNA 30% and HS 0 and 100% for RCP 8.5
  ) %>% 
  distinct(scenario_id, expected_rcp, PNA_R_target, nonPNA_R_target) %>%
  print() %>% # Visual check that we indexed what we wanted
  pull(scenario_id)


# Practice plot for dialing in the aesthetics
ggplot(filter(biomass_change, expected_rcp == 4.5), aes(x = PNA_R_target, y = HS_R_target)) +
  geom_raster(aes(fill = biomass_change_perc)) + 
  geom_textcontour(aes(z = biomass_change_perc, 
                       label = after_stat(scales::percent(level, accuracy = 1))), # the amount of time it took to figure out how to add % symbols...
                   breaks = seq(0, 0.40, by = 0.05),
                   size = 3) +  
  geom_point(data = filter(biomass_change, expected_rcp == 4.5, scenario_id %in% highlight_scenarios),
             aes(x = PNA_R_target, y = HS_R_target, shape = as.factor(scenario_id)),
             fill = "black", size = 2, stroke = 0.5) +
  scale_shape_manual(values = c(22, 21), 
                     labels = c("PNA 30%, HS 0%", "PNA 30%, HS 100%")) +
  labs(x = "PNA protection (%)",
       y = "High seas protection (%)",
       fill = paste0("Change in PNA biomass\nrelative to BAU (%)"),
       shape = "MPA scenario") +
  scale_fill_gradient2(labels = scales::percent_format(accuracy = 1),
                       breaks = seq(0, 0.40, by = 0.05),
                      high = "#2C6AA5", mid = "#FFFFE0", low = "#8B1236") +  
  scale_x_continuous(expand = c(0,0),
                     labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(expand = c(0,0),
                     labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(clip = 'off') +
  theme(
    legend.key.spacing.y = unit(0.1, "pt"))

plot_raster <- function(variable, rcps) {
  # variable: string, one of "revenue", "biomass", "harvest"
  # rcps: numeric vector, one of 4.5, 8.5, or c(4.5, 8.5)
  
  # Define dataset for plotting
  data <- switch(
    variable,
    "revenue" = rev_change,
    "biomass" = biomass_change,
    "harvest" = harvest_change
  )
  
  # Filter data to RCP(s) of interest
  data <- filter(data, expected_rcp %in% rcps)
  
  # Define variable to map raster fill to
  var <- switch(
    variable,
    "revenue" = "disc_rev_change_perc",
    "biomass" = "biomass_change_perc",
    "harvest" = "harvest_change_perc"
  )
  
  # Define the legend label
  var_label <- switch(
    variable,
    "revenue" = "VDS revenue",
    "biomass" = "PNA biomass",
    "harvest" = "PNA harvest"
  )
  
  # Define the breaks for the raster fill and text contour
  fill_breaks <- switch(
    variable,
    "revenue" = seq(-0.15, 0.40, by = 0.1),
    "biomass" = seq(0, 0.40, by = 0.05),
    "harvest" = seq(0, 0.40, by = 0.05)
  )
  contour_breaks <- switch(
    variable,
    "revenue" = seq(-0.15, 0.40, by = 0.05),
    "biomass" = seq(0, 0.40, by = 0.05),
    "harvest" = seq(0, 0.40, by = 0.05)
  )
  
  p <- ggplot(data, aes(x = PNA_R_target, y = HS_R_target)) +
    # Raster layer
    geom_raster(aes(fill = get(var))) + 
    # Labeled contour lines
    geom_textcontour(aes(z = get(var), 
                         label = after_stat(scales::percent(level, accuracy = 1))), # the amount of time it took to figure out how to add % symbols...
                     breaks = contour_breaks,
                     size = 3) +  
    # Highlight scenarios of interest with points
    geom_point(data = filter(data, scenario_id %in% highlight_scenarios),
               aes(x = PNA_R_target, y = HS_R_target, shape = as.factor(scenario_id)),
               color = "black", fill = "black", size = 2, stroke = 0.5) +
    # geom_rect(data = filter(data, scenario_id %in% highlight_scenarios),
    #           aes(xmin = PNA_R_target, xmax = PNA_R_target,
    #               ymin = HS_R_target, ymax = HS_R_target),
    #           color = "red", fill = NA) +
    scale_shape_manual(values = c(22, 21), 
                       labels = c("PNA 30%, HS 0%", "PNA 30%, HS 100%")) +
    labs(x = "PNA protection (%)",
         y = "High seas protection (%)",
         fill = paste0("Change in ", var_label, "\nrelative to BAU (%)"),
         shape = "MPA scenario") +
    scale_fill_gradient2(labels = scales::percent_format(accuracy = 1),
                         breaks = fill_breaks,
                         high = "#2C6AA5", mid = "#FFFFE0", low = "#8B1236") +
    scale_x_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    scale_y_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(clip = 'off') +
    theme(legend.key.spacing.y = unit(0.1, "pt"))
  
  # Add facets for plots including both RCPs
  if(length(rcps) > 1) {
    p <- p + facet_wrap2(vars(expected_rcp), 
                         axes = "all",
                         labeller = labeller(expected_rcp = ~ paste("RCP", .x))) +
      theme(strip.text.x = element_text(margin = unit(rep(2, 4), "pt"),
                                        face = "bold")) # Add a little space around the facet label
  }
  
  # Add horizontal dashed line for the "break-even" point.
  if(variable == "revenue") {
    # identify the break even spot, where the absolute change in revenue is smallest (it may not be zero in the real data)
    no_loss <- data |> 
      filter(PNA_R_target == 0.3) |> 
      slice_min(abs(disc_rev_change_perc))
    # Add a horizontal line to the plot
    p <- p + 
      geom_hline(data = no_loss, aes(yintercept = HS_R_target),
                 linetype = "dashed")
  }
  
  return(p)
  
}

# Generate rasters for each RCP

vars <- c("revenue", "biomass", "harvest")

ras <- list(
  map(.x = vars,
      .f = ~plot_raster(variable = .x, rcps = 4.5)) %>% 
    set_names(vars), 
  map(.x = vars,
      .f = ~plot_raster(variable = .x, rcps = 8.5)) %>% 
    set_names(vars)
) %>% 
  set_names(c("4.5", "8.5"))

#### Arrange and save plots ####

# Biomass, revenue, and harvest - RCP 8.5

rasters_8.5 <- egg::ggarrange(plots = list(ras$`8.5`$harvest + labs(y = NULL, x = NULL) + guides(shape = "none"),
                                            ras$`8.5`$biomass + labs(x = NULL) + guides(shape = "none"),
                                            ras$`8.5`$revenue + labs(y = NULL) + guides(shape = guide_legend(position = "bottom", 
                                                                                                             ncol = 1))), 
                               ncol = 1, 
                               labels = c("a", "b", "c"))


walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = rasters_8.5,
             filename = paste0(file.path(dir_figures, "hs_and_pna_mpa_biomass_rev_harv_change_8.5"), .x), 
             height = 5.5, width = 3.42, scale = 1.25, bg = "white"))

# Biomass, revenue, and harvest - RCP 4.5 

rasters_4.5 <- egg::ggarrange(plots = list(ras$`4.5`$harvest + labs(y = NULL, x = NULL) + guides(shape = "none"),
                                            ras$`4.5`$biomass + labs(x = NULL) + guides(shape = "none"),
                                            ras$`4.5`$revenue + labs(y = NULL) + guides(shape = guide_legend(position = "bottom", 
                                                                                                             ncol = 1))), 
                               ncol = 1, 
                               labels = c("a", "b", "c"))


walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = rasters_4.5,
             filename = paste0(file.path(dir_figures, "hs_and_pna_mpa_biomass_rev_harv_change_4.5"), .x), 
             height = 5.5, width = 3.42, scale = 1.25, bg = "white"))


# Biomass, revenue, and harvest - both RCPs

rasters_4.5_8.5 <- egg::ggarrange(plots = list(ras$`4.5`$harvest + labs(title = "RCP 4.5", x = NULL, y = NULL) + theme(legend.position = "none") + guides(shape = "none"), 
                                                ras$`8.5`$harvest + labs(title = "RCP 8.5", x = NULL, y = NULL) + guides(shape = "none"),
                                                ras$`4.5`$biomass + labs(title = "", x = NULL) + theme(legend.position = "none") + guides(shape = "none"), 
                                                ras$`8.5`$biomass + labs(title = "", x = NULL, y = NULL) + guides(shape = "none"),
                                                # Shift one of the bottom x axes to be in the middle of the plot
                                                ras$`4.5`$revenue + labs(title = "", y = NULL) + theme(legend.position = "none", 
                                                                                                       axis.title.x = element_text(hjust=2)) + guides(shape = "none"), 
                                                ras$`8.5`$revenue + labs(title = "", y = NULL, x = NULL) + guides(shape = guide_legend(position = "bottom",
                                                                                                                                       ncol = 1))), 
                                   labels = letters[1:6])


walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = rasters_4.5_8.5,
             filename = paste0(file.path(dir_figures, "hs_and_pna_mpa_biomass_rev_harv_change_4.5_8.5"), .x), 
             height = 7.5, width = 7, bg = "white"))


#### Pull results numbers ####

# Read in proportions of mean biomass (2017-2022 RCP 4.5) in HS
prop_HS_biomass <- read_csv(file.path(dir_processed_data, "effort_area_biomass_proportions.csv")) %>% 
  filter(region == "HS", variable == "prop_biomass") %>% 
  pull(proportion)

# HS protection needed for the minimum positive change in PNA revenue (full offsetting of rev loss)
(min_hs_protect <- rev_change %>% 
    filter(PNA_R_target == 0.3) %>% 
    dplyr::select(PNA_R_target, nonPNA_R_target, HS_R_target, expected_rcp, disc_rev_change_perc) %>%
    mutate(abs_change = abs(disc_rev_change_perc)) %>% 
    filter(disc_rev_change_perc > 0) %>% 
    group_by(expected_rcp) %>% 
    slice_min(abs_change)
)

# Convert that to % of total area (approximately the stock assessment area)
min_hs_protect %>% 
  filter(expected_rcp == 4.5) %>%
  pull(HS_R_target) * prop_HS_biomass

# Potential PNA rev gain with a full HS closure and 30% PNA closure
rev_change %>% 
  filter(PNA_R_target == 0.3 & HS_R_target == 1) %>% 
  dplyr::select(PNA_R_target, nonPNA_R_target, HS_R_target, expected_rcp, disc_rev_change_perc)

# Potential PNA rev loss with a 30% PNA closure
rev_change %>% 
  filter(PNA_R_target == 0.3 & nonPNA_R_target == 0) %>% 
  dplyr::select(PNA_R_target, nonPNA_R_target, HS_R_target, expected_rcp, disc_rev_change_perc)

# HS protection needed for the minimum positive change in PNA biomass
biomass_change %>% 
  filter(PNA_R_target == 0.3) %>% 
  dplyr::select(PNA_R_target, nonPNA_R_target, HS_R_target, expected_rcp, biomass_change_perc) %>%
  mutate(abs_change = abs(biomass_change_perc)) %>% 
  filter(biomass_change_perc > 0) %>% 
  group_by(expected_rcp) %>% 
  slice_min(abs_change)

# Change in PNA biomass when HS is fully closed (and PNA protects 30%)
biomass_change %>% 
  filter(HS_R_target == 1, PNA_R_target == 0.3) %>% 
  dplyr::select(PNA_R_target, nonPNA_R_target, HS_R_target, expected_rcp, biomass_change_perc)

# Change in PNA harvest when HS is fully closed (and PNA protects 30%)
harvest_change %>% 
  filter(HS_R_target == 1, PNA_R_target == 0.3) %>% 
  dplyr::select(PNA_R_target, nonPNA_R_target, HS_R_target, expected_rcp, harvest_change_perc)

