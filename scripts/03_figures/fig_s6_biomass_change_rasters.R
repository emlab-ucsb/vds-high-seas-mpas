## ::::::::::::::::::::::::::::::::::::::::::
## Script name: fig_s6_biomass_change_rasters.R
## Author: Echelle Burns and Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-03-05
## Purpose:
## Create a new figure for the supplemental materials that shows the change in 
## total stock biomass (absolute and relative) when there are high seas MPAs
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##   
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here)
library(geomtextpath) # For geom_textcontour() function to label contour lines. Installation errors were resolved with: brew install harfbuzz fribidi
library(ggh4x)        # For facet_wrap2() function allowing x and y axes to all facets
library(egg)          # For ggarrange function to arrange plots (does spacing a little bit better than {ggpubr})

# Set directories, load libraries, read in model parameters
source(here("scripts", "02_model", "00_model_setup.R"))

# Load model output
existing_model_output <- "hs_and_pna_incremental_protection.rds"
model_output <- readRDS(file.path(dir_tables, existing_model_output))

# Stock biomass at the end of the simulation
biomass_end <- model_output %>% 
  filter(year == max(year)) %>% 
  group_by(scenario_id, PNA_R_target, nonPNA_R_target, expected_rcp) %>%
  summarize(biomass = sum(Xi)) %>% 
  ungroup() %>% 
  # Add a column with the HS R target (by RCP) so it's ready for plotting
  mutate(HS_R_target = if_else(expected_rcp == 4.5, 
                               nonPNA_R_target/R_HS_4.5, 
                               nonPNA_R_target/R_HS_8.5))

# Stock biomass under BAU
biomass_bau <- biomass_end %>% 
  filter(PNA_R_target == 0 & nonPNA_R_target == 0) %>% 
  rename(biomass_bau = biomass)

# Change in stock biomass relative to BAU
biomass_change <- biomass_end %>% 
  left_join(dplyr::select(biomass_bau, expected_rcp, biomass_bau)) %>%
  mutate(biomass_change = biomass - biomass_bau,
         biomass_change_perc = (biomass - biomass_bau) / biomass_bau)

#### Figures ####

# Identify scenario ids that we want to highlight on the raster
highlight_scenarios <- model_output %>% 
  filter(
    (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_4.5, 0) | near(nonPNA_R_target/R_HS_4.5, 1))) | # Get PNA 30% and HS 0 and 100% for RCP 4.5, OR
      (near(PNA_R_target, 0.3) & (near(nonPNA_R_target/R_HS_8.5, 0) | near(nonPNA_R_target/R_HS_8.5, 1))) # Get PNA 30% and HS 0 and 100% for RCP 8.5
  ) %>% 
  distinct(scenario_id, expected_rcp, PNA_R_target, nonPNA_R_target) %>%
  print() %>% # Visual check that we indexed what we wanted
  pull(scenario_id)

# Create a raster plot for the total biomass at year 30 under RCP 4.5
(biomass_total_raster_4.5 <- ggplot(filter(biomass_change, expected_rcp == 4.5), aes(x = PNA_R_target, y = HS_R_target)) +
    geom_raster(aes(fill = biomass)) +
    geom_textcontour(aes(z = biomass, 
                         label = after_stat(scales::comma(level))), 
                     size = 3) +  
    geom_point(data = filter(biomass_change, expected_rcp == 4.5, scenario_id %in% highlight_scenarios),
               aes(x = PNA_R_target, y = HS_R_target, shape = as.factor(scenario_id)), 
               color = "black", fill = "black", size = 2, stroke = 0.5) +
    labs(x = "PNA protection (%)",
         y = "High seas protection (%)",
         fill = "Stock biomass (mt)",
         shape = "MPA scenario") +
    scale_shape_manual(values = c(22, 21), 
                       labels = c("PNA 30%, HS 0%", "PNA 30%, HS 100%")) +
    scale_fill_viridis_c(option = "magma", direction = -1, begin = 0.2, end = 0.85, alpha = 0.9) +
    scale_x_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    scale_y_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(clip = 'off') +
    theme(axis.line = element_line(colour = "black"))
  )

# Create a raster plot for the *change* (mt) in total biomass at year 30 under RCP 4.5
(biomass_abs_change_raster_4.5 <- ggplot(filter(biomass_change, expected_rcp == 4.5), aes(x = PNA_R_target, y = HS_R_target)) +
    geom_raster(aes(fill = biomass_change)) +
    geom_textcontour(aes(z = biomass_change, 
                         label = after_stat(scales::comma(level))), 
                     size = 3) +  
    geom_point(data = filter(biomass_change, expected_rcp == 4.5, scenario_id %in% highlight_scenarios),
               aes(x = PNA_R_target, y = HS_R_target, shape = as.factor(scenario_id)), 
               color = "black", fill = "black", size = 2, stroke = 0.5) +
    labs(x = "PNA protection (%)",
         y = "High seas protection (%)",
         fill = "Difference in stock biomass\nrelative to BAU (mt)",
         shape = "MPA scenario") +
    scale_shape_manual(values = c(22, 21), 
                       labels = c("PNA 30%, HS 0%", "PNA 30%, HS 100%")) +
    scale_fill_viridis_c(option = "magma", direction = -1, begin = 0.2, end = 0.85, alpha = 0.9) +
    scale_x_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    scale_y_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(clip = 'off') +
    theme(axis.line = element_line(colour = "black"))
)

# Raster - RCP 4.5 only for relative change (%) in stock biomass
(biomass_rel_change_raster_4.5 <- ggplot(filter(biomass_change, expected_rcp == 4.5), aes(x = PNA_R_target, y = HS_R_target)) +
    geom_raster(aes(fill = biomass_change_perc)) +
    geom_textcontour(aes(z = biomass_change_perc, 
                         label = after_stat(scales::percent(level, accuracy = 1))), 
                     size = 3) +  
    geom_point(data = filter(biomass_change, expected_rcp == 4.5, scenario_id %in% highlight_scenarios),
               aes(x = PNA_R_target, y = HS_R_target, shape = as.factor(scenario_id)),
               color = "black", fill = "black", size = 2, stroke = 0.5) +
    labs(x = "PNA protection (%)",
         y = "High seas protection (%)",
         fill = "Change in stock biomass\nrelative to BAU (%)",
         shape = "MPA scenario") +
    scale_shape_manual(values = c(22, 21), 
                       labels = c("PNA 30%, HS 0%", "PNA 30%, HS 100%")) +
    scale_fill_gradient2(labels = scales::percent_format(accuracy = 1), 
                         breaks = seq(0, 0.40, by = 0.1),
                         high = "#2C6AA5", mid = "#FFFFE0", low = "#8B1236") +
    scale_x_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    scale_y_continuous(expand = c(0,0),
                       labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(clip = 'off') + 
    theme(axis.line = element_line(colour = "black")) 
)

# Adjust legends/labels and combine the plots
(combined_plot <- ggarrange(plots = list(biomass_abs_change_raster_4.5 + 
                                           labs(x = NULL, y = "\nHigh seas protection (%)") + 
                                           theme(axis.title.y = element_text(hjust = -4)) + # Move y label down so it's centered 
                                           guides(shape = "none"), 
                                         biomass_rel_change_raster_4.5 + 
                                           labs(y = NULL) + 
                                           guides(shape = guide_legend(position = "bottom", ncol = 1))),
                            labels = letters[1:2])
)

# Save
walk(.x = c(".png", ".tiff"),
     ~ggsave(plot = combined_plot,
             filename = paste0(file.path(dir_figures, "abs_biomass_change_hs_closure"), .x), 
             height = 3.75, width = 3.42, scale = 1.25, bg = "white"))

#### Pull values for paper ####

# Change in absolute and relative stock biomass when HS is fully closed (and PNA protects 30%)
biomass_change %>% 
  filter(HS_R_target == 1, PNA_R_target == 0.3) %>% 
  select(expected_rcp, PNA_R_target, nonPNA_R_target, HS_R_target, biomass_change, biomass_change_perc)
