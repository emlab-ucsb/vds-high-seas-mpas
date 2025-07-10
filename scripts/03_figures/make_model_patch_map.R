## ::::::::::::::::::::::::::::::::::::::::::
## Script name: make_model_patch_map.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-07-10
## Purpose:
## Create a map of the model patches in the bioeconomic model
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##   
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here)
library(sf)
library(tidyverse)

source(here("scripts", "directories.R"))

# Read in the PNA EEZs and patch 10 geopackage and shift so the polygons aren't wrapped at the dateline
patches <- st_read(file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg"))
patches_shifted <- st_shift_longitude(patches)

#### Make plot ####
patch_colors <-  RColorBrewer::brewer.pal(10, "Set3")

png(file.path(dir_figures, "pna_and_patch_10_map.png"), 
    width = 8, height = 4, units = "in", res = 350)

ggplot() +
  geom_sf(data = patches_shifted %>% 
            mutate(iso_ter1 = factor(iso_ter1, levels = c("FSM", "HS", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TKL", "TUV"), 
                                     labels = c("FSM", "nonPNA", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TKL", "TUV"))), 
          aes(fill = iso_ter1), color = "gray20") +
  scale_fill_manual(values = patch_colors) +
  labs(fill = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.border = element_blank())

dev.off()

