## ::::::::::::::::::::::::::::::::::::::::::
## Script name: calculate_biomass_redistribution.R
## Author: Danielle Ferraro & Echelle Burns, emLab, UC Santa Barbara
## Date: updated 2024-12-06
## Purpose:
## 
## Create
## (1) a data frame with biomass (mt) and proportion of 
## biomass in each PNA country and the non-PNA patch per year per RCP 
## scenario from Bell et al. 2021. We use this to obtain tuna biomass 
## redistribution vectors (fvec) for the model. 
## (2) a data frame of proportional changes in total biomass in the 
## model area relative to the first year. We use this to scale carrying 
## capacity (K) in each timestep of the model to reflect climate change.
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
##
## Inputs: extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
## Outputs: pna_skj_yft_bet_bell_biomass_projections_[date].csv
##          bell_biomass_k_scalar_[date].csv
##
## Biomass layers from Bell et al. 2021 were cleaned and extrapolated to
## the entire study area using idw extrapolation.
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

# Load packages
library(here)
library(sf)
library(raster)
library(tidyverse)
library(ggpubr)
#library(ggh4x) # for facetted_pos_scales

# Source setup script
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf::sf_use_s2(FALSE) 

#### Load data ####
bell_proc_data_path <- file.path(dir_processed_data, "bell-biomass-rasters-processed")

# Load in rasters of Bell et al data - cleaned and extrapolated data
file_list <- list.files(bell_proc_data_path,
                        pattern = "updated_res_")

# Rename the files as we read them in
for(file in file_list) { 
  assign(paste0(str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][1], "_pna_biomass_", 
                str_split(gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file), "_")[[1]][2]), 
         raster::stack(file.path(bell_proc_data_path, file)))
}

# Read in the model patches and shift to match the rasters
pna_eezs_and_patch_10 <- st_read(file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg")) %>% 
  st_shift_longitude()

#### Process biomass distribution data ####

rerun <- FALSE
existing_data <- "pnas_biomass_projections_20241206.csv"

if(rerun) {

# Get proportion of biomass in each PNA EEZ and nonPNA patch every year
# Define all combinations of rasters with the 10 patch polygons
inputs <- expand.grid(bounds = unique(pna_eezs_and_patch_10$iso_ter1),
                      rast = str_subset(ls(), "pna_biomass"), 
                      stringsAsFactors = FALSE)

# Function to sum biomass within a polygon
calc_biomass_in_polygon <- function(rast, bounds) {

  polygon <- filter(pna_eezs_and_patch_10, iso_ter1 == bounds)
  
  masked_rast <- get(rast) %>% 
    mask(polygon)
  
  sum_biomass <- cellStats(masked_rast, sum, na.rm = TRUE)
  
  output <- tibble(species = case_when(str_extract(rast, "skj|yft|bet") == "skj" ~ "skipjack",
                                       str_extract(rast, "skj|yft|bet") == "yft" ~ "yellowfin",
                                       str_extract(rast, "skj|yft|bet") == "bet" ~ "bigeye"),
                   rcp = as.numeric(str_extract(rast, "4.5|8.5|historical")), # "Historical" will covert to NA
                   year = as.numeric(str_remove(names(masked_rast), "X")),
                   iso_ter1 = bounds,
                   biomass_mt = as.numeric(sum_biomass))
  
  return(output)
}


# The following takes a while: ~30 minutes total
# To be consistent with the other calculations, I'm using the crop + mask functions instead of 
# exactextract (which is way faster). The exactextract doesn't work well with the calculate_mpa_percent
# bit of our processing because sometimes MPAs overlap

tictoc::tic()
pna_biomass_projections <- map2(.x = inputs$rast, 
                                .y = inputs$bounds, 
                                .f = calc_biomass_in_polygon) %>% 
  bind_rows() %>% 
  group_by(species, rcp, year) %>% 
  mutate(prop_biomass = biomass_mt/sum(biomass_mt)) %>% 
  ungroup()
tictoc::toc()

# Checking to make sure outputs seems right:
pna_biomass_projections %>% 
  filter(rcp == 4.5 & species == "skipjack" & year == 2022) %>%  # current conditions
  dplyr::select(biomass_mt) %>% 
  sum() # Original Bnow from 2022 stock assessment was 3,978,300 mt

# calculate ENSO
## Using the ONI Climate index (https://climatedataguide.ucar.edu/climate-data/nino-sst-indices-nino-12-3-34-4-oni-and-tni) 
## to pull out months that correspond to El Niño or La Niña events. The ONI uses a 
## 3-month running mean, and to be classified as a full-fledged El Niño or La Niña, 
## the anomalies must exceed +0.5C or -0.5C for at least five consecutive months.
## We use the ONI to categorize months as: 
## - El Niño (above average sea surface temperature): ONI > 0.5 for five consecutive months
## - La Niña (below average sea surface temperature): ONI < -0.5 for five consecutive months
##- Neutral (average sea surface temperature): all other months
## We then classify years as El Niño, La Niña, or neutral years based on the majority
## of monthly classifications

# ENSO data
enso <- read.delim(file.path(bpc_path, "data", "FSM", "oni_data.txt"), 
                   header = FALSE, skip = 1) %>% 
  slice( - c(74:nrow(.))) %>% 
  mutate(V1 = gsub(" ", "/t", str_squish(V1))) %>% 
  separate(V1, sep = "/t", 
           into = c("year", "jan", "feb", "mar", "apr", "may", "jun", 
                    "jul", "aug", "sep", "oct", "nov", "dec")) %>% 
  pivot_longer(jan:dec, names_to = "month", values_to = "oni") %>% 
  mutate(oni = as.numeric(oni)) %>% 
  filter(oni > -90) %>% # -99.90 seems to be the no data value
  mutate(enso = case_when(oni > 0.5 ~ "potential el nino", 
                          oni < -0.5 ~ "potential la nina", 
                          TRUE ~ "neutral"), 
         enso_ticks = 0, 
         enso_ticks = case_when(
           (enso == lag(enso, 1) & enso == lag(enso, 2) & enso == lag(enso, 3) & 
              enso == lag(enso, 4) & enso != "neutral") | # match 4 behind you
             (enso == lag(enso, 1) & enso == lead(enso, 1) & enso == lead(enso, 2) & 
                enso == lead(enso, 3) & enso != "neutral") | # match 1 behind you, 3 ahead of you
             (enso == lag(enso, 1) & enso == lag(enso, 2) & enso == lead(enso, 1) & 
                enso == lead(enso, 2) & enso != "neutral") | # match 2 behind you, 2 ahead of you
             (enso == lag(enso, 1) & enso == lag(enso, 2) & enso == lag(enso, 3) & 
                enso == lead(enso, 1) & enso != "neutral") | # match 3 behind you, 1 ahead of you
             (enso == lead(enso, 1) & enso == lead(enso, 2) & enso == lead(enso, 3) & 
                enso == lead(enso, 4) & enso != "neutral") | # match 4 ahead of you
             (enso == lead(enso, 1) & enso == lag(enso, 1) & enso == lag(enso, 2) & 
                enso == lag(enso, 3) & enso != "neutral") | # match 1 ahead of you, 3 behind you
             (enso == lead(enso, 1) & enso == lead(enso, 2) & enso == lag(enso, 1) & 
                enso == lag(enso, 2) & enso != "neutral") | # match 2 ahead of you, 2 behind you
             (enso == lead(enso, 1) & enso == lead(enso, 2) & enso == lead(enso, 3) & 
                enso == lag(enso, 1) & enso != "neutral") ~ 1, # match 3 ahead of you, 1 behind you
           TRUE ~ 0), 
         enso = ifelse(enso_ticks == 1, gsub("potential ", "", enso), "neutral")) %>% 
  dplyr::select(-enso_ticks) %>% 
  mutate(month_val = rep(1:12, length.out = nrow(.))) %>% 
  mutate(month_year = paste(month_val, year, sep = "|")) %>% 
  group_by(year, enso) %>% 
  summarise(perc_months = n()/12) %>% 
  ungroup() %>% 
  group_by(year) %>% 
  slice_max(., order_by = perc_months, n = 1, with_ties = F) %>% 
  ungroup() %>% 
  mutate(year = as.numeric(year))
  
# Add ENSO to dataset
pna_biomass_projections <- pna_biomass_projections %>% 
  left_join(., enso %>% 
              dplyr::select(year, enso))

# Visual checks
# pal <-  RColorBrewer::brewer.pal(10, "Set3")
# names(pal) <- sort(c("HS", pna_iso3))
# 
# # SKJ
# ggplot(filter(pna_biomass_projections, species == "skipjack"), 
#        aes(x = year, y = biomass_mt, color = iso_ter1)) +
#   geom_line(size = 0.75) +
#   scale_color_manual(values = pal) +
#   labs(x = "Year",
#        y = "Skipjack biomass (mt)",
#        color = "Patch") +
#   facet_wrap(~rcp, scales = "free_x") +
#   theme_bw(base_size = 14)
# 
# ggplot(filter(pna_biomass_projections, species == "skipjack"), aes(x = year, y = biomass_mt, fill = iso_ter1)) +
#   geom_col() +
#   scale_fill_manual(values = pal) +
#   labs(x = "Year",
#        y = "Skipjack biomass (mt)",
#        fill = "Patch") +
#   facet_wrap(~rcp, ncol = 1, scales = "free_x") +
#   theme_bw(base_size = 14)
# 
# ggplot(filter(pna_biomass_projections, species == "skipjack"), aes(x = year, y = prop_biomass, fill = iso_ter1)) +
#   geom_col() +
#   scale_fill_manual(values = pal) +
#   labs(x = "Year",
#        y = "Proportion of skipjack biomass",
#        fill = "Patch") +
#   facet_wrap(~rcp, scales = "free_x") +
#   theme_bw(base_size = 14)
# 
# ggplot(filter(pna_biomass_projections, species == "skipjack"), aes(x = fct_reorder(iso_ter1, prop_biomass, .desc = TRUE), y = prop_biomass, color = iso_ter1)) +
#   geom_boxplot() +
#   geom_hline(yintercept = 0.1, linetype = "dashed", color = "gray50") +
#   scale_color_manual(values = pal) +
#   labs(x = "Patch",
#        y = "Proportion of skipjack biomass",
#        color = "Patch") +
#   facet_wrap(~rcp, ncol = 1, scale = "free_x") +
#   theme_bw(base_size = 14)
# 
# filter(pna_biomass_projections, species == "skipjack") %>%
#   group_by(iso_ter1, rcp) %>%
#   summarize(min = min(prop_biomass),
#             q1 = quantile(prop_biomass, 0.25),
#             median = median(prop_biomass),
#             q3 = quantile(prop_biomass, 0.75),
#             max = max(prop_biomass)) %>%
#   ungroup() %>%
#   arrange(desc(median))

# Save the outputs
pna_biomass_projections <- pna_biomass_projections %>% 
  dplyr::select(year, rcp, iso_ter1, biomass_mt, prop_biomass, species, enso)

write_csv(pna_biomass_projections, 
          file.path(dir_processed_data, paste0("pna_skj_yft_bet_bell_biomass_projections_", str_remove_all(Sys.Date(), "-"), ".csv")))

} else {
  pna_biomass_projections <- read_csv(file.path(dir_processed_data, "pna_skj_yft_bet_bell_biomass_projections_20241206.csv"))
}

#### Make distribution figures ####

# Country palette
pal <-  RColorBrewer::brewer.pal(10, "Set3")
pna_iso3 <- c("FSM", "NRU", "PLW", "KIR", "SLB", "TKL", "MHL", "PNG", "TUV")
names(pal) <- sort(c("HS", pna_iso3))

# Raster palette
zis_pal <- wesanderson::wes_palette("Zissou1", 100, type = "continuous")

# Map showing biomass layer from which we derive starting fvec
# and a matching proportional bar plot with prop biomass in 
# each patch

starting_fvec_yr <- 2023

plot_raster_map <- function(raster_layer) {
  raster_layer[[paste0("X", starting_fvec_yr)]] %>% 
    as.data.frame(xy = T) %>% 
    rename(layer = 3) %>% 
    drop_na() %>% 
    ggplot() +
    geom_tile(aes(x = x, y = y, fill = layer), color = NA) +
    geom_sf(data = pna_eezs_and_patch_10, fill = "transparent", color = "black") +
    scale_fill_gradientn(colors = zis_pal, na.value = 0) +
    labs(fill = "Biomass (MT)") +
    guides(fill = guide_colorbar(ticks.colour = "black")) +
    scale_x_continuous(breaks = seq(110, 220, by = 10), 
                       expand = c(0,0)) +
    scale_y_continuous(expand = c(0,0)) +
    labs(fill = "Biomass (MT)",
         x = "Longitude",
         y = "Latitude") + 
    theme(panel.background = element_blank(),
          legend.position = "bottom",
          axis.line = element_blank(),
          axis.ticks = element_line(linewidth = 0.1),
          legend.key.width = unit(1, 'cm')) # Widens the colorbar
}

plot_biomass_prop <- function(rcp_option) {
  
  pna_biomass_projections %>% 
    filter(species == "skipjack", year == 2023, rcp == rcp_option) %>% 
    arrange(iso_ter1) %>% 
    mutate(x = 1) %>% 
    ggplot(aes(x = x, y = biomass_mt, fill = fct_reorder(iso_ter1, biomass_mt))) +
    geom_col(position = "stack") +
    geom_text(aes(x = x, label = scales::number(prop_biomass, accuracy = 0.01)), 
              size = 2, 
              position = position_stack(vjust = 0.5)) +
    scale_fill_manual(values = pal, 
                      labels = c("TKL" = "TKL", "NRU" = "NRU", "PLW" = "PLW", "TUV" = "TUV", "MHL" = "MHL", 
                                 "SLB" = "SLB", "PNG" = "PNG", "FSM" = "FSM", "KIR" = "KIR", "HS" = "nonPNA")) +
    scale_y_continuous(expand = c(0,0)) +
    labs(x = NULL,
         y = "Relative skipjack biomass",
         fill = NULL) +
    theme(axis.text = element_blank(),
          axis.ticks = element_blank(),
          panel.background = element_blank())
}

raster_map_plots <- map(.x = c(skj_pna_biomass_4.5, skj_pna_biomass_8.5), 
                        .f = plot_raster_map)

prop_biomass_plots <- map(.x = c("4.5", "8.5"),
                          .f = plot_biomass_prop)

# Arrange the figures (not sure why this was such a headache)
maps <- ggpubr::ggarrange(raster_map_plots[[1]] + labs(title = "RCP 4.5") + theme(legend.position = "none"),
                          raster_map_plots[[2]] + labs(title = "RCP 8.5") + theme(legend.position = "bottom"),
                          ncol = 1, align = "h")

bars <- ggpubr::ggarrange(prop_biomass_plots[[1]],
                          prop_biomass_plots[[2]],
                          ncol = 1,
                          common.legend = TRUE,
                          legend = "right")

maps_and_bars <- ggpubr::ggarrange(maps, bars, nrow = 1, widths = c(1, 0.4))

# Save plot
# Having some issues in the outputs with visual artefacts in the raster layer
# Also the arrangement is not very beautiful...
walk(.x = c(".png", ".tiff"),
     ~ggsave(file.path(dir_figures, paste0("skj_pna_distr_2023_", str_remove_all(Sys.Date(), "-"), .x)),
             bg = "white", height = 9, width = 7))

# Try another way
panel_a <- ggpubr::ggarrange(raster_map_plots[[1]] + labs(title = "RCP 4.5"), 
                             prop_biomass_plots[[1]] + labs(title = "") + theme(legend.position = "right"), 
                             labels = c("a", NA), nrow = 1, widths = c(1, 0.5),
                             font.label = list(face = "bold.italic")) # To match the fig in SI using egg::ggarrange()

panel_b <- ggpubr::ggarrange(raster_map_plots[[2]] + labs(title = "RCP 8.5"), 
                             prop_biomass_plots[[2]] + labs(title = "") + theme(legend.position = "right"), 
                             labels = c("b", NA), nrow = 1, widths = c(1, 0.5),
                             font.label = list(face = "bold.italic")) # To match the fig in SI using egg::ggarrange()

panels_all <- ggpubr::ggarrange(panel_a, panel_b, nrow = 2)

walk(.x = c(".png", ".tiff"),
    ~ggsave(file.path(dir_figures, paste0("skj_pna_distr_2023_", str_remove_all(Sys.Date(), "-"), .x)), 
            panels_all,
            bg = "white", width = 7, height = 9))

# Stacked bar plot of change in distribution of biomass across patches over time,
# and line plot of carrying capacity scalars over time
(projected_fvec_prop <- pna_biomass_projections %>% 
    filter(species == "skipjack", !is.na(rcp)) %>%
    mutate(rcp = case_when(rcp == 4.5 ~ "RCP 4.5",
                           rcp == 8.5 ~ "RCP 8.5",
                           is.na(rcp) ~ "Historic")) %>% 
    ggplot(aes(x = year, y = biomass_mt/1e6, fill = fct_relevel(iso_ter1, "FSM", after = Inf))) +
    geom_col(position = "fill") +
    scale_fill_manual(values = pal,
                      breaks = c("FSM", "HS", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TKL", "TUV"), 
                      labels = c("FSM", "nonPNA", "KIR", "MHL", "NRU", "PLW", "PNG", "SLB", "TKL", "TUV")) +
    scale_y_continuous(expand = c(0,0)) +
    facet_wrap(~rcp, nrow = 1, scales = "free_x") +
    theme_classic() +
    labs(x = NULL,
         y = "Relative skipjack biomass",
         fill = NULL) +
    ggh4x::facetted_pos_scales(x = list(rcp == "Historic" ~ scale_x_continuous(breaks = seq(1980, 2010, 10), limits = c(1979, 2011)), 
                                 rcp == "RCP 8.5" ~ scale_x_continuous(breaks = seq(2010, 2050, 10), limits = c(2010, 2056)), 
                                 rcp == "RCP 4.5" ~ scale_x_continuous(breaks = seq(2010, 2050, 10), limits = c(2010, 2056))))
)

# Save plot
walk(.x = c(".png", ".tiff"),
     ~ggsave(file.path(dir_figures, paste0("skj_pna_distr_time_series_", str_remove_all(Sys.Date(), "-"), .x)), 
       bg = "white", height = 3, width = 6))

#### Process carrying capacity scalar data ####

# Calculate proportional change in biomass each year 
# relative to start year (to scale carrying capacity with).
# The chosen start year is 2023, RCP 4.5

rerun <- FALSE
existing_data <- "bell_biomass_k_scalar_20241206.csv"

if(rerun) {

# Start year = 2023, RCP 4.5
projected_start_biomass <- pna_biomass_projections %>% 
  filter(dplyr::near(year, 2023),
         rcp == 4.5) %>%
  group_by(species) %>% 
  summarize(start_biomass_mt = sum(biomass_mt)) %>% 
  ungroup()

# Calculate projected scalars
projected <- pna_biomass_projections %>% 
  filter(year >= 2023) %>% # 2023 is the start year in the model 
  group_by(species, year, rcp) %>% 
  summarize(sum_biomass_mt = sum(biomass_mt)) %>% 
  ungroup() %>% 
  left_join(projected_start_biomass) %>% 
  mutate(prop_biomass_change = sum_biomass_mt/start_biomass_mt)

# Calculate historical scalars
historical <- pna_biomass_projections %>% 
  filter(year <= 2010) %>% # Hindcast data is 1980-2010 
  group_by(species, year) %>% 
  summarize(sum_biomass_mt = sum(biomass_mt)) %>% 
  ungroup() %>% 
  left_join(projected_start_biomass) %>% 
  mutate(prop_biomass_change = sum_biomass_mt/start_biomass_mt)

# Combine historical and projected
k_scalar_data <- bind_rows(historical, projected) %>%
  dplyr::select(species, year, rcp, everything()) %>%
  arrange(species, year)

# Save data
write_csv(k_scalar_data, 
          file.path(dir_processed_data, paste0("bell_biomass_k_scalar_", str_remove_all(Sys.Date(), "-"), ".csv")))
} else {
  k_scalar_data <- read_csv(file.path(dir_processed_data, "bell_biomass_k_scalar_20241206.csv"))

}

#### Make carrying capacity figures ####

# Line graph: K scalars over time

rcp_colors <- viridis::viridis(4)[c(1,3)]
names(rcp_colors) <- c(4.5, 8.5)

(k_scalar_ts <- k_scalar_data %>%
    filter(species == "skipjack") %>%
    filter(year <= 2053 & year >= 2011) %>% # Only plot projected data >2010 & only the years in our model 
    ggplot(aes(x = year, y = prop_biomass_change, fill = as.factor(rcp), color = as.factor(rcp))) +
    geom_point(size = 2) +
    geom_line() +
    geom_hline(yintercept = 1, linetype = "dashed") +
    scale_y_continuous(n.breaks = 6) +
    scale_x_continuous(n.breaks = 10) +
    scale_fill_manual(values = rcp_colors) +
    scale_color_manual(values = rcp_colors) +
    labs(x = "Year",
         y = "Proportion change in skipjack biomass relative\nto RCP 4.5 conditions in 2023",
         color = "RCP",
         fill = "RCP") +
    theme_classic()
)

# Save plot
walk(.x = c(".png", ".tiff"),
     ~ggsave(file.path(dir_figures, paste0("k_scalar_ts_plot_", str_remove_all(Sys.Date(), "-"), .x)), 
             bg = "white", height = 4, width = 6))
