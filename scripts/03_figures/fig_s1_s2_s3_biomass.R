#' ::::::::::::::::::::::::::::::::::::::::::
#' Script name: fig_s1_s2_s3_biomass.R
#' Author: Danielle Ferraro, emLab, UC Santa Barbara
#' Date: 2026-10-20
#' Purpose:
#'
#' Create supplementary figures summarizing tuna biomass
#' redistribution and carrying capacity scaling derived from
#' Bell et al. 2021 projections:
#' (1) maps and bar plots of skipjack biomass distribution across
#' PNA EEZs and the non-PNA patch in 2023, by RCP scenario
#' (2) a stacked bar plot of biomass distribution over time
#' (3) a line plot of carrying capacity (K) scalars over time
#' ::::::::::::::::::::::::::::::::::::::::::
#' Notes:
#'
#' Inputs: pna_skj_yft_bet_bell_biomass_projections.csv
#'         bell_biomass_k_scalar.csv
#'         extrapolated_bell_rasters_mt_updated_res_[species]_[rcp].tif
#'         pna_eezs_and_patch_10.gpkg
#' Outputs: skj_pna_distr_2023.png/.tiff
#'          skj_pna_distr_time_series.png/.tiff
#'          k_scalar_ts_plot.png/.tiff
#'
#' These data are produced by scripts/01_setup/11_calculate_biomass_redistribution.R
#' ::::::::::::::::::::::::::::::::::::::::::

# Load packages
library(here)
library(sf)
library(raster)
library(tidyverse)
library(ggpubr)

# Source setup script
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf::sf_use_s2(FALSE)

#### Load data ####
bell_proc_data_path <- file.path(
  dir_processed_data,
  "bell-biomass-rasters-processed"
)

# Load in rasters of Bell et al data - cleaned and extrapolated data
file_list <- list.files(bell_proc_data_path, pattern = "updated_res_")

# Rename the files as we read them in
for (file in file_list) {
  assign(
    paste0(
      str_split(
        gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file),
        "_"
      )[[1]][1],
      "_pna_biomass_",
      str_split(
        gsub("extrapolated_bell_rasters_mt_updated_res_|.tif", "", file),
        "_"
      )[[1]][2]
    ),
    raster::stack(file.path(bell_proc_data_path, file))
  )
}

# Read in the model patches and shift to match the rasters
pna_eezs_and_patch_10 <- st_read(file.path(
  dir_processed_data,
  "pna_eezs_and_patch_10.gpkg"
)) %>%
  st_shift_longitude()

# Load the biomass projections data (already processed)
pna_biomass_projections <- read_csv(file.path(
  dir_processed_data,
  "pna_skj_yft_bet_bell_biomass_projections.csv"
))

#### Make distribution figures ####

# Country palette
pal <- RColorBrewer::brewer.pal(10, "Set3")
pna_iso3 <- c("FSM", "NRU", "PLW", "KIR", "SLB", "TKL", "MHL", "PNG", "TUV")
names(pal) <- sort(c("HS", pna_iso3))

# Raster palette
zis_pal <- wesanderson::wes_palette("Zissou1", 100, type = "continuous")

# Map showing biomass layer from which we derive starting fvec
# and a matching proportional bar plot with prop biomass in
# each patch

starting_fvec_yr <- 2023

# Add small buffer to hide antimeridian in plot
pna_eezs_and_patch_10_for_plot <- st_buffer(pna_eezs_and_patch_10, 1e-3)

plot_raster_map <- function(raster_layer) {
  raster_layer[[paste0("X", starting_fvec_yr)]] %>%
    as.data.frame(xy = T) %>%
    rename(layer = 3) %>%
    drop_na() %>%
    ggplot() +
    geom_tile(aes(x = x, y = y, fill = layer), color = NA) +
    geom_sf(
      data = pna_eezs_and_patch_10_for_plot,
      fill = "transparent",
      color = "black"
    ) +
    scale_fill_gradientn(colors = zis_pal, na.value = 0) +
    labs(fill = "Biomass (MT)") +
    guides(fill = guide_colorbar(ticks.colour = "black")) +
    scale_x_continuous(breaks = seq(110, 220, by = 10), expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    labs(fill = "Biomass (MT)", x = "Longitude", y = "Latitude") +
    theme(
      panel.background = element_blank(),
      legend.position = "bottom",
      axis.line = element_blank(),
      axis.ticks = element_line(linewidth = 0.1),
      legend.key.width = unit(1, 'cm')
    ) # Widens the colorbar
}

plot_biomass_prop <- function(rcp_option) {
  pna_biomass_projections %>%
    filter(species == "skipjack", year == 2023, rcp == rcp_option) %>%
    arrange(iso_ter1) %>%
    mutate(x = 1) %>%
    ggplot(aes(
      x = x,
      y = biomass_mt,
      fill = fct_reorder(iso_ter1, biomass_mt)
    )) +
    geom_col(position = "stack") +
    geom_text(
      aes(x = x, label = scales::number(prop_biomass, accuracy = 0.01)),
      size = 2,
      position = position_stack(vjust = 0.5)
    ) +
    scale_fill_manual(
      values = pal,
      labels = c(
        "TKL" = "TKL",
        "NRU" = "NRU",
        "PLW" = "PLW",
        "TUV" = "TUV",
        "MHL" = "MHL",
        "SLB" = "SLB",
        "PNG" = "PNG",
        "FSM" = "FSM",
        "KIR" = "KIR",
        "HS" = "nonPNA"
      )
    ) +
    scale_y_continuous(expand = c(0, 0)) +
    labs(x = NULL, y = "Relative skipjack biomass", fill = NULL) +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.background = element_blank()
    )
}

raster_map_plots <- map(
  .x = c(skj_pna_biomass_4.5, skj_pna_biomass_8.5),
  .f = plot_raster_map
)

prop_biomass_plots <- map(.x = c("4.5", "8.5"), .f = plot_biomass_prop)

# Arrange the figures (not sure why this was such a headache)
maps <- ggpubr::ggarrange(
  raster_map_plots[[1]] +
    labs(title = "RCP 4.5") +
    theme(legend.position = "none"),
  raster_map_plots[[2]] +
    labs(title = "RCP 8.5") +
    theme(legend.position = "bottom"),
  ncol = 1,
  align = "h"
)

bars <- ggpubr::ggarrange(
  prop_biomass_plots[[1]],
  prop_biomass_plots[[2]],
  ncol = 1,
  common.legend = TRUE,
  legend = "right"
)

maps_and_bars <- ggpubr::ggarrange(maps, bars, nrow = 1, widths = c(1, 0.4))

# Save plot
# Having some issues in the outputs with visual artefacts in the raster layer
# Also the arrangement is not very beautiful...
walk(
  .x = c(".png", ".tiff"),
  ~ ggsave(
    file.path(dir_figures, paste0("skj_pna_distr_2023", .x)),
    bg = "white",
    height = 9,
    width = 7
  )
)

# Maps stacked on the left with one shared biomass colorbar below;
# one bar per RCP on the right with a single country legend
library(patchwork)

# Shared limits so both maps can share a single colorbar
biomass_lims <- range(
  unlist(lapply(raster_map_plots, \(p) range(p$data$layer, na.rm = TRUE)))
)

bars_both <- pna_biomass_projections |>
  filter(species == "skipjack", year == 2023) |>
  mutate(
    rcp = paste("RCP", rcp),
    # Shared order (mean across RCPs) keeps one legend for both bars;
    # the first level stacks on top, so the smallest ends up at the bottom
    iso_ter1 = fct_reorder(iso_ter1, prop_biomass, .fun = mean, .desc = TRUE)
  ) |>
  ggplot(aes(x = rcp, y = prop_biomass, fill = iso_ter1)) +
  geom_col(width = 0.6) +
  # Skip labels on slivers too thin to hold text
  geom_text(
    aes(
      label = ifelse(
        prop_biomass >= 0.01,
        scales::number(prop_biomass, accuracy = 0.01),
        ""
      )
    ),
    size = 2.5,
    position = position_stack(vjust = 0.5)
  ) +
  scale_fill_manual(values = pal, labels = c(HS = "nonPNA")) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(x = "RCP", y = "Proportion of skipjack biomass", fill = NULL) +
  theme(axis.text.x = element_text(size = 10))

map_fix <- function(p, ttl, tag) {
  p +
    labs(title = ttl, tag = tag) +
    scale_fill_gradientn(colors = zis_pal, limits = biomass_lims) +
    scale_x_continuous(breaks = seq(120, 210, by = 30), expand = c(0, 0))
}

maps_stack <- map_fix(raster_map_plots[[1]], "RCP 4.5", "a") /
  map_fix(raster_map_plots[[2]], "RCP 8.5", "b")

# Both legends collected side by side along the bottom
panels_all <- (maps_stack | bars_both + labs(tag = "c")) +
  plot_layout(widths = c(1, 0.45), guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    plot.title = element_text(face = "plain", hjust = 0.5),
    plot.tag = element_text(face = "bold.italic")
  )

walk(
  .x = c(".png", ".tiff"),
  ~ ggsave(
    file.path(dir_figures, paste0("skj_pna_distr_2023", .x)),
    panels_all,
    bg = "white",
    width = 7,
    height = 8
  )
)

# Stacked bar plot of change in distribution of biomass across patches over time,
# and line plot of carrying capacity scalars over time
projected_fvec_prop <- pna_biomass_projections %>%
  filter(species == "skipjack", !is.na(rcp)) %>%
  mutate(
    rcp = case_when(
      rcp == 4.5 ~ "RCP 4.5",
      rcp == 8.5 ~ "RCP 8.5",
      is.na(rcp) ~ "Historic"
    )
  ) %>%
  ggplot(aes(
    x = year,
    y = biomass_mt / 1e6,
    fill = fct_relevel(iso_ter1, "FSM", after = Inf)
  )) +
  geom_col(position = "fill") +
  scale_fill_manual(
    values = pal,
    breaks = c(
      "FSM",
      "HS",
      "KIR",
      "MHL",
      "NRU",
      "PLW",
      "PNG",
      "SLB",
      "TKL",
      "TUV"
    ),
    labels = c(
      "FSM",
      "nonPNA",
      "KIR",
      "MHL",
      "NRU",
      "PLW",
      "PNG",
      "SLB",
      "TKL",
      "TUV"
    )
  ) +
  scale_y_continuous(expand = c(0, 0)) +
  facet_wrap(~rcp, nrow = 1, scales = "free_x") +
  theme_classic() +
  labs(x = NULL, y = "Relative skipjack biomass", fill = NULL) +
  ggh4x::facetted_pos_scales(
    x = list(
      rcp == "Historic" ~ scale_x_continuous(
        breaks = seq(1980, 2010, 10),
        limits = c(1979, 2011)
      ),
      rcp == "RCP 8.5" ~ scale_x_continuous(
        breaks = seq(2010, 2050, 10),
        limits = c(2010, 2056)
      ),
      rcp == "RCP 4.5" ~ scale_x_continuous(
        breaks = seq(2010, 2050, 10),
        limits = c(2010, 2056)
      )
    )
  )

# Save plot
walk(
  .x = c(".png", ".tiff"),
  ~ ggsave(
    file.path(dir_figures, paste0("skj_pna_distr_time_series", .x)),
    bg = "white",
    height = 3,
    width = 6
  )
)

#### Make carrying capacity figures ####

# Load the K scalar data (already processed)
k_scalar_data <- read_csv(file.path(
  dir_processed_data,
  "bell_biomass_k_scalar.csv"
))

# Line graph: K scalars over time

rcp_colors <- viridis::viridis(4)[c(1, 3)]
names(rcp_colors) <- c(4.5, 8.5)

k_scalar_ts <- k_scalar_data %>%
  filter(species == "skipjack") %>%
  # Only plot projected data >2010 & only the years in our model
  filter(year <= 2053 & year >= 2011) %>%
  ggplot(aes(
    x = year,
    y = prop_biomass_change,
    fill = as.factor(rcp),
    color = as.factor(rcp)
  )) +
  geom_point(size = 2) +
  geom_line() +
  geom_hline(yintercept = 1, linetype = "dashed") +
  scale_y_continuous(n.breaks = 6) +
  scale_x_continuous(n.breaks = 10) +
  scale_fill_manual(values = rcp_colors) +
  scale_color_manual(values = rcp_colors) +
  labs(
    x = "Year",
    y = "Proportion change in skipjack biomass relative\nto RCP 4.5 conditions in 2023",
    color = "RCP",
    fill = "RCP"
  ) +
  theme_classic()

# Save plot
walk(
  .x = c(".png", ".tiff"),
  ~ ggsave(
    file.path(dir_figures, paste0("k_scalar_ts_plot", .x)),
    bg = "white",
    height = 4,
    width = 6
  )
)
