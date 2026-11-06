## ::::::::::::::::::::::::::::::::::::::::::
## Script name: fig_1_pna_high_seas_map.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-01-16
## Purpose:
## Make a map of the model area with high seas, PNA EEZs,
## and non-PNA area highlighted. Make stacked bar plot
## of the relative biomass,  purse seine effort, and area
## in each region. We'll use the 2017-2022 average for
## the effort and biomass layers.
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Purse seine effort came from Global Fishing Watch. It was
## not scaled since we only need relative values.
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(here) # For safe file paths
library(rmapshaper) # For ms_erase() function
library(tmap) # For map plotting
library(ggpattern) # For pattern fills with ggplot
library(shadowtext) # For geom_shadowtext() fxn giving a shadow around text labels
library(patchwork) # For arranging plots while preserving the map's aspect ratio

# Set directories, load libraries, read in model parameters
source(here("scripts", "02_model", "00_model_setup.R"))

sf::sf_use_s2(FALSE)

# Read in existing MPAs
existing_mpas <- st_read(file.path(
  dir_processed_data,
  "existing_mpas_in_model_area.gpkg"
)) %>%
  st_shift_longitude() %>%
  st_transform(crs = pna_crs) %>% # For the buffer later
  mutate(title = "Existing MPA")

# Read in HS polygon
hs <- st_read(file.path(dir_processed_data, "high_seas.gpkg")) %>%
  st_transform(crs = pna_crs) %>%
  mutate(iso_sov1 = "HS", iso_ter1 = "HS", geoname = "High seas")

# Remove the HS areas from the nonPNA polygon and rename to "nonPNA_EEZs"
# (There were some PNA slivers left over, so remove both HS *and* PNA from the nonPNA polygon)
nonPNA_noHS <- ms_erase(
  filter(pna_eezs_and_patch_10, iso_ter1 == "HS"),
  bind_rows(filter(pna_eezs_and_patch_10, iso_ter1 != "HS"), hs)
) %>%
  mutate(
    iso_sov1 = "nonPNA_EEZs",
    iso_ter1 = "nonPNA_EEZs",
    geoname = "Non-PNA EEZs"
  ) %>%
  rename(geom = geometry) # Rename so we can properly join it

# # Plot to check - looks good!
# tm_shape(nonPNA_noHS) +
#   tm_fill()

# Combine the HS polygon and the new nonPNA/no HS polygon with the PNA patches
# We'll use this for our calculations of relative biomass, rel. effort, and area below
patches_hs_nonPNA <- pna_eezs_and_patch_10 %>%
  filter(iso_ter1 != "HS") %>% # Remove original nonPNA patch first
  bind_rows(hs) %>%
  bind_rows(nonPNA_noHS)

# # Plot to check
# tm_shape(patches_hs_nonPNA) +
#   tm_fill("iso_ter1")

#### Generate proportion data or read in existing data ####

existing_data <- "effort_area_biomass_proportions.csv"
rerun <- FALSE

if (rerun) {
  # Define range of years to average over
  year_range <- 2017:2022

  #### Effort ####

  # Read in GFW data and process (borrowing code from 05_get_effort_data.Rmd)

  vds_days_table <- tibble()

  for (yr in year_range) {
    #import data
    gfw_effort <- read_csv(file.path(
      dir_raw_data,
      "gfw_effort_by_ssvid",
      paste0("gfw_effort_ssvid_", yr, "_20230908.csv")
    ))

    vds_days_table <- gfw_effort %>%
      st_as_sf(coords = c("lon_bin_center", "lat_bin_center"), crs = 4326) %>%
      st_transform(pna_crs) %>%
      st_join(patches_hs_nonPNA) %>%
      st_drop_geometry() %>%
      # Correct length conversion factors for longline
      mutate(
        length_factor = case_when(
          grepl("purse_seine", gear) ~ length_factor,
          grepl("longline", gear) & length_m <= 40 ~ 0.8,
          grepl("longline", gear) & length_m > 40 ~ 1.6
        )
      ) %>%
      #get vessel days
      group_by(
        date,
        year,
        ssvid,
        length_factor,
        gear,
        geoname,
        iso_ter1,
        iso_sov1
      ) %>%
      summarise(total_fishing_hours = sum(fishing_hours, na.rm = TRUE)) %>%
      ungroup() %>%
      #only vessels fishing more than 0.1 hour count as having a vessel day
      mutate(
        vessel_day = case_when(total_fishing_hours >= 0.1 ~ 1, TRUE ~ 0),
        #VDS days are scaled by length_factor
        vds_day = vessel_day * length_factor
      ) %>%
      ungroup() %>%
      #now sum this for each PNA area
      group_by(year, gear, geoname, iso_ter1, iso_sov1) %>%
      summarise(
        total_vessel_days = sum(vessel_day),
        total_vds_days = sum(vds_day)
      ) %>%
      ungroup() %>%
      bind_rows(vds_days_table, .)
  }

  # Get purse seine average and convert to proportion by region
  prop_effort <- vds_days_table %>%
    filter(grepl("purse_seine", gear)) %>%
    mutate(
      region = iso_ter1,
      region = if_else(iso_ter1 %in% pna_iso3, "PNA", region)
    ) %>%
    group_by(region) %>%
    summarize(mean_effort = mean(total_vessel_days)) %>%
    ungroup() %>%
    filter(!is.na(region)) %>% # NAs are from the westernmost part of the GFW data that's outside our model area (the query is a perfect rectangle)
    mutate(prop_effort = mean_effort / sum(mean_effort), .keep = "unused")

  #### Try again a different way w effort - we're not getting the same values as before

  # Read in the files a faster way
  effort_files <- map_chr(
    .x = year_range,
    ~ file.path(
      dir_raw_data,
      "gfw_effort_by_ssvid",
      paste0("gfw_effort_ssvid_", .x, "_20230908.csv")
    )
  )

  effort_data <- map(.x = effort_files, ~ vroom::vroom(.x)) %>%
    bind_rows() %>%
    filter(grepl("purse_seine", gear)) %>%
    group_by(lon_bin_center, lat_bin_center, year, date, ssvid) %>%
    summarise(total_fishing_hours = sum(fishing_hours, na.rm = TRUE)) %>%
    ungroup() %>%
    # From get_effort.Rmd: only vessels fishing more than 0.1 hour count as having a vessel day (renamed to fishing day)
    mutate(fishing_days = if_else(total_fishing_hours >= 0.1, 1, 0)) %>%
    group_by(lon_bin_center, lat_bin_center) %>%
    summarise(mean_fishing_days = mean(fishing_days, na.rm = TRUE)) %>%
    ungroup()

  # Rasterize
  effort_rast <- raster::rasterFromXYZ(effort_data, crs = 4326) %>%
    raster::projectRaster(crs = pna_crs)

  tm_shape(effort_rast) +
    tm_raster() +
    tm_shape(patches_hs_nonPNA) +
    tm_borders()

  # Use exact_extract to get the summed effort in each polygon
  library(exactextractr)
  exactextractr::exact_extract(
    effort_rast,
    patches_hs_nonPNA,
    fun = "sum",
    append_cols = "iso_ter1",
    force_df = TRUE
  ) %>%
    mutate(
      region = iso_ter1,
      region = if_else(iso_ter1 %in% pna_iso3, "PNA", region)
    ) %>%
    group_by(region) %>%
    summarise(sum_effort = sum(sum, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(prop_effort = sum_effort / sum(sum_effort), .keep = "unused")

  #### Area ####

  prop_area <- patches_hs_nonPNA %>%
    mutate(
      area = as.numeric(st_area(patches_hs_nonPNA)) / 1e6,
      region = iso_ter1,
      region = if_else(iso_ter1 %in% pna_iso3, "PNA", region)
    ) %>%
    group_by(region) %>%
    summarize(sum_area = sum(area)) %>%
    ungroup() %>%
    st_drop_geometry() %>%
    mutate(prop_area = sum_area / sum(sum_area)) %>%
    dplyr::select(-sum_area)

  #### Biomass ####

  # Borrowing code from create_biomass_polygons_HS.R to create a new value of R_HS_4.5
  # that is the average of the years we're interested in (2017-2022). We will also calculate
  # an R value for the proportion of biomass in the non-PNA EEZs (relative to the nonPNA patch)

  # Select years to take the average of
  years_selected <- paste0("X", year_range)

  # Load in bell et al data - cleaned and extrapolated PNA-wide raster layers
  # Just choose the skipjack, RCP 4.5 data
  for (file in list.files(
    file.path(dir_processed_data, "bell-biomass-rasters-processed"),
    pattern = "updated_res_skj_4.5"
  )) {
    if (grepl(".Rdata|historical|.csv", file)) {
      next
    }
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
        )[[1]][2],
        "_extrapolated_mt_updated_res"
      ),
      raster::stack(file.path(
        dir_processed_data,
        "bell-biomass-rasters-processed",
        file
      ))
    )
  }

  # Grab the average
  for (i in ls()[grepl("extrapolated_mt_updated_res$", ls())]) {
    update <- eval(as.name(i))[[years_selected]] %>%
      raster::calc(mean, na.rm = T)
    assign(i, update)
  }

  # Just take the polygons we need, and transform the CRS so it matches the biomass raster
  hs_nonPNA <- st_transform(
    patches_hs_nonPNA,
    crs = st_crs(skj_pna_biomass_4.5_extrapolated_mt_updated_res)
  ) %>%
    st_shift_longitude() %>%
    filter(iso_ter1 %in% c("HS", "nonPNA_EEZs"))

  #### Process data ####

  # Define all combinations of rasters with the polygons of interest(HS and nonPNA EEZs)
  inputs <- expand.grid(
    bounds = unique(hs_nonPNA$iso_ter1),
    rast = str_subset(ls(), "extrapolated"),
    stringsAsFactors = FALSE
  )

  # Function to sum biomass within a polygon
  calc_biomass_in_polygon <- function(rast, bounds, option = "sf") {
    bounds <- filter(hs_nonPNA, iso_ter1 == bounds)

    if (option == "sf") {
      masked_rast <- get(rast) %>%
        raster::mask(bounds)
    } else if (option == "raster") {
      bounds_rast <- raster::rasterize(bounds, get(rast))
      masked_rast <- get(rast) * bounds_rast
    }

    sum_biomass <- raster::cellStats(masked_rast, sum)

    return(sum_biomass)
  }

  # Apply function
  biomass_outputs <- inputs %>%
    mutate(biomass = pmap_dbl(list(rast, bounds), calc_biomass_in_polygon))

  # Get proportion of nonPNA biomass that's in the HS vs nonPNA EEZs
  R_values <- biomass_outputs %>%
    mutate(prop_biomass = biomass / sum(biomass))

  # Define vector of mean biomass in each patch
  fvec_mean <- read_csv(file.path(
    dir_processed_data,
    "pna_skj_yft_bet_bell_biomass_projections.csv"
  )) %>%
    filter(year %in% year_range, species == "skipjack", rcp == 4.5) %>%
    group_by(iso_ter1) %>%
    summarize(mean_biomass = mean(biomass_mt)) %>%
    ungroup() %>%
    mutate(
      prop_biomass = mean_biomass / sum(mean_biomass),
      .keep = "unused"
    ) %>%
    arrange(iso_ter1 == "HS") %>% # Relocate high seas to the end
    mutate(iso_ter1 = if_else(iso_ter1 == "HS", "nonPNA", iso_ter1)) %>%
    deframe()

  # Get relative biomass in each region by applying the Rs we just calculated
  prop_biomass <- data.frame(region = c("HS", "PNA", "nonPNA_EEZs")) %>%
    mutate(
      prop_biomass = case_when(
        region == "PNA" ~ sum(fvec_mean[names(fvec_mean) %in% pna_iso3]),
        region == "HS" ~ fvec_mean[names(fvec_mean) == "nonPNA"] *
          R_values$prop_biomass[R_values$bounds == "HS"],
        region == "nonPNA_EEZs" ~ fvec_mean[names(fvec_mean) == "nonPNA"] *
          R_values$prop_biomass[R_values$bounds == "nonPNA_EEZs"]
      )
    )

  #### Combine all measures ####

  prop_data <- prop_effort %>%
    left_join(prop_biomass, by = "region") %>%
    left_join(prop_area, by = "region") %>%
    pivot_longer(
      cols = starts_with("prop"),
      names_to = "variable",
      values_to = "proportion"
    )

  # Save
  write_csv(
    prop_data,
    file.path(
      dir_processed_data,
      paste0(
        "effort_area_biomass_proportions.csv"
      )
    )
  )
} else {
  prop_data <- read_csv(file.path(dir_processed_data, existing_data))
}

#### Make plot ####

# Draw WCPFC skipjack assessment area
assessment_extent <- data.frame(
  x = c(120, -150, -150, 110, 110, 120),
  y = c(50, 50, -20, -20, 20, 20)
) %>%
  st_as_sf(coords = c("x", "y"), crs = 4326) %>%
  summarise(geometry = st_combine(geometry)) %>%
  st_cast(to = "POLYGON") %>%
  st_shift_longitude()

# Add tiny buffer to get rid of antimeridian line,
# and define groups for legend
pna_eezs_and_patch_10_for_plot <- pna_eezs_and_patch_10 %>%
  mutate(group = ifelse(iso_ter1 == "HS", "nonPNA", "PNA")) %>%
  st_buffer(100)

hs_for_plot <- hs %>%
  st_buffer(100)

existing_mpas_for_plot <- existing_mpas %>%
  st_buffer(100) # metres; closes the ~90 m gap at the antimeridian

# Modified map code by Echelle
high_seas_map <- ggplot() +
  geom_sf(
    data = pna_eezs_and_patch_10_for_plot,
    mapping = aes(fill = group),
    lwd = 0.1,
    color = "black"
  ) +
  geom_sf(
    data = hs_for_plot,
    mapping = aes(fill = "High seas"),
    lwd = 0.1,
    color = "black"
  ) +
  geom_sf(
    data = existing_mpas_for_plot,
    fill = NA,
    color = "black",
    lwd = 0.1
  ) +
  geom_sf_pattern(
    data = existing_mpas_for_plot,
    pattern = "stripe",
    fill = NA,
    color = NA,
    mapping = aes(pattern_fill = title),
    pattern_spacing = 0.01,
    pattern_density = 0.2,
    pattern_size = 0.1
  ) +
  # Add a text label for each PNA EEZ
  geom_shadowtext(
    data = filter(
      st_centroid(pna_eezs_and_patch_10),
      iso_ter1 != "HS", # Remove non-PNA label
      str_detect(geoname, "Torres Strait Treaty", negate = TRUE)
    ), # Remove additional PNG label
    aes(label = iso_ter1, geometry = geom),
    stat = "sf_coordinates",
    size = 3,
    color = "black",
    bg.color = "white",
    bg.r = 0.15
  ) + # Adds a white "shadow" around the text
  # Add WCPFC assessment area outline
  geom_sf(
    data = assessment_extent,
    aes(color = "WCPFC skipjack assessment area"),
    fill = NA,
    lwd = 0.5,
    linetype = "dashed"
  ) +
  # Style the plot
  scale_pattern_fill_manual(
    name = NULL,
    values = c("Existing MPA" = "black"),
    guide = guide_legend(order = 2, nrow = 1)
  ) +
  scale_fill_manual(
    values = c(
      "nonPNA" = "#88a4be",
      "High seas" = "dodgerblue4",
      "PNA" = "lightyellow2"
    ),
    labels = c(
      "nonPNA" = "nonPNA EEZs",
      "High seas" = "High seas",
      "PNA" = "PNA EEZs"
    ),
    guide = guide_legend(order = 1, nrow = 1, byrow = TRUE)
  ) +
  scale_color_manual(
    name = NULL,
    values = c("WCPFC skipjack assessment area" = "darkorange1"),
    guide = guide_legend(order = 2, nrow = 1)
  ) +
  scale_x_continuous(
    breaks = seq(110, 220, by = 10),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.01, 0.01))) +
  labs(fill = NULL, color = NULL, x = "Longitude", y = "Latitude") +
  theme(
    legend.position = "bottom",
    #legend.box = "vertical",
    #legend.box.just = "left",
    #legend.spacing.y = unit(2, "pt"),      # remove vertical gap between rows
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 8),
    axis.line = element_blank(),
    axis.ticks = element_line(size = 0.1)
  ) # Add space around map

# Stacked bar plot
stacked_prop_plot <- ggplot(
  prop_data,
  aes(x = variable, y = proportion, fill = region)
) +
  geom_col() +
  scale_fill_manual(
    values = c(
      "nonPNA_EEZs" = "#88a4be",
      "HS" = "dodgerblue4",
      "PNA" = "lightyellow2"
    )
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = c(0, 0)
  ) +
  scale_x_discrete(
    labels = c(
      "prop_biomass" = "Skipjack biomass\n(mt)",
      "prop_effort" = "Purse seine effort\n(days)",
      "prop_area" = "Area\n(sq. km)"
    )
  ) +
  labs(x = NULL, y = "Relative percentage") +
  theme(legend.position = "none")

# Pull out the map legend so it can be centered below both panels
# (startR::ggtheme_plot() left-justifies legends, so override that here)
map_legend <- ggpubr::get_legend(
  high_seas_map +
    theme(legend.justification = "center", legend.margin = margin(b = 5.5))
)
legend_height <- grid::convertHeight(
  sum(map_legend$heights),
  "in",
  valueOnly = TRUE
)

# Arrange the plots side by side -
# patchwork doesn't distort the map
panels <- (high_seas_map + theme(legend.position = "none")) +
  stacked_prop_plot +
  plot_layout(widths = c(1, 0.7)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold.italic")) # To match the fig in SI using egg::ggarrange()

# Stack the legend below the panels in its own row, sized to fit the legend exactly
# Remove the outer margins, since the panels already have their own
combined_fig <- wrap_elements(full = panels) /
  map_legend +
  plot_layout(heights = unit(c(1, legend_height), c("null", "in"))) &
  theme(plot.margin = margin(0))

walk(
  .x = c(".png", ".tiff"),
  ~ ggsave(
    paste0(
      file.path(dir_figures, "high_seas_map_with_stacked_bars"),
      .x
    ),
    combined_fig,
    # 7 in is the max width for PNAS, 3.29 height keeps the 8/4.5 ratio
    bg = "white",
    width = 7,
    height = 3.29,
    units = "in",
    scale = 1.25
  )
)
