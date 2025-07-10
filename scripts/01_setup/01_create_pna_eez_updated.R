## ::::::::::::::::::::::::::::::::::::::::::
## Script name: create_pna_eez_updated.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2022-07-13
## Purpose:
## Create a geopackage of PNA EEZs and high seas pockets of interest
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## This script is not reproducible by simply sourcing this script -
## requires interactive editing of the polygons and high seas pockets.
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ###

# Load libraries
library(here)       # For safe file paths
library(janitor)    # For clean_names()
library(tidyverse)  # General data wrangling
library(sf)         # Spatial functions
library(raster)     # Raster functions
library(rmapshaper) # For ms_simplify() to simplify polygons
library(tmap)       # Raster viz
library(mapview)    # Interactive spatial viz
library(mapedit)    # For manual editing of spatial data
library(rnaturalearth)

# Source setup script
source(here("scripts", "directories.R"))

# Turn off spherical geometry to avoid invalid geometries
sf::sf_use_s2(FALSE) 

# ### Read in data ###
# 
# # Marine Regions EEZs
# eezs <- st_read(file.path(data_path, "marine-regions-eez-v11", "World_EEZ_v11_20191118_gpkg", "eez_v11.gpkg")) %>% 
#   clean_names()
# 
# # Tuna biomass rasters
# load(paste0(sys_path,"Shared drives/emlab-bpc/blue-prosperity-coalition/data/FSM/Bell-et-al-2021-tuna-distributions/rasterized_model_outputs/pacific/all_rasters.RData"))
# 
# ### Get PNA and neighboring EEZs ###
# 
# # PNA
# eezs_pna <- eezs %>% 
#   filter(iso_sov1 %in% pna_iso3 | iso_ter1 %in% pna_iso3) %>% # Tokelau is a NZ territory
#   ms_simplify(keep_shapes = T, sys = F) # Simplify geometries as in 01_create_pna_eez.R. Makes code run much faster
#   
# # Prep polygon of PNA EEZs & country EEZs just outside the PNA, excluding eastern part of Kiribati
# # Identified these by looking at a map - Howland and Baker Islands are part of the US Minor Outlying Islands
# 
# st_drop_geometry(eezs) %>%  
#   View()
# 
# eezs_pna_neighbors <- eezs %>% 
#   filter(iso_sov1 %in% 
#            c(pna_iso3, 
#              "FJI",  # Fiji
#              "VUT",  # Vanuatu
#              "IDN"   # Indonesia
#            ) |
#            iso_ter1 %in%
#            c(
#              "WLF",  # Wallis and Futuna
#              "TKL"   # Tokelau is a NZ territory
#            ) |
#            geoname == "Howland and Baker Islands Exclusive Economic Zone") %>% 
#   filter(geoname != "Kiribati Exclusive Economic Zone (Line Islands)") %>% 
#   ms_simplify(keep_shapes = T, sys = F) %>% # Simplify geometries as in 01_create_pna_eez.R. Makes code run much faster
#   nngeo::st_remove_holes() %>% # Remove holes (land areas) within EEZ borders
#   mutate(group = if_else(iso_sov1 %in% c("IDN", "PNG"), "a", "b")) %>% # Hacky way to remove PNG/Indo land which is shared between two EEZs
#   group_by(group) %>% 
#   summarise() %>% 
#   nngeo::st_remove_holes() %>% 
#   ungroup() %>% 
#   st_union() %>% # Union everything together, which only leaves holes that represent the High Seas pockets
#   st_shift_longitude() %>% # Shifting longitudes that cross the dateline. The seam looks tight, which is good. NOTE this creates invalid geometries, so we fix in the next line. 
#   st_make_valid() # shift_longitude and make_valid need to be the last steps
# 
# # Take a look
# mapview(eezs_pna_neighbors)
# 
# # Check for validity
# st_is_valid(eezs_pna_neighbors) # All good
# 
# # Check that EEZ CRS is same as the rasters' CRS
# st_crs(multi_model_mean_annual_rcp4.5_skj) == st_crs(eezs_pna_neighbors) # They are the same
# 
# # Draw a polygon within the shape we just made that encompasses the high seas pockets
# temp_shape <- mapview(eezs_pna_neighbors) %>%
#   mapedit::editMap("eezs_pna_neighbors")
# 
# mapview(temp_shape$all) # Look at all: the PNA EEZs and the drawn polygon
# 
# encompassing_polygon <- temp_shape$finished # Index only the polygon
# 
# # Take the difference between the encompassing polygon and the pna EEZs to extract the pockets
# high_seas_pockets <- st_difference(encompassing_polygon, eezs_pna_neighbors)
# mapview(high_seas_pockets) # Huzzah
# st_is_valid(high_seas_pockets)
# 
# high_seas_pockets$geoname <- "High seas pockets"
# high_seas_pockets$iso_ter1 <- "HS"
# high_seas_pockets$iso_sov1 <- "HS"
# high_seas_pockets$X_leaflet_id <- NULL
# high_seas_pockets$feature_type <- NULL
# 
# # Take a look at the EEZs and high seas pockets together
# eezs_pna %>% 
#   st_shift_longitude() %>% 
#   st_make_valid() %>% 
#   mapview() +
#   mapview(high_seas_pockets, col.regions = "yellow")
# 
# # tm_shape(high_seas_pockets) +
# #   tm_borders() +
# #   tm_shape((st_shift_longitude(eezs_pna))) +
# #   tm_borders()
# # Noting some interesting behavior here. If I run the commented code above, the plot is cut off at the dateline. If I switch the plot order of the two shapes (as below), it plots with shifted longitude as intended.
# 
# # Combine the high seas pockets with the PNA EEZs into an object
# eezs_pna_and_hs_pockets <- bind_rows(st_wrap_dateline(high_seas_pockets), # st_wrap_dateline() basically "undoes" st_shift_longitude() so it matches eezs_pna
#                                      select(eezs_pna, geometry = geom, geoname, iso_ter1, iso_sov1)) %>% 
#   group_by(iso_ter1, iso_sov1) %>% 
#   summarize(geometry = st_union(geometry)) %>% # Combine geometries from the same country
#   ungroup()
# 
# # Check for validity
# st_is_valid(eezs_pna_and_hs_pockets)
# 
# # Take a look
# mapview(eezs_pna_and_hs_pockets)
# mapview(st_shift_longitude(eezs_pna_and_hs_pockets))
# 
# # Make a  quick map, and compare the eez/hs areas
# plot(st_shift_longitude(eezs_pna_and_hs_pockets)[1])
# 
# eezs_pna_and_hs_pockets %>% 
#   mutate(area = st_area(geometry),
#          area_km2 = drop_units(area)/1e6) %>% 
#   ggplot(aes(x = iso_ter1, y = area_km2, fill = iso_ter1)) +
#   geom_col() +
#   labs(x = NULL,
#        y = "Area (sq. km)") +
#   scale_fill_manual(values = RColorBrewer::brewer.pal(name = "Set3", n = 10)) +
#   scale_y_continuous(expand = c(0,0)) +
#   theme_classic(base_size = 14) +
#   theme(legend.position = "none")
# 
# # Union polygons from the same country in the PNA EEZ, as we did with the PNA/HS combined
# eezs_pna <- eezs_pna %>% 
#   group_by(iso_ter1, iso_sov1) %>% 
#   summarize(geometry = st_union(geom)) %>% 
#   ungroup()
# 
# # Save the spatial files
# st_write(eezs_pna, file.path(project_path, "data", "processed", "pna_eezs_updated.gpkg"))
# st_write(eezs_pna_and_hs_pockets, file.path(project_path, "data", "processed", "pna_eezs_and_hs_pockets.gpkg"))
# 
# # Save the PNA EEZ as Mollweide 
# eezs_pna_mollweide <- st_transform(eezs_pna, crs = "ESRI:54009")
# st_write(eezs_pna_mollweide, file.path(project_path, "data", "processed", "pna_eezs_updated_moll.gpkg"))
# 
# # Save a plot of the map
# png(file.path(dir_figures, "pna_and_hs_pockets_map.png"), width = 10, height = 6, units = "in", res = 350)
# plot(pna_eezs_and_hs_pockets["iso_ter1"], main = NULL)
# dev.off()
# 

### September 2023: Redrawing patch 10 ###

# Read in the PNA EEZs created above
pna <- st_read(file.path(project_path, "data", "processed", "pna_eezs_updated.gpkg"), quiet = TRUE)

# Draw WCPFC skipjack assessment area
assessment_extent <- data.frame(x = c(120, -150, -150, 110, 110, 120),
                                y = c(50, 50, -20, -20, 20, 20)) %>% 
  st_as_sf(coords = c("x","y"), crs = 4326) %>% 
  summarise(geometry = st_combine(geometry)) %>%
  st_cast(to = "POLYGON")

# Get rest of assessment area outside of high seas (theoretical new patch 10)

# Get difference between assessment area and PNA regions
patch_10 <- st_difference(st_shift_longitude(assessment_extent), 
                          st_shift_longitude(nngeo::st_remove_holes(st_union(pna)))) %>% 
  mutate(iso_ter1 = "HS",
         iso_sov1 = "HS",
         geoname = "Non-PNA waters and High Seas",
         area_km2 = as.numeric(st_area(geometry))/1e-6) %>% 
  rename(geom = geometry)

# Plot to check
tm_shape(patch_10) +
  tm_polygons()

# Now, remove land from patch 10
# A bit of finagling to deal w/ dateline. Adapting answer from here: https://stackoverflow.com/questions/56146735/visual-bug-when-changing-robinson-projections-central-meridian-with-ggplot2

# Get data and transform to lon/lat 4326
world <- ne_countries(scale = "large", returnclass = "sf") %>%
  st_transform(4326) %>%
  st_make_valid()

# define a long & slim polygon that overlaps the meridian line & set its CRS to match
# that of world
polygon <- st_polygon(x = list(rbind(c(-0.0001, 90),
                                     c(0, 90),
                                     c(0, -90),
                                     c(-0.0001, -90),
                                     c(-0.0001, 90)))) %>%
  st_sfc() %>%
  st_set_crs(4326)

# modify world dataset to remove overlapping portions with world's polygons
world2 <- world %>% st_difference(polygon)

# Transform to CRS centered on 180
world_transformed <- st_transform(world2, 
                               crs = '+proj=longlat +lon_0=180 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs')

# Crop to patch 10
world_cropped <- st_crop(world_transformed, st_transform(patch_10, st_crs(world_transformed)))

# Get the intersection between that and patch 10, i.e., all land within patch 10
patch_10_land <- st_intersection(world_cropped, st_transform(patch_10, st_crs(world_transformed))) %>% 
  st_transform(st_crs(patch_10)) %>% 
  ms_dissolve() 

st_is_valid(patch_10_land)

# Transform back and plot to check (need to shift longitude to do so)
tm_shape(st_shift_longitude(patch_10_land)) +
  tm_polygons()

mapview(st_shift_longitude(patch_10_land)) +
  mapview(patch_10, col.regions = NA)

# Get difference between patch 10 land and patch 10 big polygon
# Couldn't get this to work!
# st_difference(patch_10, patch_10_land) %>% 
#   tm_shape() +
#   tm_polygons()

st_shift_longitude(patch_10) %>% 
  ms_erase(st_shift_longitude(patch_10_land)) %>% 
  tm_shape() +
  tm_polygons() # Sooooo close....the PNG border didn't quite line up with the PNG EEZ

# Manually fix the PNG EEZ
pna %>% 
  st_transform(st_crs(world_cropped)) %>% 
  filter(iso_ter1 == "PNG") %>% # Get just EEZ
  st_union(filter(world_cropped, iso_a3 == "PNG")) %>% # Combine with PNG land
  st_union() %>% 
  nngeo::st_remove_holes() %>% # remove holes so the polygon is land/EEZ combined
  ms_erase(filter(world_cropped, iso_a3 == "PNG")) %>% # Remove the PNG land
  mapview() # Check map

png_eez_and_land <- pna %>% 
  st_transform(st_crs(world_cropped)) %>% 
  filter(iso_ter1 == "PNG") %>% # Get just PNG EEZ
  bind_rows(world_cropped %>% 
              filter(iso_a3 == "PNG") %>% 
              rename(geom = geometry)) %>% # Combine with PNG land
  summarize(geom = st_union(geom)) %>% 
  nngeo::st_remove_holes() # remove holes so the polygon is land/EEZ combined

png_fixed <- png_eez_and_land %>% 
  ms_erase(filter(world_cropped, iso_a3 == "PNG")) %>% # Remove the PNG land
  rename(geom = geometry) %>% 
  mutate(iso_ter1 = "PNG") %>% 
  dplyr::select(-rmapshaperid)

pna_fixed <- png_fixed %>% 
  st_transform(st_crs(pna)) %>% 
  bind_rows(filter(pna, iso_ter1 != "PNG"))

mapview(st_shift_longitude(pna_fixed)) # Binding the two polygons seems to have worked

# Make new patch 10 with "fixed" PNA, copying code from above
# Get difference between assessment area and PNA regions
patch_10 <- st_difference(st_shift_longitude(assessment_extent), 
                          st_shift_longitude(nngeo::st_remove_holes(st_union(pna_fixed)))) %>% 
  mutate(iso_ter1 = "HS",
         iso_sov1 = "HS",
         geoname = "Non-PNA waters and High Seas",
         area_km2 = as.numeric(st_area(geometry))/1e-6) 

# Plot to check
tm_shape(patch_10) +
  tm_polygons()

# Try removing land again
patch_10_fixed <- st_shift_longitude(patch_10) %>% 
  ms_erase(st_shift_longitude(png_eez_and_land %>% st_transform(., crs = st_crs(patch_10)))) %>% 
  ms_erase(st_shift_longitude(patch_10_land)) %>% 
  rename(geom = geometry)

tm_shape(patch_10_fixed) +
  tm_polygons() 

# Combine that differenced area with the PNA EEZs
pna_eezs_and_patch_10_fixed <- bind_rows(st_shift_longitude(pna), 
                                   patch_10_fixed) %>% 
  group_by(iso_ter1, iso_sov1, geoname, area_km2) %>%
  summarize(geom = st_union(geom)) %>% # Combine geometries from the same country
  ungroup()

# Plot to check
tm_shape(pna_eezs_and_patch_10_fixed) +
  tm_polygons(col = "iso_ter1")

# # Check for validity & fix
st_is_valid(pna_eezs_and_patch_10_fixed)
pna_eezs_and_patch_10_fixed <- pna_eezs_and_patch_10_fixed %>% 
   st_make_valid()

tm_shape(pna_eezs_and_patch_10_fixed) +
  tm_polygons(col = "iso_ter1")

# Unshift longitude before saving
pna_eezs_and_patch_10_fixed <- st_wrap_dateline(pna_eezs_and_patch_10_fixed)

tm_shape(pna_eezs_and_patch_10_fixed) +
  tm_polygons(col = "iso_ter1")

# Save new spatial patches
st_write(pna_eezs_and_patch_10_fixed, 
         file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg"), 
         append = FALSE)

# Create new gpkg of HS in PNA area
sf::sf_use_s2(FALSE) 

eezs <- st_read(file.path(data_path, "marine-regions-eez-v11", "World_EEZ_v11_20191118_gpkg", "eez_v11.gpkg")) %>% 
  janitor::clean_names()

pna_eezs_and_patch_10 <- sf::st_read(file.path(dir_processed_data,
                                               "pna_eezs_and_patch_10.gpkg")) %>% 
  st_transform(crs = 4326)

pna_eezs_and_patch_10_left <- pna_eezs_and_patch_10 %>% 
  st_crop(xmin = -180, xmax = 0, ymin = -90, ymax = 90)

pna_eezs_and_patch_10_right <- pna_eezs_and_patch_10 %>% 
  st_crop(xmin = 0, xmax = 180, ymin = -90, ymax = 90)

eezs_nonPNA <- eezs %>% 
  st_make_valid() %>% 
  st_transform(crs = 4326)

eezs_nonPNA_left <- eezs_nonPNA %>% 
  st_crop(pna_eezs_and_patch_10_left)

eezs_nonPNA_right <- eezs_nonPNA %>% 
  st_crop(pna_eezs_and_patch_10_right)

hs_left <- st_difference(pna_eezs_and_patch_10_left %>% 
                           filter(iso_ter1 == "HS") %>% dplyr::select(geom), 
                         eezs_nonPNA_left %>% st_union())

hs_right <- st_difference(pna_eezs_and_patch_10_right %>% 
                            filter(iso_ter1 == "HS") %>% dplyr::select(geom), 
                          eezs_nonPNA_right %>% st_union())

hs <- bind_rows(hs_left, hs_right)

# Quick comparison of simplified vs not simplified geometry. We want to simplify
# since that's how the PNA EEZs and patch 10 geopackage was created, and it
# makes code run much faster.
hs_final <- hs %>% st_union()
hs_final_simplified <- hs %>% st_union() %>% ms_simplify()

fig1 <- tm_shape(st_shift_longitude(hs_final_simplified)) + 
  tm_polygons(fill = "steelblue1") +
  tm_title("Simplified")
fig2 <- tm_shape(st_shift_longitude(hs_final)) + 
  tm_polygons(fill = "darkorange1") +
  tm_title("Original (not simplified)")
fig3 <- tm_shape(st_shift_longitude(hs_final_simplified)) + 
  tm_polygons(fill = "steelblue1", fill_alpha = 0.3) +
  tm_shape(st_shift_longitude(hs_final)) + 
  tm_polygons(fill = "darkorange1", fill_alpha = 0.3) +
  tm_title("Original overlaid on simplified")
fig <- tmap_arrange(fig1,fig2,fig3,nrow=3)

tmap_save(fig, file.path(dir_figures, "hs_simplified_vs_not_simplified.png"), height = 12, width = 6)

# st_write(hs_final, 
#         file.path(project_path, "data", "processed", "high_seas.gpkg"), 
#         append = FALSE)

# Save the simplified version
st_write(hs_final_simplified,
        file.path(dir_processed_data, "high_seas_20250130.gpkg"),
        append = FALSE)
