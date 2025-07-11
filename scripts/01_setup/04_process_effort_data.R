## ::::::::::::::::::::::::::::::::::::::::::
## Script name: process_effort_data.R
## Author: Jason Flower, Echelle Burns, and Lennon Thomas, emLab, UC Santa Barbara
## Date: 2025-07-11
## Purpose:
## Calculate observed vessel-days in each PNA EEZ and the non-PNA area from 2017-2022
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Uses Global Fishing Watch apparent fishing effort. Use known TAE and PAE values to scale   
## the GFW effort data to the TAE, and use the same scaling factor for the non-PNA region.
##
## Also note that longline data is pulled in the query, but not used in the analysis.
##
## The raw GFW data processed in this script are too large to track with git, but the 
## processed data output are included in this repository at:
## data/processed/gfw_pna_vds_days_gear_2017_2022_scaled_20231016.csv
## ::::::::::::::::::::::::::::::::::::::::::

#### Setup ####

library(tidyverse)
library(raster)
library(tmap)
library(here)

source(here("scripts", "directories.R"))

#### Load data ####

# Import 2022 data
gfw_effort <- read_csv(file.path(dir_raw_data,"gfw_effort_by_ssvid", "gfw_effort_ssvid_2022_20230908.csv"))

#### Process data ####

# Map data for 2022

gfw_effort %>% 
  dplyr:: group_by(lat_bin_center, lon_bin_center) %>% 
  summarise(total_effort = sum(fishing_hours, na.rm = TRUE)) %>% 
  ungroup() %>% 
  mutate(lon_360 = case_when(lon_bin_center <= 0 ~ lon_bin_center+360, 
                             TRUE ~ as.numeric(lon_bin_center))) %>% 
  ggplot() +
  geom_tile(aes(x = lon_360, y = lat_bin_center, width = 0.1, height = 0.1, fill = total_effort)) +
  geom_sf(data = st_shift_longitude(borders_outside), fill = NA)

# Effort by gear for 2022

gfw_effort %>% 
  group_by(gear) %>% 
  summarise(total_effort = sum(fishing_hours, na.rm = TRUE)) %>% 
  ungroup() %>% 
  ggplot() +
  geom_col(aes(x = gear, y = total_effort)) +
  labs(x= "Gear type (GFW class)", y = "Apparent fishing effort (hours)")

# Check the spatial joining of EEZ data

# Copying in the same code to generate "borders_outside" from get_effort_data.Rmd

# borders <- st_read(file.path(project_path, "processed_data/pna_eezs_and_hs_pockets.gpkg"))
borders <- st_read(file.path(dir_processed_data, "pna_eezs_and_patch_10.gpkg")) 

#this gets some, but need parts that cross antimeridian
borders_outside1 <- borders %>% 
  filter(iso_ter1 != "HS" & geoname != "Tuvaluan Exclusive Economic Zone" & geoname != "Kiribati Exclusive Economic Zone (Gilbert Islands)") %>% 
  st_cast(to = "MULTILINESTRING") %>% 
  st_cast(to = "LINESTRING") %>% 
  #get lengths of each line
  mutate(line_length = st_length(.)) %>% 
  group_by(geoname, iso_ter1, iso_sov1) %>% 
  #keep the max length line
  slice_max(line_length, n = 1) %>% 
  st_cast(to = "POLYGON") %>% 
  dplyr::select(-line_length)

#get pieces of EEZ for Tuvalu and Kiribati that span antimeridian
borders_outside2 <- borders %>% 
  filter(geoname == "Tuvaluan Exclusive Economic Zone" | geoname == "Kiribati Exclusive Economic Zone (Gilbert Islands)") %>% 
  st_cast(to = "MULTILINESTRING") %>% 
  st_cast(to = "LINESTRING") %>% 
  #get lengths of each line
  mutate(line_length = st_length(.)) %>% 
  group_by(geoname, iso_ter1, iso_sov1) %>% 
  #keep the max length line
  slice_max(line_length, n = 2) %>% 
  ungroup() %>% 
  st_cast(to = "POLYGON") %>% 
  group_by(geoname, iso_ter1, iso_sov1) %>% 
  summarise(geom = st_union(geom)) %>% 
  ungroup()

#put everything together
borders_outside <- bind_rows(borders_outside1,
                             borders_outside2, 
                             borders %>% filter(iso_ter1 == "HS"))

plot(borders_outside["geoname"], key.pos = 4, pal = hcl.colors(n = nrow(borders), "Spectral"), key.width = lcm(12))

test <- gfw_effort %>%
  slice(1:1e5) %>% 
  st_as_sf(coords = c("lon_bin_center", "lat_bin_center"), crs = 4326) %>% 
  st_join(borders_outside) 

test %>%
  dplyr::mutate(lon_bin_center = sf::st_coordinates(.)[,1],
                lat_bin_center = sf::st_coordinates(.)[,2], 
                .before = 1) %>% 
  st_drop_geometry() %>%
  group_by(lat_bin_center, lon_bin_center, iso_sov1) %>% 
  summarise(total_effort = sum(fishing_hours, na.rm = TRUE)) %>% 
  ungroup() %>% 
  mutate(lon_360 = case_when(lon_bin_center <= 0 ~ lon_bin_center+360, 
                             TRUE ~ as.numeric(lon_bin_center))) %>% 
  ggplot() +
  geom_tile(aes(x = lon_360, y = lat_bin_center, width = 0.1, height = 0.1, fill = total_effort, color = iso_sov1)) +
  geom_sf(data = st_shift_longitude(borders_outside), fill = NA)

# Calculate vessel days for each PNA area

vds_days_table <- tibble()
yr<-c(2017:2022)
for (yr in 2017:2022) {
  #import data
  gfw_effort <- read_csv(file.path(dir_raw_data, "gfw_effort_by_ssvid", paste0("gfw_effort_ssvid_", yr, "_20230908.csv")))
  
  
  vds_days_table <- gfw_effort %>%
    st_as_sf(coords = c("lon_bin_center", "lat_bin_center"), crs = 4326) %>% 
    st_join(borders_outside) %>% 
    st_drop_geometry() %>% 
    # Correct length conversion factors for longline
    mutate(length_factor = case_when(grepl("purse_seine", gear) ~ length_factor,
                                     grepl("longline", gear) & length_m <= 40 ~ 0.8,
                                     grepl("longline", gear) & length_m > 40 ~ 1.6)) %>% 
    #get vessel days 
    group_by(date, year, ssvid, length_factor, gear, geoname, iso_ter1, iso_sov1) %>% 
    summarise(total_fishing_hours = sum(fishing_hours, na.rm = TRUE)) %>% 
    ungroup() %>% 
    #only vessels fishing more than 0.1 hour count as having a vessel day
    mutate(vessel_day = case_when(total_fishing_hours>=0.1 ~ 1,
                                  TRUE ~ 0),
           #VDS days are scaled by length_factor
           vds_day = vessel_day*length_factor) %>%
    ungroup() %>% 
    #now sum this for each PNA area
    group_by(year, gear, geoname, iso_ter1, iso_sov1) %>% 
    summarise(total_vessel_days = sum(vessel_day),
              total_vds_days = sum(vds_day)) %>% 
    ungroup() %>% 
    bind_rows(vds_days_table, .)
  
}

# Save the VDS days table

# this isn't used anymore because we scale it below
#write_csv(vds_days_table, file.path(dir_processed_data, "gfw_pna_vds_days_gear_2017_2022_20231016.csv"))

# VDS days by gear

# Almost all effort is by drifting longlines and tuna purse seines (as classified by GFW) but this is mostly driven by the 'NA' category

vds_days_table %>% 
  group_by(year, gear,geoname, iso_ter1, iso_sov1) %>% 
  summarise(total_vds_days = sum(total_vds_days)) %>% 
  ggplot() +
  geom_col(aes(x = year, y = total_vds_days, fill = gear)) +
  facet_wrap(~geoname)

# Observed VDS days by PNA area and year

vds_days_table %>% 
  group_by(year, geoname, iso_ter1, gear, iso_sov1) %>% 
  summarise(total_vds_days = sum(total_vds_days)) %>% 
  ungroup() %>% 
  ggplot() +
  geom_col(aes(x = year, y = total_vds_days, fill = gear)) +
  facet_wrap(~iso_ter1)

# Calculate effort relative to TAE ----------------------------------------

# Reclassify all gear types as either purse seine or drifting longline
purse_seine<-c("purse_seines","tuna_purse_seines","other_purse_seines")

vds_days_table<-vds_days_table%>%
  mutate(geartype= ifelse (gear %in% purse_seine,"purse_seine","longline"))

# Removing NAs bc they out of study area. 
#Will need this later for HS
summary_table<- vds_days_table %>%
  filter(!is.na(geoname)) %>% 
  group_by(year,iso_ter1,geartype,iso_sov1) %>% 
  summarise(total_vds_days = sum(total_vds_days))

#Take out high seas and calculate total observed effort by gear by country
total_days<-summary_table %>%
  filter(iso_ter1 != "HS") %>%
  group_by(year,iso_ter1,geartype) %>%
  summarise(observed_effort=sum(total_vds_days))

#calculate total obs. effort per year
total_effort<-total_days%>%
  #filter(geartype=="purse_seine") %>%
  filter(iso_ter1 != "HS") %>%
  group_by(year,geartype)%>%
  summarize(observed_total_effort=sum(observed_effort))

#add column of total effort to effort by country and relative effort
observed_effort<-total_days%>%
  left_join(total_effort, by=c("year","geartype"),copy=FALSE) 

observed_effort<-observed_effort %>%
  group_by(year,geartype) %>%
  mutate(relative_effort=observed_effort/observed_total_effort) %>%
  ungroup() 

#Double check these are all 1
observed_effort %>%
  group_by(year,geartype)%>%
  summarise(totals=sum(relative_effort)) %>% 
  ungroup()

# PS TAE from: https://www.pnatuna.com/sites/default/files/PA23%20Purse%20seine%20VDS%20TAE%20Decision%20for%202019-2021_0.pdf
# Still need to find LL TAEs
actual_TAE<-data.frame(year=c(2017,2018,2019,2020,2021,2022),purse_seine=c(45590,45005,45005,45033,45033,45033),longline=c(0,0,0,0,0,0)) %>% 
  pivot_longer("purse_seine":"longline", 
               names_to = "geartype", values_to = "TAE") %>% 
  mutate(option = "actual TAE")

# We have used TAE too though from https://www.pnatuna.com/sites/default/files/VDS-T_SC9%20WP.6a_PS%20TAE%20for%202021-2023%20Final_0.pdf for years 2017-2019
used_TAE <- data.frame(year=c(2017,2018,2019), geartype = "purse_seine", TAE=c(40990,39026,36947)) %>% 
  mutate(option = "used TAE")

# Update TAE to use the used TAE where we have it, but the total TAE if we don't
TAE <- map_df(.x = 1:nrow(actual_TAE), 
              .f = ~{if(actual_TAE$year[.x] %in% used_TAE$year & 
                        actual_TAE$geartype[.x] == "purse_seine") { 
                used_TAE %>% filter(year == actual_TAE$year[.x])
              } else { actual_TAE %>% filter(year == actual_TAE$year[.x] & geartype == actual_TAE$geartype[.x])}})

PAE_table<-observed_effort %>%
  left_join(TAE,by=c("year","geartype"),copy=FALSE) 

#calculating difference to use for HS
PAE_table<-PAE_table %>%
  mutate(scaled_effort=TAE*relative_effort, 
         difference= observed_effort-scaled_effort)

# check that this matches PNA TAEs
PAE_table %>%
  group_by(year,geartype) %>%
  summarise(tae_check=sum(scaled_effort)) %>% 
  ungroup()

# Guesstimated HS scaled effort

# average_effort_diff<-PAE_table %>%
#   group_by(year,geartype) %>%
#   summarise(difference=mean(difference)) %>% 
#   ungroup()

effort_diff <- PAE_table %>% 
  group_by(year, geartype) %>% 
  summarise(difference = sum(scaled_effort)/sum(observed_effort)) %>% 
  ungroup()

# get highseas values

hs_values<-summary_table%>%
  filter(iso_ter1=="HS") %>%
  group_by(year,geartype) %>%
  left_join(effort_diff,by=c("year","geartype")) %>% 
  ungroup()

hs_values<-hs_values %>%
  group_by(year, geartype) %>% 
  mutate(observed_effort=sum(total_vds_days),
         observed_total_effort=sum(observed_effort),
         relative_effort=NA,
         TAE=NA) %>% 
  ungroup()

hs_values<-hs_values %>%
  mutate(scaled_effort=observed_effort*difference)

all_effort_table<-bind_rows(PAE_table,hs_values) 
all_effort_table<-all_effort_table[,c("year", "iso_ter1", "geartype","scaled_effort")]

write.csv(all_effort_table, file.path(dir_processed_data, "gfw_pna_vds_days_gear_2017_2022_scaled_20231016.csv"), row.names = F)

