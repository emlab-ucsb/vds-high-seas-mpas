## ---------------------------
## Script name: get_model_parameter_table.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2023-01-18
## Purpose:
## Download a new copy of the parameter table maintained on the emLab BPC Team Drive
## and save as a csv in this repository. 
## ---------------------------
## Notes:
## To use: source(here("scripts", "02_model", "00_get_model_parameter_table.R")) 
## The first time using {googlesheets4} to read in a file, you will be redirected
## to log in with your Google credentials on a browser 
## 
## This will OVERWRITE the existing model parameter table.
## ---------------------------

#### Setup ####

# Load packages
library(here)           # Safe file paths
library(googlesheets4)  # Importing files from Google Sheets
library(readr)          # For writing csvs

# Source setup script
source(here("scripts", "directories.R"))

#### Load table of parameters from emLab BPC Team Drive ####

param_table <- read_sheet("https://docs.google.com/spreadsheets/d/10ipGGFoctEFtNw0xY2bsJvhUMn6xTrqMuDiHx5VsuTA/edit#gid=476515724",
          sheet = "model_parameter_table",
          col_types = "cccdcccc") # Specify column types in reader shortcode, i.e., c = char, d = double

#### Save table locally ####

write_csv(param_table, here("scripts", "02_model", "model_parameter_table.csv"))
