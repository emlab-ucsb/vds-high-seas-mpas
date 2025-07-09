## ::::::::::::::::::::::::::::::::::::::::::
## Script name: directories.R
## Author: Danielle Ferraro, emLab, UC Santa Barbara
## Date: 2025-07-03
## Purpose:
## Define commonly used file paths for this repository
## ::::::::::::::::::::::::::::::::::::::::::
## Notes:
## Relies on the here package for safe construction of
## relative file paths.   
## ::::::::::::::::::::::::::::::::::::::::::

library(here)

### MODEL INPUTS AND PROCESSED DATA ###

# Path to this project's raw data folder 
dir_raw_data <- here("data", "raw")
# Path to this project's processed data folder
dir_processed_data <- here("data", "processed")

### MODEL OUTPUTS, TABLES, AND FIGURES ###

# Path to this project's results folder for output figures
dir_figures <- here("figures")
# Path to this project's results folder for output tables/R data files
dir_tables <- here("model-outputs")