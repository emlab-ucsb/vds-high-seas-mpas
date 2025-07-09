# Overview

This repository contains the data and code needed to reproduce the
analysis in "High seas fishing closures to reduce the opportunity costs
of 30x30" in prep for PNAS.

# Directory structure

```         
├── data
│   ├── processed
│   └── raw
├── figures
├── model-outputs
│   └── supporting-analyses
├── scripts
│   ├── 01_setup
│   ├── 02_model
│   ├── 03_figures
│   └── functions
```

-   `data/raw/`: Contains the raw data used in this analysis.
-   `data/processed/`: Contains the processed data used as input to the
    model.
-   `scripts/01_setup/`: Contains the code used to process the data for
    input to the model.
-   `scripts/02_model/`: Contains the code used to run the model. The
    script containing the main model results is
    `01_run_hs_closure_incremental_protection.R` and sensitivity
    analyses are found in `02_run_q_sensitivity.R` and
    `02_run_theta_sensitivity.R`.
-   `scripts/03_figures`: Contains the code used to generate the
    figures.
-   `functions/`: Contains model function scripts.
-   `model-outputs/`: Contains the model outputs for the main model run
    (`hs_and_pna_incremental_protection_20250627.csv`) and supporting
    analyses.
-   `figures/`: Contains the figures generated from the code.
