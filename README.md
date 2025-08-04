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
    (`hs_and_pna_incremental_protection.csv`) and supporting
    analyses. These is not tracked with git due to their file size.
-   `figures/`: Contains the figures generated from the code.

The DAG below shows the relationship between files and scripts.

# Running the model
The model output files are too large to track on git, so they are included in the .gitignore file. To run the primary analysis and save the output to your local machine, run `scripts/02_model/01_run_hs_closure_incremental_protection.R` which will to generate `hs_and_pna_incremental_protection.csv` in the `model_outputs` folder. With that file generated, you can run the code in `scripts/03_figures` to build the figures in the manuscript.


# Reproducibility

## R packages

The repository contains all the data and code required to replicate our findings. It also includes [`renv`](https://rstudio.github.io/renv/articles/renv.html#getting-started) to
make sure you use the exact same package version we used. To reproduce our current environment,
use `renv::restore()`. This will use the metadata in our lockfile to install exactly the same version of every package.

## Running the code

The repository is equipped with a `makefile` outlining the relationship between scripts, inputs, and outputs. To rebuild our project from scratch, use the `make` command in your terminal.

![](workflow.png)