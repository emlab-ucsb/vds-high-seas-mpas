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
    analyses are found in `02_run_q_sensitivity.R`,
    `02_run_theta_sensitivity.R`, and
    `02_run_bookend_mpa_scenarios.R`.
-   `scripts/03_figures`: Contains the code used to generate the
    figures.
-   `functions/`: Contains model function scripts.
-   `model-outputs/`: Contains the model outputs for the main model run
    (`hs_and_pna_incremental_protection.rds`) and supporting
    analyses.
-   `figures/`: Contains the figures generated from the code.

The workflow diagram at the end of this document shows the relationship between files and scripts.

# Reproducibility

## R packages

The repository contains all the data and code required to replicate our findings. It also includes [`renv`](https://rstudio.github.io/renv/articles/renv.html#getting-started) to
make sure you use the exact same package version we used. To reproduce our current environment,
use `renv::restore()`. This will use the metadata in our lockfile to install exactly the same version of every package.

## Running the code

The repository is equipped with a `Makefile` outlining the relationship between scripts, inputs, and outputs. Run the following from the repository root in your terminal:

| Command | What it runs |
|---|---|
| `make` or `make all` | The main analysis only: the main model (`01_run_hs_closure_incremental_protection.R`), Figs 1-3 (including the S7 and S8 variants written by the Fig 2 and Fig 3 scripts) |
| `make supplement` | The supplementary analyses only: the `q`, `θ`, and biomass-in-MPA sensitivity runs and Figs S1-S6 and S9 |
| `make with_supplement` | Both of the above |

The supplementary figures that depend on the main model output will build it first if it is missing. Note that the `q` sensitivity analysis runs 100 iterations and is the most time-consuming step.

The data processing scripts in `scripts/01_setup/` are not run by `make`; processed inputs are expected to already be in `data/processed/`.

## Workflow diagram

Regenerating the DAG (`make dag`) requires [Graphviz](https://graphviz.org/) and Python 3.

**Note:** The diagram below predates the current `Makefile` and needs to be regenerated (`make dag`). It shows only the main analysis and does not yet include the supplementary analyses.

![](workflow.png)