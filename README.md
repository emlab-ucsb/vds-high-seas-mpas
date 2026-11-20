# Overview

This repository contains the data and code needed to reproduce the
analysis in "High seas fishing closures to reduce the opportunity costs
of 30x30" in prep for PNAS.

**Contents**

-   [Directory structure](#directory-structure)
-   [Data sources](#data-sources)
-   [Reproducibility](#reproducibility)
    -   [R packages](#r-packages)
    -   [Running the analysis](#running-the-analysis)
    -   [Reproducing the processed data](#reproducing-the-processed-data)
    -   [Workflow diagram](#workflow-diagram)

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
-   `scripts/functions/`: Contains model function scripts.
-   `model-outputs/`: Contains the model outputs for the main model run
    (`hs_and_pna_incremental_protection.rds`) and supporting
    analyses.
-   `figures/`: Contains the figures generated from the code.

The workflow diagram at the end of this document shows the relationship between files and scripts.

# Data sources

The table below lists the raw data in `data/raw/` and their sources. All processed data derived from these sources and used as model inputs are provided in `data/processed/`.

| File | Dataset | Source |
|---|---|---|
| `World_EEZ_v11_20191118_gpkg/` | Maritime Boundaries Geodatabase, Exclusive Economic Zones (200 NM), version 11; used to define the PNA EEZs, the non-PNA patch, and the high seas | [Marine Regions][eez] |
| `mpatlas_export_geo_w_tables_2026-09-14.gdb/` | MPAtlas published summary export of MPA zone boundaries and attributes (downloaded 2026-09-14); used to define existing fully and highly protected MPAs | [MPAtlas][mpatlas] |
| `gfw_effort_by_ssvid/` | Apparent fishing effort by vessel (SSVID), gear, and 0.1° grid cell, 2017-2022; one CSV per year (`gfw_effort_ssvid_[year]_20230908.csv`), queried 2023-09-08 | [Global Fishing Watch][gfw] |
| `bell-et-al-2021-tuna-distributions/` | SEAPODYM projections of skipjack, yellowfin, and bigeye tuna biomass under historical, RCP 4.5, and RCP 8.5 scenarios | [Bell et al. (2021)][bell] |
| `oni_data.txt` | Oceanic Niño Index (ONI), monthly, 1950-2022; used to classify El Niño, La Niña, and neutral years | [NOAA PSL][oni] |
| `Catch_by_EEZ_for_web (2024-11-14).xlsx` | Annual tuna catch and effort by EEZ, gear, and flag | [WCPFC][wcpfc] |

**References**

-   Flanders Marine Institute (2019). Maritime Boundaries Geodatabase: Maritime Boundaries and Exclusive Economic Zones (200NM), version 11. Available online at <https://www.marineregions.org/>. <https://doi.org/10.14284/386>
-   Marine Conservation Institute (2026). MPAtlas. Glen Ellen, CA. <https://mpatlas.org> [Accessed 14/09/2026].
-   UNEP-WCMC and IUCN (2026). Protected Planet: The World Database on Protected Areas (WDPA) [via MPAtlas, 09-2026]. Cambridge, UK: UNEP-WCMC and IUCN. <https://www.protectedplanet.net>
-   Global Fishing Watch. Apparent fishing effort, queried from Global Fishing Watch research tables on Google BigQuery on 2023-09-08 (see `scripts/01_setup/03_get_effort_data.Rmd`). <https://globalfishingwatch.org>
-   Bell, J. D., et al. (2021). Pathways to sustaining tuna-dependent Pacific Island economies during climate change. *Nature Sustainability*, 4, 900-910. Data available at <https://osf.io/qa8w4/>
-   NOAA Physical Sciences Laboratory. Oceanic Niño Index (ONI). <https://psl.noaa.gov/data/correlation/oni.data>. See also <https://climatedataguide.ucar.edu/climate-data/nino-sst-indices-nino-12-3-34-4-oni-and-tni>
-   Western and Central Pacific Fisheries Commission (WCPFC). Public domain catch and effort data. <https://www.wcpfc.int/public-domain>

[eez]: https://doi.org/10.14284/386
[mpatlas]: https://mpatlas.org
[gfw]: https://globalfishingwatch.org
[bell]: https://osf.io/qa8w4/
[oni]: https://psl.noaa.gov/data/correlation/oni.data
[wcpfc]: https://www.wcpfc.int/public-domain

# Reproducibility

## R packages

The repository contains all the code and processed data required to replicate our findings (see [Reproducing the processed data](#reproducing-the-processed-data) for the raw data). It also includes [`renv`](https://rstudio.github.io/renv/articles/renv.html#getting-started) to
make sure you use the exact same package version we used. To reproduce our current environment,
use `renv::restore()`. This will use the metadata in our lockfile to install exactly the same version of every package.

## Running the analysis

The repository is equipped with a `Makefile` outlining the relationship between scripts, inputs, and outputs. Run the following from the repository root in your terminal:

| Command | What it runs |
|---|---|
| `make` or `make all` | The main analysis only: the main model (`01_run_hs_closure_incremental_protection.R`), Figs 1-3 (including the S7 and S8 variants written by the Fig 2 and Fig 3 scripts) |
| `make supplement` | The supplementary analyses only: the `q`, `θ`, and biomass-in-MPA sensitivity runs and Figs S1-S6 and S9 |
| `make with_supplement` | Both of the above |

The supplementary figures that depend on the main model output will build it first if it is missing. Note that the `q` sensitivity analysis runs 100 iterations and is the most time-consuming step.

## Reproducing the processed data

The data processing scripts in `scripts/01_setup/` are not run by `make`; processed inputs are expected to already be in `data/processed/`.

The Marine Regions EEZ geopackages, MPAtlas export, Global Fishing Watch effort data, and Bell et al. (2021) biomass projections are too large to track with git and are not included in this repository, but will be included in the forthcoming Zenodo repository. To rerun the processing scripts in `scripts/01_setup/`, download them from the sources listed in [Data sources](#data-sources) and place them in `data/raw/` using the file and folder names shown.

The one exception is the Global Fishing Watch effort data. The query in `scripts/01_setup/03_get_effort_data.Rmd` runs through our lab's Google Cloud billing account, so it can't be run outside our lab. However, we provide the processed Global Fishing Watch data (`data/processed/gfw_pna_vds_days_gear_2017_2022_scaled.csv`), along with all other processed data in `data/processed/`, so the model and figures can be reproduced without rerunning the setup scripts.

## Workflow diagram

Regenerating the DAG (`make dag`) requires [Graphviz](https://graphviz.org/) and Python 3.

**Note:** The diagram below predates the current `Makefile` and needs to be regenerated (`make dag`). It shows only the main analysis and does not yet include the supplementary analyses.

![](workflow.png)