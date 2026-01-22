# model-outputs

Files:

-   `hs_and_pna_incremental_protection.rds`: main analysis output; generated in `scripts/02_model/01_run_hs_closure_incremental_protection.R`
-   `supporting-analyses/`: supporting analyses outputs (currently untracked on git, but will be added)
    -   `q-sensitivity/hs_and_pna_incremental_protection_q_sens_q_iteration_*.csv`: catchability parameter (`q`) sensitivity analysis outputs; generated in `scripts/02_model/02_run_q_sensitivity.R`
    -   `theta-sensitivity/hs_and_pna_incremental_protection_theta_sens_20250627.csv`: tuna movement parameter (`θ`) sensitivity analysis output; generated in `scripts/02_model/02_run_theta_sensitivity.R`

Files and schema:

-   `hs_and_pna_incremental_protection.csv`: main analysis output
    -   `scenario`: chr, scenario name - *not relevant to analysis*
    -   `scenario_clean`: chr, clean scenario name - *not relevant to analysis*
    -   `alpha`: num, weight on historical fishing effort in the VDS allocation rule
    -   `theta`: num, species movement parameter, 0-1
    -   `trade`: logical, whether or not trading is allowed among PNA countries
    -   `expected_rcp`: num, dummy variable for selected RCP, one of 4.5 or 8.5, matches rcp column but has the RCP insead of NA in years\>1
    -   `time_horizon`: int, time horizon of the simulation
    -   `seed`: int, input seed for random sampling of historical biomass data, only used in simulations without climate change - *not relevant to analysis*
    -   `year`: int, year in simulation (years -5 to 0 are inputs, year 1 is the first modeled year)
    -   `rcp`: num, RCP for simulation, one of 4.5 or 8.5
    -   `country`: chr, model patch
    -   `Ea`: num, allocated effort
    -   `Ei`: num, observed effort
    -   `Hi`: num, harvest
    -   `Xi`: num, biomass
    -   `pi`: num, marginal profit (vessel-day price in PNA patches, fixed marginal profit for non-PNA patch [`nonPNA_L`])
    -   `R_total`: num, total (existing + new) proportion of patch biomass within MPAs
    -   `R_new`: num, new proportion of patch biomass within MPAs added in order to hit R target
    -   `p`: int, price of caught fish
    -   `model_run`: chr, one of "mpa_cc", "mpa_no_cc", "bau_cc", or "bau_no_cc" indicating the type of model run (either business-as-usual or MPA, combined with climate change or no climate change) - *not relevant to analysis*
    -   `scenario_id`: int, scenario identifier that links to unique combinations of PNA_R_target, nonPNA_R_target, and RCP
    -   `PNA_R_target`: num, target proportion of biomass in PNA patches protected within MPAs
    -   `nonPNA_R_target`: num, target proportion of biomass in non-PNA patch protected within MPAs
