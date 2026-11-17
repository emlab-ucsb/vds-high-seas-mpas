# SHORTCUTS (IN ALL CAPS)
# For content
FIGS=figures/

# For scripts
PROCESS=scripts/01_setup/
MODEL=scripts/02_model/
FIGURES=scripts/03_figures/

# For data
RAW_DATA=data/raw/
PROCESSED_DATA=data/processed/
OUTPUT=model-outputs/
SUPP_OUTPUT=model-outputs/supporting-analyses/

# `make` or `make all` runs the main model and main-text figures only.
# `make supplement` runs the sensitivity analyses and supplementary figures.
# `make with_supplement` runs both.
# `make dag` regenerates the workflow diagram (not part of `all`).
all: main_figures output
supplement: sensitivity_output supp_figures
with_supplement: all supplement
dag: workflow.png

.PHONY: all supplement with_supplement dag main_figures output sensitivity_output supp_figures
main_figures: $(FIGS)high_seas_map_with_stacked_bars.png $(FIGS)hs_and_pna_mpa_biomass_rev_harv_change_4.5.png $(FIGS)model_time_series_4.5.png

output: $(OUTPUT)hs_and_pna_incremental_protection.rds

# Supplementary targets (not part of `all`)
Q_SENS=$(SUPP_OUTPUT)q-sensitivity/hs_and_pna_incremental_protection_q_sens_q_iteration_100.rds
THETA_SENS=$(SUPP_OUTPUT)theta-sensitivity/hs_and_pna_incremental_protection_theta_sens.rds
BIOMASS_SENS=$(SUPP_OUTPUT)biomass-in-mpa-sensitivity/biomass_in_mpa_sens.rds

sensitivity_output: $(Q_SENS) $(THETA_SENS) $(BIOMASS_SENS)
supp_figures: $(FIGS)skj_pna_distr_2023.png $(FIGS)theta_sensitivity_rcp4.5.png $(FIGS)q_sensitivity_rcp4.5.png $(FIGS)abs_biomass_change_hs_closure.png $(FIGS)biomass_in_mpa_sensitivity_4.5.png

## MODEL OUTPUT ################################################################
$(OUTPUT)hs_and_pna_incremental_protection.rds: $(MODEL)01_run_hs_closure_incremental_protection.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)
		
## FIGURES #####################################################################
# Figure 1
$(FIGS)high_seas_map_with_stacked_bars.png: $(FIGURES)fig_1_pna_high_seas_map.R scripts/directories.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Figure 2
$(FIGS)hs_and_pna_mpa_biomass_rev_harv_change_4.5.png: $(FIGURES)fig_2_fig_s7_model_rasters.R $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Figure 3
$(FIGS)model_time_series_4.5.png: $(FIGURES)fig_3_fig_s8_model_time_series.R $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

## SUPPLEMENTARY MODEL OUTPUT ##################################################
# Q sensitivity writes 100 files; iteration 100 is used as the target
$(Q_SENS): $(MODEL)02_run_q_sensitivity.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

$(THETA_SENS): $(MODEL)02_run_theta_sensitivity.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

$(BIOMASS_SENS): $(MODEL)02_run_bookend_mpa_scenarios.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

## SUPPLEMENTARY FIGURES ########################################################
# Figs S1-S3 (also writes skj_pna_distr_time_series and k_scalar_ts_plot)
$(FIGS)skj_pna_distr_2023.png: $(FIGURES)fig_s1_s2_s3_biomass.R scripts/directories.R
		cd $(<D); Rscript $(<F)

# Fig S4
$(FIGS)theta_sensitivity_rcp4.5.png: $(FIGURES)fig_s4_theta_sensitivity.R $(THETA_SENS) $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Fig S5
$(FIGS)q_sensitivity_rcp4.5.png: $(FIGURES)fig_s5_q_sensitivity.R $(Q_SENS) $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Fig S6
$(FIGS)abs_biomass_change_hs_closure.png: $(FIGURES)fig_s6_biomass_change_rasters.R $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Fig S9
$(FIGS)biomass_in_mpa_sensitivity_4.5.png: $(FIGURES)fig_s9_biomass_in_mpa_sensitivity.R $(BIOMASS_SENS) $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# DAG
workflow.png: Makefile
		LANG=C make -pBnd | python3 _dag/make_p_to_json.py | python3 _dag/json_to_dot.py | dot -Tpng -Gdpi=300 -o workflow.png