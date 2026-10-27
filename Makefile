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

all: main_figures output dag 
dag: workflow.png
main_figures: $(FIGS)high_seas_map_with_stacked_bars.png $(FIGS)hs_and_pna_mpa_biomass_rev_harv_change_4.5.png $(FIGS)model_time_series_4.5.png

output: $(OUTPUT)hs_and_pna_incremental_protection.rds

## MODEL OUTPUT ################################################################
$(OUTPUT)hs_and_pna_incremental_protection.rds: $(MODEL)01_run_hs_closure_incremental_protection.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)
		
## FIGURES #####################################################################
# Figure 1
$(FIGS)high_seas_map_with_stacked_bars.png: $(FIGURES)fig_1_pna_high_seas_map.R scripts/directories.R
		cd $(<D); Rscript $(<F)

# Figure 2
$(FIGS)hs_and_pna_mpa_biomass_rev_harv_change_4.5.png: $(FIGURES)fig_2_fig_s7_model_rasters.R $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Figure 3
$(FIGS)model_time_series_4.5.png: $(FIGURES)fig_3_fig_s8_model_time_series.R $(OUTPUT)hs_and_pna_incremental_protection.rds $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# DAG
workflow.png: Makefile
		LANG=C make -pBnd | python3 _dag/make_p_to_json.py | python3 _dag/json_to_dot.py | dot -Tpng -Gdpi=300 -o workflow.png