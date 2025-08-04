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
main_figures: $(FIGURE)high_seas_map_with_stacked_bars.png $(FIGS)hs_and_pna_mpa_biomass_rev_harv_change_4.5.png $(FIGS)model_time_series_4.5.png

output: $(OUTPUT)hs_and_pna_incremental_protection.csv

## MODEL OUTPUT ################################################################
$(OUTPUT)hs_and_pna_incremental_protection.csv: $(MODEL)01_run_hs_closure_incremental_protection.R $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)
		
## FIGURES #####################################################################
# Figure 1
$(FIGURE)high_seas_map_with_stacked_bars.png: $(FIGURES)make_high_seas_map_fig.R scripts/directories.R
		cd $(<D); Rscript $(<F)

# Figure 2
$(FIGS)hs_and_pna_mpa_biomass_rev_harv_change_4.5.png: $(FIGURES)make_model_raster_fig.R $(OUTPUT)hs_and_pna_incremental_protection.csv $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# Figure 3
$(FIGS)model_time_series_4.5.png: $(FIGURES)make_model_time_series_fig.R $(OUTPUT)hs_and_pna_incremental_protection.csv $(MODEL)00_model_setup.R
		cd $(<D); Rscript $(<F)

# DAG
workflow.png: Makefile
		LANG=C make -pBnd | python3 _dag/make_p_to_json.py | python3 _dag/json_to_dot.py | dot -Tpng -Gdpi=300 -o workflow.png