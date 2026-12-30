# Run the whole analysis, in order, from the project root:
#   Rscript code/run_all.R
# Each step writes what later steps need to data/Rdata; figures go to output/

dir.create(here::here("output"), showWarnings = FALSE)

source(here::here("code/wrangling/diw_rawdata.R"))

docs <- c(
  "abundance/ABUN_TID_MOD_FIT.qmd",
  "abundance/ABUN_TID_MOD_RESULTS.qmd",
  "abundance/ABUN_TID_MOD_FIGS.qmd",
  "abundance/ABUN_TID_HABGEO_MOD.qmd",
  "species_rich/SR_OBS_TID_MOD_FIT.qmd",
  "species_rich/SR_OBS_TID_MOD_RESULTS.qmd",
  "species_rich/SR_OBS_TID_MOD_FIGS.qmd",
  "species_rich/SR_TID_HABGEO_MOD.qmd",
  "composition/composition_boral.qmd",
  "mapping/CS_ROV_preds_mapping.qmd"
)

for (doc in docs) {
  quarto::quarto_render(here::here("code", doc))
}

source(here::here("code/summarise_results.R"))
