# stage 0: the released models R0 (production v2_4), set up as a calibration
# without a refit, so that metrics.R can score D0 and D1 with them
# usage: Rscript calibration/build_stage0.R, then
#   CALIB_STAGE=stage0 quarto render 02_score_data/02_extract_irt/04_extract_model_coefs.qmd
# needs calibration/cache/ (v2_4 registry and scoring table)

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})
source(here("calibration/stages.R"))

stage_dir <- here("calibration", "stage0")
out_dir <- file.path(stage_dir, "02_scoring_outputs")
dir.create(file.path(out_dir, "scores"), recursive = TRUE, showWarnings = FALSE)

# models from the v2_4 registry
if (!file.exists(file.path(out_dir, "model_registry"))) {
  file.symlink("../../cache/registry_v2_4", file.path(out_dir, "model_registry"))
}

# models production v2_4 uses for each of the four pilot datasets
pilots <- c("pilot_uniandes_co_bogota", "pilot_uniandes_co_rural",
            "pilot_mpieva_de_main", "pilot_western_ca_main")
model_file <- \(item_task, model_set, subset, itemtype, nfact, invariance) {
  file <- paste(c(item_task, itemtype, nfact, if (invariance != "") invariance), collapse = "_")
  file.path(out_dir, "model_registry", item_task, model_set, subset, paste0(file, ".rds"))
}
scoring <- cached("scoring_table_v2_4", fetch_scoring_table(version = "v2_4")) |>
  filter(dataset %in% pilots) |>
  mutate(invariance = replace_na(invariance, ""),
         path = pmap_chr(list(item_task, model_set, subset, itemtype, nfact, invariance), model_file))
# the table lists a pa de-DE model that the v2_4 registry doesn't have (DE has no pa data)
missing <- scoring |> filter(!file.exists(path))
if (nrow(missing)) message("not in registry: ", paste(missing$item_task, missing$subset, missing$dataset, collapse = "; "))
scoring <- scoring |> filter(file.exists(path))
mods_best <- scoring |>
  distinct(task = item_task, model_set, subset, itemtype, nfact, invariance) |>
  mutate(differs_from_v2_4 = FALSE)
write_rds(mods_best, file.path(out_dir, "mods_best.rds"))

yaml::write_yaml(list(stage = "stage0", date = as.character(Sys.Date()),
                      models = "levante_metadata_scoring:e97h:v2_4"),
                 file.path(stage_dir, "manifest.yml"))
