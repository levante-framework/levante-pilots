# add new datasets as groups to a calibration's selected scalar multigroup
# models, without refitting them (see CALIBRATION_PLAN.md, "Adding groups")
# usage: CALIB_STAGE=stage2a_added Rscript calibration/add_groups.R
#
# For each selected scalar multigroup model of base_stage, the datasets of
# data_stage that aren't in the model and have at least min_runs runs with
# responses to its items are added with levantemodels::add_groups_multigroup():
# their latent means and variances are estimated with every item parameter and
# every existing group's mean and variance fixed. Smaller datasets, and datasets
# matching the stage's exclude_groups (a regular expression), are left out, and
# are scored under the pooled prior of the model's groups.
#
# Writes, in calibration/<stage>/:
# - 02_scoring_outputs/: base_stage's registry with the extended models in place
#   of their base models, and its model selection and item parameters; added/
#   keeps each task's extended model as soon as it is fit, so a rerun after an
#   interruption fits only the remaining tasks (all gitignored; delete
#   02_scoring_outputs/ to start over)
# - added_groups.csv: each added group's runs, items, and mean and variance with
#   their standard errors
# - skipped_groups.csv: each dataset not added because it has too few runs
#   (by-language models have no groups and are copied unchanged)
# - manifest.yml

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})

source(here("calibration/stages.R"))
check_packages()
settings <- stage_settings()

# the added data must be processed with the base calibration's pipeline (the
# levantemodels of a stage's scoring prep, or else of its fetch)
stage_pipeline <- \(s) {
  manifest <- yaml::read_yaml(here("calibration", s, "manifest.yml"))
  manifest$scoring_prep_levantemodels %||% manifest$packages$levantemodels
}
if (!identical(stage_pipeline(settings$data_stage), stage_pipeline(settings$base_stage))) {
  stop(settings$data_stage, "'s data was processed with levantemodels ", stage_pipeline(settings$data_stage),
       ", not ", settings$base_stage, "'s ", stage_pipeline(settings$base_stage),
       ": rerun its scoring prep (CALIB_STAGE=", settings$data_stage, ")")
}

base_dir <- here("calibration", settings$base_stage, "02_scoring_outputs")
out_dir <- stage_path("02_scoring_outputs")
regdir <- file.path(out_dir, "model_registry")
# each task's extended model is saved here as soon as it is fit, and a rerun
# reuses it (delete 02_scoring_outputs/ to start over)
done_dir <- file.path(out_dir, "added")

# start from a copy of the base calibration's outputs
if (!dir.exists(regdir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(base_dir, "model_registry"), out_dir, recursive = TRUE)
  file.copy(file.path(base_dir, "mods_best.rds"), out_dir, overwrite = TRUE)
}
dir.create(done_dir, showWarnings = FALSE)

model_file <- \(task, model_set, subset, itemtype, nfact, invariance) {
  file.path(regdir, task, model_set, subset,
            paste0(paste(task, itemtype, nfact, invariance, sep = "_"), ".rds"))
}

# the base models are read from base_stage, since this stage's registry may
# already hold extended ones
selected <- read_rds(file.path(out_dir, "mods_best.rds")) |>
  select(task, model_set, subset, itemtype, nfact, invariance) |>
  filter(model_set != "by_language", invariance == "scalar") |>
  mutate(path = pmap_chr(list(task, model_set, subset, itemtype, nfact, invariance), model_file),
         mod_rec = map(path, \(p) read_rds(sub(regdir, file.path(base_dir, "model_registry"), p, fixed = TRUE))))

task_data <- read_rds(here("calibration", settings$data_stage, "01_fetched_data", "task_data_nested.rds"))

# runs per dataset with responses to a model's items
candidate_runs <- \(mod_rec, task) {
  model_items <- unique(str_remove(items(mod_rec), "-\\d+$"))
  task_data |>
    filter(item_task == task) |>
    unnest(data) |>
    filter(as.character(item_uid) %in% model_items, !is.na(correct)) |>
    summarise(n_runs = n_distinct(run_id), .by = dataset) |>
    mutate(in_model = dataset %in% mod_rec@group_names)
}

# extended model of a task, fit or read from done_dir; it replaces its base
# model in the registry
extend <- \(mod_rec, task, new_groups, path) {
  if (length(new_groups) == 0) return(mod_rec)
  done_file <- file.path(done_dir, paste0(task, ".rds"))
  if (file.exists(done_file)) {
    message(task, ": already added, reading ", done_file)
    ext_rec <- read_rds(done_file)
  } else {
    message(task, ": adding ", paste(new_groups, collapse = ", "))
    start <- Sys.time()
    ext_rec <- add_groups_multigroup(mod_rec, filter(task_data, dataset %in% new_groups),
                                     task = task, group = dataset, min_runs = settings$min_runs)
    write_rds(ext_rec, done_file, compress = "gz")
    message(task, ": done in ", round(as.numeric(difftime(Sys.time(), start, units = "secs"))), " s")
  }
  write_rds(ext_rec, path, compress = "gz")
  ext_rec
}

excluded <- \(dataset) {
  if (is.null(settings$exclude_groups)) rep(FALSE, length(dataset)) else str_detect(dataset, settings$exclude_groups)
}
results <- selected |>
  mutate(candidates = map2(mod_rec, task, candidate_runs),
         new_groups = map(candidates, \(c) c$dataset[!c$in_model & c$n_runs >= settings$min_runs &
                                                     !excluded(c$dataset)]),
         ext_rec = pmap(list(mod_rec, task, new_groups, path), extend))

# item parameters, with the extended models' in place of their base models'
key <- c("task", "model_set", "subset", "itemtype", "nfact", "invariance")
ext_coefs <- results |>
  filter(lengths(new_groups) > 0) |>
  mutate(coefs = map(ext_rec, mod_coefs)) |>
  select(all_of(key), coefs) |>
  unnest(coefs)
read_rds(file.path(base_dir, "all_coefs.rds")) |>
  anti_join(ext_coefs |> distinct(across(all_of(key))), by = key) |>
  bind_rows(ext_coefs) |>
  write_rds(file.path(out_dir, "all_coefs.rds"), compress = "gz")

added <- results |>
  select(task, ext_rec) |>
  mutate(added = map(ext_rec, \(r) r@fit$added_groups)) |>
  select(task, added) |>
  unnest(added)
write_csv(added, stage_path("added_groups.csv"))

skipped <- results |>
  select(task, candidates) |>
  unnest(candidates) |>
  filter(!in_model, n_runs < settings$min_runs | excluded(dataset)) |>
  transmute(task, dataset, n_runs,
            reason = if_else(excluded(dataset),
                             paste0("matches exclude_groups (", settings$exclude_groups %||% "", ")"),
                             paste0("fewer than ", settings$min_runs, " runs with model items"))) |>
  arrange(task, dataset)
write_csv(skipped, stage_path("skipped_groups.csv"))

update_manifest(
  stage = calib_stage(),
  date = as.character(Sys.Date()),
  git_sha = system("git rev-parse HEAD", intern = TRUE),
  packages = c("levantemodels", "levante", "mirt") |> set_names() |>
    map(\(p) packageDescription(p)$RemoteSha %||% packageDescription(p)$Version),
  base_stage = settings$base_stage,
  data_stage = settings$data_stage,
  min_runs = settings$min_runs,
  exclude_groups = settings$exclude_groups,
  added_groups = nrow(added))

message("added ", nrow(added), " task x dataset groups; wrote ", out_dir)
