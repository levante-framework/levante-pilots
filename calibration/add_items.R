# add parameters for new items to a calibration's selected models, without
# refitting them (see CALIBRATION_PLAN.md, "Item parameters for the CAT")
# usage: CALIB_STAGE=stage2b_items Rscript calibration/add_items.R
#
# For each selected model of base_stage, the items of data_stage that the model
# lacks (in the model's language, for by-language models) are estimated with
# every existing item and group parameter fixed and the calibration's priors
# (irt_priors): levantemodels::add_items_multigroup() for scalar multigroup
# models, add_items_pooled() for by-language models. New items are
# parameterized as their model's items (Rasch, 2PL, or 2PL with slope classes).
# Runs outside the model's groups that answered a new item form new groups (one
# per dataset with at least min_runs such runs, the rest pooled), whose means
# and variances are estimated with the new items.
#
# Writes, in calibration/<stage>/:
# - 02_scoring_outputs/: base_stage's registry with the extended models in place
#   of their base models, its model selection, and the item parameters; added/
#   keeps each model's extended record as soon as it is fit, so a rerun fits
#   only the remaining models (gitignored; delete 02_scoring_outputs/ to start
#   over)
# - added_items.csv: each new item's parameters, difficulty and its SE, and
#   numbers of responses and runs
# - no_var_items.csv: new items whose responses all have one value (not
#   estimable)
# - added_groups.csv: the new groups of the multigroup models
# - manifest.yml

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

# the stage's levantemodels may be outside renv: see stages.R
suppressPackageStartupMessages(library(levantemodels))
source(here("calibration/stages.R"))
settings <- stage_settings()
check_packages()

# the data must be processed with the base calibration's pipeline (the
# levantemodels of a stage's scoring prep, or else of its fetch), or with one
# the stage declares equivalent
stage_pipeline <- \(s) {
  manifest <- yaml::read_yaml(here("calibration", s, "manifest.yml"))
  manifest$scoring_prep_levantemodels %||% manifest$packages$levantemodels
}
data_pipeline <- stage_pipeline(settings$data_stage)
if (!identical(data_pipeline, stage_pipeline(settings$base_stage)) &&
    !identical(data_pipeline, settings$same_pipeline)) {
  stop(settings$data_stage, "'s data was processed with levantemodels ", stage_pipeline(settings$data_stage),
       ", not ", settings$base_stage, "'s ", stage_pipeline(settings$base_stage))
}

base_dir <- here("calibration", settings$base_stage, "02_scoring_outputs")
out_dir <- stage_path("02_scoring_outputs")
regdir <- file.path(out_dir, "model_registry")
done_dir <- file.path(out_dir, "added")

# start from a copy of the base calibration's outputs
if (!dir.exists(regdir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(base_dir, "model_registry"), out_dir, recursive = TRUE)
  invisible(file.copy(file.path(base_dir, "mods_best.rds"), out_dir, overwrite = TRUE))
}
dir.create(done_dir, showWarnings = FALSE)

model_file <- \(reg, task, model_set, subset, itemtype, nfact, invariance) {
  file.path(reg, task, model_set, subset,
            paste0(paste(c(task, itemtype, nfact, if (invariance != "") invariance), collapse = "_"), ".rds"))
}

# the stage a calibration was fit in (A2's records lost the fit's slope classes,
# a bug fixed in levantemodels #50, so they're read from there)
fit_stage <- \(s) if (is.null(stages[[s]]$base_stage)) s else fit_stage(stages[[s]]$base_stage)

selected <- read_rds(file.path(out_dir, "mods_best.rds")) |>
  select(task, model_set, subset, itemtype, nfact, invariance) |>
  filter(model_set == "by_language" | invariance == "scalar") |>
  mutate(path = pmap_chr(list(task, model_set, subset, itemtype, nfact, invariance),
                         \(...) model_file(regdir, ...)),
         mod_rec = pmap(list(task, model_set, subset, itemtype, nfact, invariance),
                        \(...) read_rds(model_file(file.path(base_dir, "model_registry"), ...))))

task_data <- read_rds(here("calibration", settings$data_stage, "01_fetched_data", "task_data_nested.rds"))

# extended model, fit or read from done_dir; it replaces its base model in the
# registry
extend <- \(mod_rec, task, model_set, subset, itemtype, nfact, invariance, path) {
  done_file <- file.path(done_dir, paste0(task, "_", subset, ".rds"))
  if (file.exists(done_file)) {
    message(task, " ", subset, ": already done, reading ", done_file)
    return(read_rds(done_file))
  }
  message(task, " ", subset, ": adding items")
  start <- Sys.time()
  td <- task_data |> filter(item_task == task)
  ext_rec <- if (model_set == "by_language") {
    add_items_pooled(mod_rec, td, task = task, priors = irt_priors,
                     subset_var = "language", subset_val = subset)
  } else {
    if (task == "sds" && is.null(mod_rec@fit$slope_classes)) {
      fit_rec <- read_rds(model_file(here("calibration", fit_stage(settings$base_stage), "02_scoring_outputs",
                                          "model_registry"), task, model_set, subset, itemtype, nfact, invariance))
      mod_rec@fit$slope_classes <- fit_rec@fit$slope_classes
    }
    add_items_multigroup(mod_rec, td, task = task, group = dataset, priors = irt_priors,
                         min_runs = settings$min_runs,
                         slope_classes = if (task == "sds") sds_slope_classes)
  }
  write_rds(ext_rec, done_file, compress = "gz")
  write_rds(ext_rec, path, compress = "gz")
  message(task, " ", subset, ": done in ", round(as.numeric(difftime(Sys.time(), start, units = "secs"))), " s")
  ext_rec
}

results <- selected |>
  mutate(ext_rec = pmap(list(mod_rec, task, model_set, subset, itemtype, nfact, invariance, path),
                        extend))

# the new items, and the new groups (those the base model doesn't have)
fit_table <- \(name) {
  results |>
    mutate(tab = map2(ext_rec, mod_rec, \(e, m) {
      tab <- e@fit[[name]]
      if (is.null(tab) || nrow(tab) == 0) return(NULL)
      if (name == "added_groups") tab <- filter(tab, !group %in% (m@fit$added_groups$group %||% character()))
      tab
    })) |>
    select(task, model_set, subset, tab) |>
    unnest(tab)
}
added_items <- fit_table("added_items")
write_csv(added_items, stage_path("added_items.csv"))
write_csv(fit_table("no_var_items"), stage_path("no_var_items.csv"))
write_csv(fit_table("added_groups"), stage_path("added_groups.csv"))

# item parameters, with the extended models' in place of their base models'
key <- c("task", "model_set", "subset", "itemtype", "nfact", "invariance")
extended <- results |> filter(map2_lgl(ext_rec, mod_rec, \(e, m) !identical(e, m)))
ext_coefs <- extended |>
  mutate(coefs = map(ext_rec, mod_coefs)) |>
  select(all_of(key), coefs) |>
  unnest(coefs)
read_rds(file.path(base_dir, "all_coefs.rds")) |>
  anti_join(ext_coefs |> distinct(across(all_of(key))), by = key) |>
  bind_rows(ext_coefs) |>
  write_rds(file.path(out_dir, "all_coefs.rds"), compress = "gz")

update_manifest(
  stage = calib_stage(),
  date = as.character(Sys.Date()),
  git_sha = system("git rev-parse HEAD", intern = TRUE),
  packages = c("levantemodels", "levante", "mirt") |> set_names() |>
    map(\(p) packageDescription(p)$RemoteSha %||% packageDescription(p)$Version),
  base_stage = settings$base_stage,
  data_stage = settings$data_stage,
  min_runs = settings$min_runs,
  priors = irt_priors,
  added_items = nrow(added_items))

message("added ", nrow(added_items), " items to ", nrow(distinct(added_items, task, subset)), " models; wrote ", out_dir)
