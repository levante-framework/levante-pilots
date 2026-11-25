# put a calibration's selected models on an earlier calibration's scale
# (see CALIBRATION_PLAN.md, "Scale linking")
# usage: Rscript 03_summaries/calibration/linking.R
#        CALIB_STAGE=stage1b_linked Rscript calibration/link_scale.R
#        Rscript 03_summaries/calibration/metrics.R stage1b_linked
#
# Each calibration fixes its reference group's mean (Leipzig's, or each
# language's for by-language models) at 0, so its origin moves with the
# reference sample. This carries base_stage's selected models onto link_to's
# scale, theta_old = A * theta_new + B, with the screened Stocking-Lord
# constants from linking.R (linking.csv). Each linked model has a1 / A, d - a1 *
# B / A, group means A * mean + B and variances A^2 * var, so it gives the same
# likelihood and its scores are A * score + B, up to the scoring grid's numerical
# error.
#
# Models are linked only where link_to has a model of the same item type for
# the same task and subset. The others keep base_stage's scale and are listed
# in unlinked.csv.
#
# Writes, in calibration/<stage>/:
# - 02_scoring_outputs/: base_stage's registry with the linked models in place,
#   and its model selection (with selection_overrides) and item parameters
# - link_constants.csv: the constants applied
# - unlinked.csv
# - manifest.yml

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})

source(here("calibration/stages.R"))
check_packages()
settings <- stage_settings()

base_dir <- here("calibration", settings$base_stage, "02_scoring_outputs")
out_dir <- stage_path("02_scoring_outputs")
regdir <- file.path(out_dir, "model_registry")
unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE)
file.copy(file.path(base_dir, "model_registry"), out_dir, recursive = TRUE)

key <- c("task", "model_set", "subset", "itemtype", "nfact", "invariance")
model_file <- \(task, model_set, subset, itemtype, nfact, invariance) {
  file <- paste(c(task, itemtype, nfact, if (invariance != "") invariance), collapse = "_")
  file.path(regdir, task, model_set, subset, paste0(file, ".rds"))
}

# the selection, with the overrides decided in review (e.g. H&F Rasch)
best <- read_rds(file.path(base_dir, "mods_best.rds"))
for (o in settings$selection_overrides) {
  best <- best |> mutate(itemtype = if_else(task == o$task, o$itemtype, itemtype))
}
write_rds(best, file.path(out_dir, "mods_best.rds"))

link_label <- c(stage0 = "R0", stage1a = "N0", stage1b = "N1")
# (linking.csv's "N1, SDS Rasch" rows hold the constants of N1's alternative
# SDS model; joining on item type picks the one the selection uses)
constants <- read_csv(here("calibration", "stage1b", "metrics", "linking.csv"), show_col_types = FALSE) |>
  filter(old == link_label[[settings$link_to]],
         str_detect(new, paste0("^", link_label[[settings$base_stage]], "\\b")),
         itemtype_old == itemtype_new) |>
  select(task, subset, itemtype = itemtype_new, n_items, n_drift, A, B)

selected <- best |>
  select(all_of(key)) |>
  left_join(constants, by = c("task", "subset", "itemtype")) |>
  mutate(path = pmap_chr(list(task, model_set, subset, itemtype, nfact, invariance), model_file))
stopifnot("an overridden model is missing from the registry" = all(file.exists(selected$path)))

link_record <- \(mod_rec, A, B) {
  v <- model_vals(mod_rec)
  item_rows <- v$item != "GROUP"
  # each item's slope, matched to its intercept row
  a1 <- v |> filter(item_rows, name == "a1") |> select(group, item, a1 = value)
  v <- v |> left_join(a1, by = c("group", "item"))
  v <- v |>
    mutate(value = case_when(
      item_rows & name == "a1" ~ value / A,
      item_rows & name == "d" ~ value - a1 * B / A,
      !item_rows & name == "MEAN_1" ~ A * value + B,
      !item_rows & name == "COV_11" ~ A^2 * value,
      .default = value)) |>
    select(-a1)
  stopifnot("unexpected parameter names" = all(v$name[item_rows] %in% c("a1", "d", "g", "u")))
  mod_rec@model_vals <- as.data.frame(v)
  mod_rec@fit$linked <- list(to = settings$link_to, A = A, B = B)
  mod_rec
}

linked <- selected |> filter(!is.na(B))
walk(seq_len(nrow(linked)), \(i) {
  r <- linked[i, ]
  write_rds(link_record(read_rds(r$path), r$A, r$B), r$path, compress = "gz")
})

# item parameters, with the linked models' in place of the base models'
linked_coefs <- linked |>
  mutate(coefs = map(path, \(p) mod_coefs(read_rds(p)))) |>
  select(all_of(key), coefs) |>
  unnest(coefs)
read_rds(file.path(base_dir, "all_coefs.rds")) |>
  anti_join(linked_coefs |> distinct(across(all_of(key))), by = key) |>
  bind_rows(linked_coefs) |>
  write_rds(file.path(out_dir, "all_coefs.rds"), compress = "gz")

write_csv(linked |> select(all_of(key), n_items, n_drift, A, B), stage_path("link_constants.csv"))
unlinked <- selected |>
  filter(is.na(B)) |>
  select(all_of(key)) |>
  left_join(read_csv(here("calibration", settings$link_to, "metrics", "selection.csv"), show_col_types = FALSE) |>
              distinct(task, subset, itemtype_old = itemtype),
            by = c("task", "subset")) |>
  mutate(reason = case_when(is.na(itemtype_old) ~ glue::glue("no {link_label[[settings$link_to]]} model"),
                            .default = glue::glue("{link_label[[settings$link_to]]} is {itemtype_old}"))) |>
  select(-itemtype_old) |>
  distinct()
write_csv(unlinked, stage_path("unlinked.csv"))

update_manifest(
  stage = calib_stage(),
  date = as.character(Sys.Date()),
  git_sha = system("git rev-parse HEAD", intern = TRUE),
  packages = c("levantemodels", "levante", "mirt") |> set_names() |>
    map(\(p) packageDescription(p)$RemoteSha %||% packageDescription(p)$Version),
  base_stage = settings$base_stage,
  link_to = settings$link_to,
  selection_overrides = settings$selection_overrides,
  linked_models = nrow(linked))

message("linked ", nrow(linked), " models to ", settings$link_to, "; ", nrow(unlinked), " left unlinked")
