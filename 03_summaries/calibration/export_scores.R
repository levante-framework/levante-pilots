# export the candidate release's scores for sharing before the models are in
# production (CALIBRATION_PLAN.md)
# usage: Rscript --vanilla 03_summaries/calibration/export_scores.R
#
# The candidate release is A2: N1L (N1 on R0's scale) with the other sites'
# datasets added as groups. Its D2 scores cover the four pilot datasets (at
# their D1 versions, scored exactly as N1L) and the other sites. Writes, in
# calibration/stage2a_added/02_scoring_outputs/scores/ (gitignored, since the
# scores are child-level):
#   candidate_scores_<date>.csv  one row per scored run
#   candidate_scores_README.md   what the columns mean, and what isn't scored

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})

stage <- "stage2a_added"
dir <- here("calibration", stage)
out_dir <- file.path(dir, "02_scoring_outputs", "scores")
manifest <- yaml::read_yaml(file.path(dir, "manifest.yml"))
d2_manifest <- yaml::read_yaml(here("calibration/stage2a/manifest.yml"))

scores <- read_rds(file.path(out_dir, "sample_scores.rds")) |>
  filter(data == "D2", is.finite(score))

# each task's selected model, and the groups of the multigroup ones
best <- read_rds(file.path(dir, "02_scoring_outputs", "mods_best.rds"))
model_groups <- best |>
  filter(model_set == "multigroup_dataset") |>
  mutate(groups = pmap(list(task, model_set, subset, itemtype, nfact, invariance), \(t, ms, s, it, nf, inv) {
    rec <- read_rds(file.path(dir, "02_scoring_outputs", "model_registry", t, ms, s,
                              paste0(paste(t, it, nf, inv, sep = "_"), ".rds")))
    rec@group_names
  })) |>
  select(task, groups)
linked <- read_csv(here("calibration/stage1b_linked/link_constants.csv"), show_col_types = FALSE) |>
  distinct(task, subset)

runs <- read_rds(here("calibration/stage2a/01_fetched_data/runs_filtered_trials.rds")) |>
  distinct(run_id, user_id, team, task_id, language, adaptive, time_started, age)

itemtype_labels <- c(rasch = "Rasch", `2pl` = "2PL", `2plclass` = "2PL with slopes by item class")
export <- scores |>
  left_join(runs, by = "run_id") |>
  left_join(best |> select(task, model_set, model_subset = subset, itemtype, invariance) |>
              mutate(model_subset = if_else(model_set == "by_language", model_subset, "all_items")),
            by = c("task", "language" = "model_subset"), relationship = "many-to-one") |>
  # multigroup models have one row per task; by-language ones match the run's language
  left_join(best |> filter(model_set == "multigroup_dataset") |>
              select(task, mg_set = model_set, mg_itemtype = itemtype, mg_invariance = invariance),
            by = "task") |>
  mutate(model_set = coalesce(model_set, mg_set), itemtype = coalesce(itemtype, mg_itemtype),
         invariance = coalesce(invariance, mg_invariance)) |>
  left_join(model_groups, by = "task") |>
  mutate(
    model = case_when(model_set == "by_language" ~ glue::glue("{itemtype_labels[itemtype]}, by language ({language})"),
                      .default = glue::glue("{itemtype_labels[itemtype]}, multigroup {invariance}")),
    prior = case_when(model_set == "by_language" ~ "language sample",
                      map2_lgl(dataset, groups, \(d, g) d %in% g) ~ "own dataset",
                      .default = "pooled (the four pilot datasets)"),
    scale = if_else(paste(task, if_else(model_set == "by_language", language, "all_items")) %in%
                      paste(linked$task, linked$subset),
                    "released (R0), linked", "new, not comparable with R0")
  ) |>
  transmute(dataset, site = team, user_id, run_id, task_id, task, language, adaptive,
            time_started, age, score, se, model, prior, scale) |>
  arrange(dataset, task, user_id, time_started)

stopifnot("every run has a model" = !anyNA(export$model))
date <- format(Sys.Date(), "%Y-%m-%d")
write_csv(export, file.path(out_dir, glue::glue("candidate_scores_{date}.csv")))

unscored <- read_rds(here("calibration/stage2a/01_fetched_data/task_data_nested.rds")) |>
  mutate(runs = map_int(data, \(d) n_distinct(d$run_id))) |>
  anti_join(export |> distinct(dataset, task, language), by = c("dataset", "item_task" = "task", "language")) |>
  summarise(runs = sum(runs), .by = c(item_task, language))
empty <- setdiff(str_remove(d2_manifest$dataset_spec, "_raw.*"), unique(export$dataset))

readme <- c(
  glue::glue("# Candidate release scores ({date})"),
  "",
  "IRT scores from the models of the 2026-11 recalibration that are candidates for release",
  "(levante-pilots, branch recalibration-2026-11, CALIBRATION_PLAN.md). They are not yet",
  "production scores: the models still have to be released to the registry and scoring",
  "table, and production processing updated.",
  "",
  glue::glue("- Data: {paste(d2_manifest$dataset_spec, collapse = ', ')}, processed with levantemodels {str_sub(d2_manifest$scoring_prep_levantemodels, 1, 7)} and exclusions {d2_manifest$exclusions_version} plus the calibration's local exclusions."),
  glue::glue("- {format(nrow(export), big.mark = ',')} runs, {n_distinct(export$user_id)} children, {n_distinct(export$dataset)} datasets."),
  "",
  "## Columns",
  "",
  "- `dataset`, `site`, `user_id`, `run_id`, `task_id`, `language`, `adaptive`, `time_started`, `age`: from the run.",
  "- `task`: the item task the score is for.",
  "- `score`, `se`: EAP ability estimate and its standard error (logits).",
  "- `model`: the model that scored the run.",
  "- `prior`: the latent distribution the EAP uses. \"own dataset\": the dataset is a group of the multigroup model (the four pilot datasets, and other sites' datasets with at least 100 runs, added without refitting); \"pooled (the four pilot datasets)\": smaller datasets and the younger-sibling datasets; \"language sample\": by-language models.",
  "- `scale`: \"released (R0), linked\": on the scale of the released models (v2_4), so comparable with released scores. \"new, not comparable with R0\": Same and Different and Stories change model type, so their scale changes.",
  "",
  "## Not scored",
  "",
  paste0("- ", unscored$item_task, " (", unscored$language, "): ", unscored$runs, " runs",
         if_else(unscored$item_task == "sre", ", not an IRT task", ", no model for this language yet")),
  glue::glue("- Datasets with no trials at these versions: {paste(empty, collapse = ', ')}."),
  "",
  "## Caveats",
  "",
  "- Same and Different and Stories scores are on a new scale (see `scale`).",
  "- ROAR-Word in German (de-DE) is linked to the released registry's de-DE model, but production never scored German ROAR-Word (its scoring table has no row for it), so there are no released scores to compare with.",
  "- Math items behave differently at the added sites (Berlin, Sheffield, UTDT), and shape rotation's polygon items at UTDT; see the calibration report.",
  "- Whether every dataset should be scored under its own prior, a pooled prior, or no prior is still open."
)
writeLines(readme, file.path(out_dir, "candidate_scores_README.md"))
message("wrote ", nrow(export), " scores to ", out_dir)
