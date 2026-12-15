# export the candidate release's scores for sharing before the models are in
# production (CALIBRATION_PLAN.md)
# usage: Rscript --vanilla 03_summaries/calibration/export_scores.R
#
# The candidate release is A2: N1 with the other sites' datasets added as
# groups, on N1's own scale (no linking to R0, decided 2026-12-03). Every D2 run
# is scored with A2's selected models, multigroup tasks under the pooled prior
# of N1's four datasets whatever the run's dataset (decided 2026-12-02/03), so
# the four pilot datasets (at their D1 versions) score exactly as under N1, as
# in the tasks paper's inputs. Writes, in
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

# each task's selected model(s)
best <- read_rds(file.path(dir, "02_scoring_outputs", "mods_best.rds")) |>
  mutate(mod_rec = pmap(list(task, model_set, subset, itemtype, nfact, invariance), \(t, ms, s, it, nf, inv) {
    # by-language records have no invariance in their file name
    read_rds(file.path(dir, "02_scoring_outputs", "model_registry", t, ms, s,
                       paste0(paste(c(t, it, nf, if (inv != "") inv), collapse = "_"), ".rds")))
  }))

# a label that is no group of any model, so score_irt() uses the pooled prior
pooled_label <- "pooled prior"
task_data <- read_rds(here("calibration/stage2a/01_fetched_data/task_data_nested.rds")) |>
  filter(item_task %in% best$task)
scores <- pmap(task_data, \(item_task, team, dataset, language, data) {
  mod <- best |> filter(task == item_task, model_set != "by_language" | subset == language)
  if (nrow(mod) == 0) return(NULL)
  spec <- mod |> select(model_set, subset, itemtype, nfact, invariance) |> as.list() |>
    c(redivis_source = stage)
  trials <- data |> mutate(dataset = if (mod$model_set == "by_language") dataset else pooled_label)
  suppressMessages(score_irt(trials, spec, mod$mod_rec[[1]])) |>
    select(run_id, score, se = score_se) |>
    mutate(task = item_task, dataset = dataset)
}) |>
  list_rbind() |>
  filter(is.finite(score))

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
  mutate(
    model = case_when(model_set == "by_language" ~ glue::glue("{itemtype_labels[itemtype]}, by language ({language})"),
                      .default = glue::glue("{itemtype_labels[itemtype]}, multigroup {invariance}")),
    prior = if_else(model_set == "by_language", "language sample", "pooled (the four pilot datasets)")
  ) |>
  transmute(dataset, site = team, user_id, run_id, task_id, task, language, adaptive,
            time_started, age, score, se, model, prior) |>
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
  "- `prior`: the latent distribution the EAP uses. \"pooled (the four pilot datasets)\": multigroup models score every dataset under the equal-weight mixture of the four pilot datasets' latent distributions, so the same responses get the same score at every site (the other sites' datasets with at least 100 runs are groups of the model, added without refitting, but don't enter this prior); \"language sample\": by-language models.",
  "",
  "## Not scored",
  "",
  paste0("- ", unscored$item_task, " (", unscored$language, "): ", unscored$runs, " runs",
         if_else(unscored$item_task == "sre", ", not an IRT task", ", no model for this language yet")),
  glue::glue("- Datasets with no trials at these versions: {paste(empty, collapse = ', ')}."),
  "",
  "## Caveats",
  "",
  "- Every task is on a new scale: the models aren't linked to the released ones (v2_4), so these scores aren't comparable with released scores. Same and Different and Stories also change model type.",
  "- ROAR-Word in German (de-DE) is newly scored: production never scored it (its scoring table has no row for it).",
  "- Math items behave differently at the added sites (Berlin, Sheffield, UTDT), and shape rotation's polygon items at UTDT; see the calibration report.",
  "- Hearts and Flowers' v1 and v2 forms share a common scale only from about age 7."
)
writeLines(readme, file.path(out_dir, "candidate_scores_README.md"))
message("wrote ", nrow(export), " scores to ", out_dir)
