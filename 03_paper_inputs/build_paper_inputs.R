# build the tasks paper's inputs from the pipeline's outputs
# usage: Rscript 03_paper_inputs/build_paper_inputs.R
#        Rscript 03_paper_inputs/upload_paper_inputs.R
#
# The tasks paper (levante-framework/tasks-paper) reads its inputs from the
# access-controlled Redivis dataset levante-paper-tasks, which
# upload_paper_inputs.R fills from this script's output:
# - data: D1, the four pilot datasets at the versions in config.R;
# - models: N1, the selected models (README.md, "Models");
# - scoring: multigroup models score every dataset under the pooled prior (the
#   equal-weight mixture of the four datasets' latent distributions);
#   by-language models have one group, so their scores are unchanged.
#
# Writes outputs/paper_inputs/ (data gitignored; MD5SUMS and manifest.yml
# tracked), in the layout the paper rebuilds them in:
#   01_fetched_data/run_exclusions.rds, runs_filtered_trials.rds,
#     task_data_nested.rds                  the scoring prep's, unchanged
#   01_fetched_data/child_subgroups.rds     runs' age group and sex, from
#                                           02_subgroup_invariance.qmd
#   01_fetched_data/item_counts.rds         items administered and maximum
#                                           trials per task, for the paper's
#                                           item count table
#   01_fetched_data/item_exclusions.rds     excluded items, by reason and
#                                           scope, for the item screening text
#   02_scoring_outputs/scores/registry_scores.rds
#                                           the selected models' scores only
#   02_scoring_outputs/mod_stats.rds        N1's, with the selected multigroup
#                                           models' empirical reliabilities
#                                           from the pooled-prior scores
#   02_scoring_outputs/all_coefs.rds        N1's
#   02_scoring_outputs/scores/scores_custom.rds
#                                           SRE (sum scores)
#   02_scoring_outputs/scores/scores_mefs.rds
#                                           MEFS, with D1's ages
#   02_scoring_outputs/mod_subgroup_stats.rds
#                                           reliability of the scores above by
#                                           age group and sex
#   02_scoring_outputs/mod_subgroup_bic.rds BIC of configural and scalar models
#                                           by age group and sex
#                                           (02_subgroup_invariance.qmd)
#   02_scoring_outputs/model_registry/      N1's model records, as fitted (every
#                                           candidate model, with its data),
#                                           copied unchanged; uploaded as files,
#                                           not tables

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})

source(here("config.R"))
check_packages()

data_dir <- here("outputs/01_fetched_data")
model_dir <- here("outputs/02_scoring_outputs")
regdir <- file.path(model_dir, "model_registry")
out <- here("outputs/paper_inputs")
out_path <- \(...) {
  path <- file.path(out, ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}

# fetched data -------------------------------------------------------------

fetched <- c("run_exclusions.rds", "runs_filtered_trials.rds", "task_data_nested.rds",
             "child_subgroups.rds")
walk(fetched, \(f) file.copy(file.path(data_dir, f), out_path("01_fetched_data", f), overwrite = TRUE))
task_data_nested <- read_rds(file.path(data_dir, "task_data_nested.rds"))
runs_filtered_trials <- read_rds(file.path(data_dir, "runs_filtered_trials.rds"))

# scores of the selected models ---------------------------------------------

key <- c("task", "model_set", "subset", "itemtype", "nfact", "invariance")
best <- read_rds(file.path(model_dir, "mods_best.rds")) |>
  select(all_of(key)) |>
  mutate(mod_rec = pmap(list(task, model_set, subset, itemtype, nfact, invariance),
                        \(t, ms, s, it, nf, inv) {
    file <- paste(c(t, it, nf, if (inv != "") inv), collapse = "_")
    read_rds(file.path(regdir, t, ms, s, paste0(file, ".rds")))
  }))

# a label that is no group of any model, so score_irt() uses the pooled prior
pooled_label <- "pooled prior"

score_model <- \(task, model_set, subset, itemtype, nfact, invariance, mod_rec) {
  spec <- list(model_set = model_set, subset = subset, itemtype = itemtype,
               nfact = nfact, invariance = invariance, redivis_source = "stage1b")
  trials <- task_data_nested |>
    filter(item_task == task, model_set != "by_language" | language == subset)
  pmap(trials, \(dataset, data, ...) {
    label <- if (model_set == "by_language") dataset else pooled_label
    suppressMessages(score_irt(data |> mutate(dataset = label), spec, mod_rec)) |>
      select(run_id, ability = score, se = score_se) |>
      mutate(dataset = dataset, .before = 1)
  }) |>
    list_rbind()
}

# the runs each model was fit on, as in the scores the paper used so far
# (levantemodels::scores()); task_data_nested also has runs none of whose items
# are in the model
model_runs <- best |>
  mutate(run_id = map(mod_rec, \(r) r@runs)) |>
  select(task, subset, run_id) |>
  unnest(run_id)
# runs that the scoring prep excluded after the models were fit are no longer
# scored: the glitched Memory run (ex_buggy, 2026-12-14) and the runs left
# with fewer than 10 trials by the item exclusions (ex_few_valid_trials, which
# was computed before them until 2026-12-15; 234 runs, mostly Pattern
# Matching); the models keep them, since they hold ~0.1% of the trials
excluded_since_fit <- read_rds(file.path(data_dir, "run_exclusions.rds")) |>
  filter(ex_buggy | ex_few_valid_trials %in% TRUE) |>
  pull(run_id)
message("models' runs excluded since the fit, not scored: ",
        sum(model_runs$run_id %in% excluded_since_fit))
model_runs <- model_runs |> filter(!run_id %in% excluded_since_fit)

scores <- best |>
  mutate(scores = pmap(list(task, model_set, subset, itemtype, nfact, invariance, mod_rec),
                       score_model)) |>
  select(-mod_rec) |>
  unnest(scores)
message("runs scored outside the models' runs, dropped: ",
        nrow(anti_join(scores, model_runs, by = c("task", "subset", "run_id"))))
scores <- scores |> semi_join(model_runs, by = c("task", "subset", "run_id"))

stopifnot(
  "a run is scored twice for a task" = !anyDuplicated(scores[c("task", "run_id")]),
  "scored runs differ from the models' runs" =
    nrow(anti_join(model_runs, scores, by = c("task", "subset", "run_id"))) == 0,
  "a score isn't finite" = all(is.finite(scores$ability) & is.finite(scores$se))
)

# by-language models have one group, so their scores should be the ones stored
# at fit time
stopifnot("a model is linked" = all(map_lgl(best$mod_rec, \(r) is.null(r@fit$linked))))
own <- best |>
  filter(model_set == "by_language") |>
  mutate(own = map(mod_rec, levantemodels::scores)) |>
  select(task, subset, own) |>
  unnest(own) |>
  inner_join(scores, by = c("task", "subset", "run_id"))
# (up to the scoring grid's error: under .045 on 2026-12-02, largest for scores
# near the grid's edge)
stopifnot("by-language scores differ from the models' own" =
            max(abs(own$ability.x - own$ability.y)) < .05)

write_rds(scores |> select(all_of(key), run_id, ability, se),
          out_path("02_scoring_outputs/scores/registry_scores.rds"), compress = "gz")

# model statistics ---------------------------------------------------------

# empirical reliability as in mirt::empirical_rxx(): var(theta) / (var(theta) +
# mean(SE^2)), per dataset
pooled_rxx <- scores |>
  filter(model_set == "multigroup_dataset") |>
  summarise(empirical_rxx_pooled = var(ability) / (var(ability) + mean(se^2)),
            .by = c(task, model_set, subset, itemtype, nfact, invariance, dataset)) |>
  rename(group = dataset)

mod_stats <- read_rds(file.path(model_dir, "mod_stats.rds")) |>
  mutate(scalar_rxx = map2(task, scalar_rxx, \(t, rxx) {
    if (is.null(rxx)) return(rxx)
    rxx |>
      left_join(pooled_rxx |> filter(task == t) |> select(-task),
                by = c("model_set", "subset", "group", "itemtype", "nfact", "invariance")) |>
      mutate(empirical_rxx = coalesce(empirical_rxx_pooled, empirical_rxx)) |>
      select(-empirical_rxx_pooled) |>
      # drop the reliabilities' leftover names ("F1"), which tables can't keep
      mutate(across(where(is.numeric), unname))
  }))
stopifnot("a selected model's reliability wasn't replaced" =
            nrow(pooled_rxx) == nrow(mod_stats |> select(task, scalar_rxx) |> unnest(scalar_rxx) |>
                                       semi_join(pooled_rxx, by = c("task", "model_set", "subset", "group",
                                                                    "itemtype", "nfact", "invariance"))))
write_rds(mod_stats, out_path("02_scoring_outputs/mod_stats.rds"), compress = "gz")

# reliability by age group and sex (decided 2026-12-02): empirical reliability
# of the scores above within each subgroup. Age groups and sex from
# 02_score_data/01_fit_irt/02_subgroup_invariance.qmd (the pipeline's
# child_subgroups.rds), which tests invariance across them: runs aged 5 to 13,
# split at 9; sex from the sites' demographic files, then the caregiver survey.
# Multigroup models' scores share a scale across datasets, so their reliability
# pools the datasets; by-language models' scales differ by language, so theirs
# is the run-weighted mean of each language's reliability
child_subgroups <- read_rds(file.path(data_dir, "child_subgroups.rds"))
subgroups <- bind_rows(
  child_subgroups |> transmute(run_id, group_var = "age_group", group = age_group),
  child_subgroups |> filter(!is.na(sex)) |> transmute(run_id, group_var = "sex", group = sex))

subgroup_rxx <- scores |>
  inner_join(subgroups, by = "run_id", relationship = "many-to-many") |>
  summarise(n = n(), rxx = var(ability) / (var(ability) + mean(se^2)),
            .by = c(task, model_set, subset, itemtype, nfact, invariance, group_var, group)) |>
  summarise(empirical_rxx = weighted.mean(rxx, n),
            .by = c(task, model_set, itemtype, nfact, invariance, group_var, group)) |>
  mutate(model_type = if_else(model_set == "by_language", "singlegroup", "multigroup"),
         invariance = invariance |> replace_values("" ~ "configural")) |>
  nest(rxx = c(group, empirical_rxx)) |>
  select(model_type, group_var, task, itemtype, nfact, invariance, rxx)
write_rds(subgroup_rxx, out_path("02_scoring_outputs/mod_subgroup_stats.rds"))

# invariance across age group and sex: BIC of configural and scalar models by
# subgroup, from 02_subgroup_invariance.qmd
invisible(file.copy(file.path(model_dir, "subgroup_bic.rds"),
                    out_path("02_scoring_outputs/mod_subgroup_bic.rds"), overwrite = TRUE))

invisible(file.copy(file.path(model_dir, "all_coefs.rds"), out_path("02_scoring_outputs/all_coefs.rds"),
          overwrite = TRUE))

# SRE and MEFS -----------------------------------------------------------------

# SRE: (correct - incorrect) / 180, standardized within site (team). The
# notebook's clip to the first 180 s for "ca_pilot" matches no site name, so
# no runs are clipped, as in the scores the paper used so far
scores_custom <- task_data_nested |>
  unnest(data) |>
  filter(str_detect(item_task, "sre")) |>
  summarise(metric_value = (sum(correct) - sum(!correct)) / 180,
            .by = c(team, item_task, user_id, run_id)) |>
  mutate(metric_value = scale(metric_value)[, 1], .by = team) |>
  mutate(metric_type = "guessing_adjusted_number_correct") |>
  select(item_task, run_id, metric_type, metric_value)
write_rds(scores_custom, out_path("02_scoring_outputs/scores/scores_custom.rds"))

user_ages <- runs_filtered_trials |>
  summarise(age = mean(age, na.rm = TRUE), .by = c(team, dataset, user_id)) |>
  rename(site = team)
scores_mefs <- read_csv(here("data/mefs_LEVANTE_20250403_1132.csv"),
                        show_col_types = FALSE) |>
  janitor::clean_names() |>
  select(user_id = child_id, total_score = a1_total_score, standard_score = a1_standard_score) |>
  pivot_longer(c(standard_score, total_score), names_to = "metric_type", values_to = "metric_value") |>
  mutate(item_task = "mefs", run_id = user_id, language = "en", adaptive = FALSE) |>
  inner_join(user_ages, by = "user_id")
write_rds(scores_mefs, out_path("02_scoring_outputs/scores/scores_mefs.rds"))

# items administered (decided 2026-12-11) -----------------------------------

# The paper's item count table: how many distinct items children were shown in
# the pilot data, before any filtering (the counterpart of an item bank
# size; the deployed banks changed too much over the pilots to count from).
# Counted from the pipeline's trial_data.rds, i.e. every test trial with an item id in
# the pilot datasets, before any filtering: no run exclusions (incomplete,
# buggy, duplicate, ...), RT filters, recoding or item exclusions. The unit
# depends on the task:
# - Math, Pattern Matching, Sentence Understanding, Vocabulary: item_uids, one
#   stimulus each (Vocabulary's words are the same items in every language);
# - Shape Rotation: stimulus images (shape x mirror direction x angle), from
#   item_original; an IRT item pools mirror images and equivalent angles;
# - Same & Different: card displays, from item_id_original without its pick
#   suffix (-first, -second, ...); only runs that record item_id_original
#   count, since earlier ones (most of mpieva-de's) don't;
# - Stories: questions, as story-level item_uids built from trial_data the way
#   levantemodels' recode_tom() does (trial_data's own uids are generic across
#   stories);
# - Hearts & Flowers, Memory: none, since trials vary only in stimulus type and
#   position (H&F) or sequence direction, grid and length (Memory).
trial_data <- read_rds(file.path(data_dir, "trial_data.rds")) |>
  mutate(item_uid = as.character(item_uid))
n_uids <- \(t) n_distinct(na.omit(trial_data$item_uid[trial_data$item_task == t]))
mrot_images <- trial_data |>
  filter(item_task == "mrot", !is.na(item_uid)) |>
  mutate(image = str_to_lower(str_remove_all(item_original, "[-_ ]"))) |>
  pull(image)
sds_displays <- trial_data |>
  filter(item_task == "sds", !is.na(item_uid), !is.na(item_id_original)) |>
  mutate(display = str_remove(item_id_original, "-(first|second|third|fourth)$")) |>
  pull(display)
tom_questions <- trial_data |>
  filter(item_task == "tom", !is.na(item_uid)) |>
  mutate(story = str_extract(item_original, "^[0-9]+"),
         question = glue::glue("{item_task}_story{story}_{item_group}_{item}")) |>
  pull(question) |>
  as.character()
# longest administration per task, from the same unfiltered trials, which
# corresponds to the full fixed-length form. One Memory run from an early beta
# version (1.0.0-beta.21, mpieva-de, 2024-10-16) has 83 trials, presenting one
# sequence length 14 times; a software glitch, so it's left out (the next
# longest run has 42)
max_trials <- trial_data |>
  filter(run_id != "wJUTqzV0rJV88eegyo5r") |>
  count(item_task, run_id) |>
  summarise(max_trials = max(n), .by = item_task)
item_counts <- tribble(
  ~item_task, ~items,                       ~unit,
  "math",     n_uids("math"),               "items",
  "matrix",   n_uids("matrix"),             "items",
  "trog",     n_uids("trog"),               "items",
  "vocab",    n_uids("vocab"),              "items",
  "mrot",     n_distinct(mrot_images),      "stimulus images",
  "sds",      n_distinct(sds_displays),     "card displays",
  "tom",      n_distinct(tom_questions),    "questions",
  "hf",       NA_integer_,                  NA_character_,
  "mg",       NA_integer_,                  NA_character_
) |>
  left_join(max_trials, by = "item_task")
write_rds(item_counts, out_path("01_fetched_data/item_counts.rds"))

# item exclusions --------------------------------------------------------------

# one row per excluded core-task item that removed any trials in the scoring
# prep (exclusion_matches.csv), for the paper's description of item screening:
# whether it was excluded for sparsity (fewer than 100 responses; the local
# Memory exclusions) or for poor functioning, and whether it was excluded
# wherever administered (no trials left in the scored data) or only for some
# datasets or languages
scored_uids <- task_data_nested |> unnest(data) |> distinct(item_uid) |> pull()
item_exclusions <- read_csv(here("outputs/exclusion_matches.csv"),
                            show_col_types = FALSE) |>
  filter(removes > 0) |>
  mutate(item_task = str_extract(item_uid, "^[a-z]+")) |>
  filter(item_task %in% item_counts$item_task) |>
  summarise(reason = if_else(any(str_detect(reason, "fewer than 100 responses")),
                             "sparse", "performance"),
            .by = c(item_task, item_uid)) |>
  mutate(scope = if_else(item_uid %in% scored_uids, "partial", "all"))
write_rds(item_exclusions, out_path("01_fetched_data/item_exclusions.rds"))

# model registry -----------------------------------------------------------

# N1's full model registry (every candidate model, as fitted), copied
# unchanged so that the paper's models are kept with its inputs
reg_files <- list.files(regdir, recursive = TRUE, pattern = "\\.rds$")
reg_out <- out_path("02_scoring_outputs/model_registry")
unlink(reg_out, recursive = TRUE)
walk(reg_files, \(f) {
  dir.create(dirname(file.path(reg_out, f)), recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy(file.path(regdir, f), file.path(reg_out, f)))
})

# manifest -----------------------------------------------------------------

files <- list.files(out, recursive = TRUE, pattern = "\\.rds$")
md5 <- tools::md5sum(file.path(out, files))
writeLines(paste(unname(md5), files), file.path(out, "MD5SUMS"))
yaml::write_yaml(list(
  date = as.character(Sys.Date()),
  git_sha = system("git rev-parse HEAD", intern = TRUE),
  data = "D1 (outputs/manifest.yml)",
  models = "N1 (outputs/manifest.yml)",
  scoring = "multigroup models: pooled prior; by-language models: their own sample",
  runs_scored = n_distinct(scores$run_id),
  scores = nrow(scores),
  subgroup_reliability = "from the scores, not refits by subgroup",
  subgroup_invariance = "configural vs scalar refits by age group and sex (subgroup_bic.rds)",
  model_registry = paste(length(reg_files), "model records, as fitted")
), file.path(out, "manifest.yml"))
message("wrote ", length(files), " files to ", out)
