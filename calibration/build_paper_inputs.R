# build the tasks paper's inputs from the recalibration (decided 2026-12-02)
# usage: Rscript calibration/build_paper_inputs.R
#        Rscript calibration/upload_paper_inputs.R
#
# The tasks paper (levante-framework/tasks-paper) reads its inputs from the
# access-controlled Redivis dataset levante-paper-tasks, which
# upload_paper_inputs.R fills from this script's output. The paper moves from
# R0 on D0 (kept in calibration/stage0_local/) to:
# - data: D1, the four pilot datasets at their 2026-11-10 versions (D2's pilot
#   datasets are the same versions, so D2 restricted to the pilots is D1);
# - models: N1L, N1's selected models with R0's scale where R0 has a model of
#   the same type (SDS 2PL with slopes by item class, Stories Rasch, H&F Rasch;
#   SDS and Stories stay on N1's scale, unlinked.csv);
# - scoring: multigroup models score every dataset under the pooled prior (the
#   equal-weight mixture of the four datasets' latent distributions);
#   by-language models have one group, so their scores are unchanged.
#
# Writes calibration/paper_inputs/ (data gitignored; MD5SUMS and manifest.yml
# tracked), in the layout the paper rebuilds them in:
#   01_fetched_data/run_exclusions.rds, runs_filtered_trials.rds,
#     task_data_nested.rds                  stage1b's, unchanged
#   02_scoring_outputs/scores/registry_scores.rds
#                                           the selected models' scores only
#                                           (the other models in N1L's registry
#                                           are on N1's scale)
#   02_scoring_outputs/mod_stats.rds        N1's, with the selected multigroup
#                                           models' empirical reliabilities
#                                           from the pooled-prior scores
#   02_scoring_outputs/all_coefs.rds        N1L's
#   02_scoring_outputs/scores/scores_custom.rds
#                                           SRE, as in 02_score_data/score_general.qmd
#   02_scoring_outputs/scores/scores_mefs.rds
#                                           MEFS, with D1's ages
#   02_scoring_outputs/mod_subgroup_stats.rds
#                                           reliability of the scores above by
#                                           age group and sex
#   02_scoring_outputs/mod_subgroup_bic.rds BIC of configural and scalar models
#                                           by age group and sex
#                                           (02_subgroup_invariance.qmd)

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})

source(here("calibration/stages.R"))
Sys.setenv(CALIB_STAGE = "stage1b")
check_packages()

data_dir <- here("calibration/stage1b/01_fetched_data")
model_dir <- here("calibration/stage1b_linked/02_scoring_outputs")
regdir <- file.path(model_dir, "model_registry")
out <- here("calibration/paper_inputs")
out_path <- \(...) {
  path <- file.path(out, ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}

# fetched data -------------------------------------------------------------

fetched <- c("run_exclusions.rds", "runs_filtered_trials.rds", "task_data_nested.rds")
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
               nfact = nfact, invariance = invariance, redivis_source = "stage1b_linked")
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
# at fit time, carried onto R0's scale (link_scale.R links the parameters but
# leaves the records' stored scores on N1's scale)
own <- best |>
  filter(model_set == "by_language") |>
  mutate(own = map(mod_rec, \(r) {
    link <- r@fit$linked %||% list(A = 1, B = 0)
    levantemodels::scores(r) |> mutate(ability = link$A * ability + link$B)
  })) |>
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

mod_stats <- read_rds(here("calibration/stage1b/02_scoring_outputs/mod_stats.rds")) |>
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
# of the scores above within each subgroup. Age groups and sex as in
# 02_score_data/01_fit_irt/02_subgroup_invariance.qmd, which tests invariance
# across them: runs aged 5 to 13, split at 9; sex from the sites' demographic
# files, then the caregiver survey (stage1b's child_sex.rds, 2,080 of D1's
# 2,810 children). Multigroup models' scores share a scale across
# datasets, so their reliability pools the datasets; by-language models' scales
# differ by language, so theirs is the run-weighted mean of each language's
# reliability
min_age <- 5
max_age <- 13
run_ages <- runs_filtered_trials |>
  filter(!is.na(age), age >= min_age, age <= max_age) |>
  mutate(age_group = cut(age, include.lowest = TRUE, breaks = seq(min_age, max_age, length.out = 3)) |>
           as.character() |> str_remove_all("[\\(\\)\\[\\]]") |> str_replace(",", "_")) |>
  select(run_id, user_id, age_group)
sex <- read_rds(file.path(data_dir, "child_sex.rds")) |> select(user_id, sex)
subgroups <- bind_rows(
  run_ages |> transmute(run_id, group_var = "age_group", group = age_group),
  runs_filtered_trials |> distinct(run_id, user_id) |> inner_join(sex, by = "user_id") |>
    transmute(run_id, group_var = "sex", group = sex))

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
invisible(file.copy(here("calibration/stage1b/02_scoring_outputs/subgroup_bic.rds"),
                    out_path("02_scoring_outputs/mod_subgroup_bic.rds"), overwrite = TRUE))

invisible(file.copy(file.path(model_dir, "all_coefs.rds"), out_path("02_scoring_outputs/all_coefs.rds"),
          overwrite = TRUE))

# SRE and MEFS, as in 02_score_data/score_general.qmd -------------------------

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
scores_mefs <- read_csv(here("02_scoring_outputs/mefs_data/LEVANTE_20250403_1132.csv"),
                        show_col_types = FALSE) |>
  janitor::clean_names() |>
  select(user_id = child_id, total_score = a1_total_score, standard_score = a1_standard_score) |>
  pivot_longer(c(standard_score, total_score), names_to = "metric_type", values_to = "metric_value") |>
  mutate(item_task = "mefs", run_id = user_id, language = "en", adaptive = FALSE) |>
  inner_join(user_ages, by = "user_id")
write_rds(scores_mefs, out_path("02_scoring_outputs/scores/scores_mefs.rds"))

# manifest -----------------------------------------------------------------

files <- list.files(out, recursive = TRUE, pattern = "\\.rds$")
md5 <- tools::md5sum(file.path(out, files))
writeLines(paste(unname(md5), files), file.path(out, "MD5SUMS"))
yaml::write_yaml(list(
  date = as.character(Sys.Date()),
  git_sha = system("git rev-parse HEAD", intern = TRUE),
  data = "D1 (calibration/stage1b/manifest.yml)",
  models = "N1L (calibration/stage1b_linked/manifest.yml)",
  scoring = "multigroup models: pooled prior; by-language models: their own sample",
  runs_scored = n_distinct(scores$run_id),
  scores = nrow(scores),
  subgroup_reliability = "from the scores, not refits by subgroup",
  subgroup_invariance = "configural vs scalar refits by age group and sex (stage1b subgroup_bic.rds)"
), file.path(out, "manifest.yml"))
message("wrote ", length(files), " files to ", out)
