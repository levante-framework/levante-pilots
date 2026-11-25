# scoring each dataset under its own prior, under the pooled prior of the
# calibration's groups, or without a prior (WLE) (review of 2026-11-25)
# usage: Rscript 03_summaries/calibration/prior_scoring.R
#
# In a scalar multigroup model each dataset has its own latent mean and
# variance, and EAP scores shrink towards them: the same responses score lower
# in a dataset with a lower mean. Scoring every dataset under one pooled prior
# (the equal-weight mixture of N1's four datasets, as for datasets that aren't
# in the model) removes that dependence, and WLE removes the prior altogether.
# Uses A2's selected scalar multigroup models, which have N1's four datasets
# and the added ones as groups, scoring N1's datasets on D1 and the added
# datasets on D2 (without the younger-sibling datasets, which A2 will drop).
#
# Writes calibration/stage2a_added/02_scoring_outputs/scores/prior_scores.rds
# (gitignored) and calibration/stage2a_added/metrics/prior_scoring.csv.

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
})

stage <- "stage2a_added"
out <- here("calibration", stage)
regdir <- file.path(out, "02_scoring_outputs", "model_registry")

mods <- read_rds(file.path(out, "02_scoring_outputs", "mods_best.rds")) |>
  filter(model_set == "multigroup_dataset", invariance == "scalar") |>
  select(task, model_set, subset, itemtype, nfact, invariance) |>
  mutate(mod_rec = pmap(list(task, model_set, subset, itemtype, nfact, invariance), \(t, ms, s, it, nf, inv) {
    read_rds(file.path(regdir, t, ms, s, paste0(paste(t, it, nf, inv, sep = "_"), ".rds")))
  }))

added <- read_csv(file.path(out, "added_groups.csv"), show_col_types = FALSE) |>
  distinct(task, dataset = group) |>
  filter(!str_detect(dataset, "_intl_ys$"))
pilots <- c("pilot_uniandes_co_bogota", "pilot_uniandes_co_rural",
            "pilot_mpieva_de_main", "pilot_western_ca_main")
task_data <- bind_rows(
  D1 = read_rds(here("calibration/stage1b/01_fetched_data/task_data_nested.rds")) |>
    filter(dataset %in% pilots),
  D2 = read_rds(here("calibration/stage2a/01_fetched_data/task_data_nested.rds")) |>
    semi_join(added, by = c("item_task" = "task", "dataset")),
  .id = "sample") |>
  rename(trials = data) |>
  filter(item_task %in% mods$task)

# a label that is no group of any model, so score_irt() uses the pooled prior
pooled_label <- "pooled prior"

scores <- pmap(task_data, \(sample, team, dataset, item_task, language, trials) {
  mod <- mods |> filter(task == item_task)
  spec <- mod |> select(model_set, subset, itemtype, nfact, invariance) |> as.list() |>
    c(redivis_source = stage)
  rec <- mod$mod_rec[[1]]
  score_as <- \(label, method) {
    suppressMessages(score_irt(trials |> mutate(dataset = label), spec, rec, method = method)) |>
      select(run_id, score, se = score_se)
  }
  bind_rows(own = score_as(dataset, "EAP"),
            pooled = score_as(pooled_label, "EAP"),
            wle = score_as(dataset, "WLE"),
            .id = "method") |>
    mutate(data = sample, task = item_task, dataset = dataset, .before = 1)
}) |>
  list_rbind()
write_rds(scores, file.path(out, "02_scoring_outputs", "scores", "prior_scores.rds"), compress = "gz")

# per task x dataset and method: mean, SD and empirical reliability of the
# scores, and their agreement with the own-prior scores. WLE (Warm's) is finite
# even for runs with every item right or wrong; non-finite scores would be
# counted and left out. WLE reliability is (var - mean SE^2) / var, since WLE
# isn't shrunk
summary <- scores |>
  mutate(finite = is.finite(score) & is.finite(se)) |>
  left_join(scores |> filter(method == "own") |> select(task, run_id, own = score),
            by = c("task", "run_id")) |>
  summarise(n = n(), n_infinite = sum(!finite),
            mean = mean(score[finite]), sd = sd(score[finite]),
            rxx = if (first(method) == "wle") (var(score[finite]) - mean(se[finite]^2)) / var(score[finite])
                  else var(score[finite]) / (var(score[finite]) + mean(se[finite]^2)),
            r_own = cor(score[finite], own[finite]),
            mean_diff_own = mean(score[finite] - own[finite]),
            .by = c(task, data, dataset, method)) |>
  mutate(added = data == "D2")
write_csv(summary, file.path(out, "metrics", "prior_scoring.csv"))
