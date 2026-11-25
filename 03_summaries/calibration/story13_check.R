# Stories' false-belief items by language and age (review of 2026-11-25;
# CALIBRATION_PLAN.md, "Below-chance exclusions")
# usage: Rscript --vanilla 03_summaries/calibration/story13_check.R
#
# Observed against expected accuracy under N1's ToM model (Rasch scalar; each
# child's N1 score, and for D2's datasets N1's pooled-prior score), and accuracy
# by age band. A false-belief item that young children fail is below chance by
# design; one that older children still fail points to a translation or key
# problem.
suppressMessages(library(tidyverse)); options(width=220)
co <- readRDS("calibration/stage1b/02_scoring_outputs/all_coefs.rds") |> filter(task=="tom", model_set=="multigroup_dataset", itemtype=="rasch", invariance=="scalar", subset=="all_items") |> distinct(item, a1, d, g)
trials <- \(s) readRDS(sprintf("calibration/%s/01_fetched_data/task_data_nested.rds", s)) |> filter(item_task=="tom") |> unnest(data) |> mutate(item_uid=as.character(item_uid)) |> select(any_of(c("dataset","language","run_id","item_uid","correct")))
sc_d1 <- readRDS("calibration/stage1b_linked/02_scoring_outputs/scores/sample_scores.rds") |> filter(task=="tom", data=="D1") |> select(run_id, score)
sc_d2 <- readRDS("calibration/stage2a_added/02_scoring_outputs/scores/base_sample_scores.rds") |> filter(task=="tom") |> select(run_id, score)
d <- bind_rows(trials("stage1b") |> inner_join(sc_d1, by="run_id"),
               trials("stage2a") |> filter(!str_starts(dataset, "pilot_")) |> inner_join(sc_d2, by="run_id")) |>
  filter(str_detect(item_uid, "reality_known_false_belief|story13_")) |>
  inner_join(co, by=c("item_uid"="item")) |>
  mutate(p = g + (1-g)*plogis(a1*score + d))
cat("languages:\n"); print(count(d, dataset, language) |> filter(n>0), n=40)
d |> summarise(n=n(), observed=mean(correct), expected=mean(p), .by=c(item_uid, language)) |>
  filter(n >= 20) |> mutate(diff = observed-expected, se = sqrt(expected*(1-expected)/n), z = diff/se) |>
  mutate(item_uid = str_remove(item_uid, "tom_"), across(where(is.double), \(v) round(v,2))) |> arrange(item_uid, language) |> print(n=60)
ages <- bind_rows(readRDS("calibration/stage1b/01_fetched_data/run_data.rds") |> select(run_id, age),
                  readRDS("calibration/stage2a/01_fetched_data/run_data.rds") |> select(run_id, age)) |> distinct(run_id, .keep_all=TRUE)
d |> filter(str_detect(item_uid, "false_belief"), language %in% c("de-DE","es-CO","es-AR","en-US","en-GB")) |>
  left_join(ages, by="run_id") |> filter(!is.na(age)) |>
  mutate(age_band = cut(age, c(0, 6, 8, 10, 14), labels=c("<6","6-8","8-10","10+"), right=FALSE),
         lang = if_else(str_starts(language, "es"), "Spanish", language)) |>
  summarise(n=n(), acc=round(mean(correct),2), .by=c(item_uid, lang, age_band)) |>
  filter(n >= 10) |> mutate(cell = paste0(acc, " (", n, ")"), item_uid = str_remove(item_uid, "tom_|_reality_known_false_belief")) |>
  select(-n, -acc) |> arrange(age_band) |> pivot_wider(names_from=age_band, values_from=cell) |> arrange(item_uid, lang) |> print(n=40)
