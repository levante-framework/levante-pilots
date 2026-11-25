# item invariance check for groups added to a calibration (A2): observed
# against expected accuracy per item x dataset (CALIBRATION_PLAN.md, "Adding
# groups"; review of 2026-11-25)
# usage: Rscript --vanilla 03_summaries/calibration/item_dif.R
#
# Expected accuracy is the model's probability at each run's score, averaged
# over the item's responses: for N1's datasets their D1 scores, for the added
# datasets their A2 scores (own prior). An item x dataset with at least 30
# responses is "off" if observed and expected differ by more than .10 with
# |z| > 3. Unlike the infit mean square's 0.7-1.3 rule, whose noise depends on
# the number of responses, this compares datasets of different sizes on the
# same footing. Writes calibration/stage2a_added/metrics/item_dif.csv.

suppressMessages(library(tidyverse))
sel <- read_csv("calibration/stage2a_added/metrics/selection.csv", show_col_types=F) |> filter(model_set=="multigroup_dataset")
pars <- readRDS("calibration/stage2a_added/02_scoring_outputs/all_coefs.rds") |> semi_join(sel, by=c("task","model_set","subset","itemtype","invariance")) |> distinct(task, item, a1, d, g, u)
sc <- readRDS("calibration/stage2a_added/02_scoring_outputs/scores/sample_scores.rds") |> filter(is.finite(score))
added <- read_csv("calibration/stage2a_added/added_groups.csv", show_col_types=F) |> distinct(task, group)
trials <- \(s) readRDS(sprintf("calibration/%s/01_fetched_data/task_data_nested.rds", s)) |> filter(item_task %in% sel$task) |>
  select(dataset, task=item_task, data) |> unnest(data) |> mutate(item_uid=as.character(item_uid)) |> select(dataset, task, run_id, item_uid, correct)
d <- bind_rows(trials("stage1b") |> inner_join(sc |> filter(data=="D1") |> select(task, run_id, score), by=c("task","run_id")),
               trials("stage2a") |> semi_join(added, by=c("task","dataset"="group")) |> inner_join(sc |> filter(data=="D2") |> select(task, run_id, score), by=c("task","run_id"))) |>
  inner_join(pars, by=c("task","item_uid"="item")) |> mutate(p = g + (u-g)*plogis(a1*score + d))
cell <- d |> summarise(n=n(), obs=mean(correct), exp=mean(p), var=sum(p*(1-p))/n()^2, .by=c(task, dataset, item_uid)) |>
  filter(n >= 30) |> mutate(diff=obs-exp, z=diff/sqrt(var), off = abs(diff)>.10 & abs(z)>3)
s <- cell |> summarise(items=n(), off=mean(off), .by=c(task, dataset)) |> left_join(added |> mutate(added=TRUE), by=c("task","dataset"="group")) |> mutate(added=coalesce(added,FALSE))
s |> summarise(N1_range = sprintf("%.2f-%.2f", min(off[!added]), max(off[!added])),
               added = paste(sprintf("%s %.2f (%d)", str_remove(dataset[added], "_main|rfp1_|partner_"), off[added], items[added]), collapse="; "), .by=task) |> print(width=220)
write_csv(cell, "calibration/stage2a_added/metrics/item_dif.csv")
