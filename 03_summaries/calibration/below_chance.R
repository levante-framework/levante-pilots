# below-chance item screen for the datasets a stage adds (CALIBRATION_PLAN.md,
# "Below-chance exclusions"; run on each new dataset before it enters a fit)
# usage: Rscript --vanilla 03_summaries/calibration/below_chance.R <stage>
#
# For each item x language in the stage's datasets that aren't among the four
# pilots, tests accuracy against the item's chance level (one-sided binomial).
# The stage's scoring-ready trials already have exclusions v4_3 applied, and
# the local exclusions as of its scoring prep; items in the current
# exclusions_local.csv are marked. Each hit is shown with the same item's
# accuracy in the pilot datasets (D1), to tell a language-specific problem from
# an item that is hard everywhere. Writes calibration/<stage>/below_chance.csv.

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

stage <- commandArgs(trailingOnly = TRUE)[1]
pilots <- c("pilot_uniandes_co_bogota", "pilot_uniandes_co_rural",
            "pilot_mpieva_de_main", "pilot_western_ca_main")
min_n <- 20     # responses per item x language
alpha <- .01    # one-sided binomial p, below chance

read_trials <- \(s) {
  read_rds(here("calibration", s, "01_fetched_data", "task_data_nested.rds")) |>
    select(dataset, task = item_task, language, data) |>
    unnest(data) |>
    # items with an estimated guessing floor (H&F v2) have no fixed chance level
    filter(!coalesce(free_guess, FALSE), chance > 0, !is.na(correct)) |>
    mutate(item_uid = as.character(item_uid))
}

screen <- read_trials(stage) |>
  filter(!dataset %in% pilots) |>
  summarise(n = n(), correct = sum(correct), chance = first(chance),
            datasets = paste(sort(unique(dataset)), collapse = ", "),
            .by = c(task, language, item_uid)) |>
  filter(n >= min_n) |>
  mutate(accuracy = correct / n,
         p = pbinom(correct, n, chance)) |>
  filter(accuracy < chance, p < alpha)

pilot_acc <- read_trials("stage1b") |>
  summarise(pilot_n = n(), pilot_accuracy = mean(correct), .by = c(task, item_uid))
local <- read_csv(here("calibration/exclusions_local.csv"), show_col_types = FALSE)

result <- screen |>
  left_join(pilot_acc, by = c("task", "item_uid")) |>
  mutate(locally_excluded = map2_lgl(item_uid, language, \(i, l) {
    any(local$item_uid == i & (is.na(local$language) | local$language == l))
  })) |>
  arrange(task, p) |>
  relocate(task, language, item_uid, n, accuracy, chance, p, pilot_n, pilot_accuracy)

write_csv(result, here("calibration", stage, "below_chance.csv"))
message(nrow(result), " item x language cells below chance (p < ", alpha, ", n >= ", min_n, ")")
