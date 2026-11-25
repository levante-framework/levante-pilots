# scale linking between calibrations (CALIBRATION_PLAN.md, "Order of work" 7)
# usage: Rscript 03_summaries/calibration/linking.R
#
# Every calibration fixes Leipzig's latent mean at 0, so the origin moves when
# Leipzig's sample changes. This computes, for each pair of calibrations and
# each task, the constants that put the newer calibration's scale onto the
# older one's (theta_old = A * theta_new + B), from the items both share, and
# checks how stable they are and what drives them. Writes
# calibration/stage1b/metrics/linking.csv and linking_anchor.csv.

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})

stage_dirs <- c(R0 = "stage0", N0 = "stage1a", N1 = "stage1b")
model_keys <- c("task", "model_set", "subset", "itemtype", "invariance")
# items whose difficulty shift differs from the task's by more than this are
# treated as drifting and left out of the screened constants (same threshold as
# the report's "items moving > 0.5")
drift_threshold <- 0.5

read_coefs <- \(cal) read_rds(here("calibration", stage_dirs[[cal]], "02_scoring_outputs", "all_coefs.rds"))
read_selection <- \(cal) read_csv(here("calibration", stage_dirs[[cal]], "metrics", "selection.csv"),
                                  show_col_types = FALSE) |>
  mutate(invariance = replace_na(invariance, ""))

# one row per item of a model (scalar models share item parameters across groups)
item_pars <- \(coefs, models) {
  coefs |>
    semi_join(models, by = model_keys) |>
    summarise(a = first(a1), d = first(d), g = first(g), u = first(u),
              n_responses = sum(n_responses), .by = c(all_of(model_keys), item)) |>
    mutate(b = -d / a)
}

# the models compared: each calibration's selected models, with the decisions
# of 2026-11-24 for N1 (H&F Rasch scalar with estimated floors), and both
# candidate SDS models for N1, whose choice is open
# R0's selection comes from production's scoring table, which has no Leipzig
# swr row, though R0's registry has a de-DE swr model: R0's by-language tasks
# take every language its registry has
r0_languages <- read_coefs("R0") |>
  filter(model_set == "by_language") |>
  distinct(task, model_set, subset, itemtype, invariance)
models <- list(
  R0 = read_selection("R0") |>
    filter(model_set != "by_language") |>
    bind_rows(read_selection("R0") |>
                filter(model_set == "by_language") |>
                distinct(task, model_set, itemtype, invariance) |>
                inner_join(r0_languages, by = c("task", "model_set", "itemtype", "invariance"))),
  N0 = read_selection("N0"),
  N1 = read_selection("N1") |>
    mutate(itemtype = if_else(task == "hf", "rasch", itemtype)),
  `N1, SDS Rasch` = read_selection("N1") |>
    filter(task == "sds") |>
    mutate(itemtype = "rasch")
)
pars <- imap(models, \(m, label) {
  cal <- str_extract(label, "^[RN]\\d")
  item_pars(read_coefs(cal), m) |> mutate(calibration = label)
})

# scores of the older calibration on D1, which set where on its scale the
# Stocking-Lord criterion is weighted
read_scores <- \(cal) read_rds(here("calibration", stage_dirs[[cal]], "02_scoring_outputs",
                                    "scores", "sample_scores.rds"))
scores <- map(c(R0 = "R0", N0 = "N0", N1 = "N1"), read_scores)

p_item <- \(theta, a, b, g, u) g + (u - g) * plogis(outer(theta, b, "-") * rep(a, each = length(theta)))

# Stocking-Lord: the A and B that make the new model's test characteristic
# curve, carried onto the old scale, match the old model's over the old scale's
# score distribution (A is fixed at 1 when both models are Rasch, whose unit is
# set by the slope)
stocking_lord <- \(old, new, theta, w, free_a) {
  tcc_old <- rowSums(p_item(theta, old$a, old$b, old$g, old$u))
  loss <- \(p) {
    A <- if (free_a) exp(p[2]) else 1
    tcc_new <- rowSums(p_item(theta, new$a / A, A * new$b + p[1], new$g, new$u))
    sum(w * (tcc_old - tcc_new)^2)
  }
  fit <- optim(if (free_a) c(0, 0) else 0, loss, method = if (free_a) "Nelder-Mead" else "BFGS")
  c(B = fit$par[1], A = if (free_a) exp(fit$par[2]) else 1)
}

link_pair <- \(old_label, new_label) {
  old_cal <- str_extract(old_label, "^[RN]\\d")
  common <- inner_join(pars[[old_label]], pars[[new_label]],
                       by = c("task", "subset", "item"), suffix = c("_old", "_new")) |>
    # an item's floor must be the same in both, or its difficulty means
    # something else (e.g. H&F v1 vs v2 items)
    filter(abs(g_old - g_new) < 1e-6, abs(u_old - u_new) < 1e-6)
  common |>
    nest(.by = c(task, subset)) |>
    mutate(link = map2(data, task, \(d, tk) {
      rasch <- all(d$itemtype_old == "rasch") && all(d$itemtype_new == "rasch")
      shift <- d$b_old - d$b_new
      s <- scores[[old_cal]] |> filter(task == tk, data == "D1", is.finite(score)) |> pull(score)
      theta <- seq(quantile(s, .01), quantile(s, .99), length.out = 61)
      w <- density(s, from = min(theta), to = max(theta), n = 61)$y
      old <- transmute(d, a = a_old, b = b_old, g = g_old, u = u_old)
      new <- transmute(d, a = a_new, b = b_new, g = g_new, u = u_new)
      sl <- stocking_lord(old, new, theta, w, free_a = !rasch)
      # screened: refit without the item whose difficulty, carried onto the old
      # scale, deviates most from the old one, while any deviates by more than
      # drift_threshold. A few drifting items can otherwise pull the constants
      # (e.g. mrot's goat items, R0 vs N0)
      keep <- rep(TRUE, nrow(d))
      repeat {
        scr <- stocking_lord(old[keep, ], new[keep, ], theta, w, free_a = !rasch)
        dev <- abs(d$b_old - (scr[["A"]] * d$b_new + scr[["B"]])) * keep
        if (max(dev) <= drift_threshold || sum(keep) <= 3) break
        keep[which.max(dev)] <- FALSE
      }
      tibble(itemtype_old = first(d$itemtype_old), itemtype_new = first(d$itemtype_new),
             n_items = nrow(d),
             B_mean = if (rasch) mean(shift) else NA,
             B_mean_se = if (rasch) sd(shift) / sqrt(nrow(d)) else NA,
             B_median = if (rasch) median(shift) else NA,
             B_sl = sl[["B"]], A_sl = sl[["A"]],
             n_drift = sum(!keep),
             B = scr[["B"]], A = scr[["A"]])
    })) |>
    select(-data) |>
    unnest(link) |>
    mutate(old = old_label, new = new_label, .before = 1)
}

linking <- bind_rows(
  link_pair("R0", "N0"),
  link_pair("R0", "N1"),
  link_pair("R0", "N1, SDS Rasch"),
  link_pair("N0", "N1"),
  link_pair("N0", "N1, SDS Rasch")
)

# check against the scores: for Rasch pairs scoring the same D1 runs, the mean
# score change should be close to -B (H&F's N1 scores are from the 2PL model, so
# H&F has no check)
score_shift <- \(old_cal, new_cal) {
  inner_join(scores[[old_cal]] |> filter(data == "D1"),
             scores[[new_cal]] |> filter(data == "D1"),
             by = c("task", "run_id"), suffix = c("_old", "_new")) |>
    filter(is.finite(score_old), is.finite(score_new)) |>
    summarise(score_shift = mean(score_new - score_old), .by = task) |>
    mutate(old = old_cal, new = new_cal)
}
linking <- linking |>
  left_join(bind_rows(score_shift("R0", "N0"), score_shift("R0", "N1"), score_shift("N0", "N1")),
            by = c("old", "new", "task")) |>
  mutate(score_shift = if_else(task == "hf" & new == "N1", NA, score_shift))

# what drives the shift: the reference group's (Leipzig's) runs in D0 and D1,
# scored by the calibration fit on D0. Re-anchoring on the larger sample sets
# Leipzig's D1 mean to 0, so the origin moves by about the D1 - D0 difference
leipzig <- "pilot_mpieva_de_main"
runs <- bind_rows(
  D0 = read_rds(here("calibration/stage1a/01_fetched_data/run_data.rds")),
  D1 = read_rds(here("calibration/stage1b/01_fetched_data/run_data.rds")),
  .id = "data") |>
  distinct(data, run_id, age)
anchor <- scores$N0 |>
  filter(dataset == leipzig, is.finite(score)) |>
  left_join(runs, by = c("data", "run_id")) |>
  summarise(n_runs = n(), mean_score = mean(score), mean_age = mean(age, na.rm = TRUE),
            .by = c(task, data)) |>
  pivot_wider(names_from = data, values_from = c(n_runs, mean_score, mean_age)) |>
  mutate(score_change = mean_score_D1 - mean_score_D0) |>
  left_join(linking |> filter(old == "N0", new == "N1") |> select(task, subset, n_drift, B, A),
            by = "task")

out <- here("calibration/stage1b/metrics")
write_csv(linking, file.path(out, "linking.csv"))
write_csv(anchor, file.path(out, "linking_anchor.csv"))
