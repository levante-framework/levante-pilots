# The tasks paper's age-trend and retest figures (papers/tasks-paper, ms.qmd
# chunks fig-age-trends and fig-retest), built from any calibration's scores.
# The data steps follow the paper's chunks load-scores (_02-scores.qmd),
# age-mods, age-slopes and age-cors (_05-age_models.qmd) and test-retest-cor
# (_07-retest.qmd); the task and site lookups are from task-info (_01-tasks.qmd).

library(ggh4x)
library(marginaleffects)

paper_site_labels <- c("uniandes-co-bogota" = "pilot_uniandes_co_bogota",
                       "uniandes-co-rural" = "pilot_uniandes_co_rural",
                       "mpieva-de" = "pilot_mpieva_de_main",
                       "western-ca" = "pilot_western_ca_main")
paper_core_tasks <- c("matrix", "mrot", "math", "hf", "mg", "sds", "trog", "vocab", "tom")
paper_task_info <- tribble(
  ~item_task , ~task                    , ~task_category,
  "hf"       , "hearts & flowers"       , "executive function",
  "sds"      , "same & different"       , "executive function",
  "mg"       , "memory"                 , "executive function",
  "math"     , "math"                   , "math",
  "matrix"   , "pattern matching"       , "reasoning",
  "mrot"     , "shape rotation"         , "spatial cognition",
  "tom"      , "stories"                , "social cognition",
  "trog"     , "sentence understanding" , "language",
  "vocab"    , "vocabulary"             , "language"
) |>
  mutate(task = task |> str_to_title() |> fct_inorder(),
         task_category = task_category |> str_to_title() |> fct_inorder())

# scores of the core tasks for the paper's included runs: ages 5-13, runs at
# least 2 months after the child's previous run of the task, numbered per child
# x task. `scores` has columns item_task, run_id, score
paper_scores <- \(runs, scores) {
  min_age <- 5; max_age <- 13; min_age_gap <- 1/6
  included_runs <- runs |>
    mutate(site_label = dataset |> fct_recode(!!!paper_site_labels)) |>
    filter(!is.na(age), !(age < min_age | age > max_age)) |>
    arrange(user_id, task_id, time_started) |>
    mutate(age_gap_prelim = age - lag(age), .by = c(user_id, task_id)) |>
    filter(is.na(age_gap_prelim) | age_gap_prelim >= min_age_gap) |>
    mutate(run_number = 1:n(), age_gap = age - lag(age), .by = c(user_id, task_id)) |>
    select(site_label, task_id, user_id, run_id, adaptive, age, run_number, age_gap)
  # a few runs carry another task's items; keep each task's own runs
  own_task <- c(hf = "hearts-and-flowers", sds = "same-different-selection", mg = "memory-game",
                math = "egma-math", matrix = "matrix-reasoning", mrot = "mental-rotation",
                tom = "theory-of-mind", trog = "trog", vocab = "vocab")
  scores |>
    filter(item_task %in% paper_core_tasks) |>
    inner_join(included_runs, by = "run_id") |>
    filter(task_id == own_task[item_task]) |>
    left_join(paper_task_info, by = "item_task")
}

# fig-age-trends: scores by age per task and site, with each site's fitted age
# trend and the overall age slope. The model is fit to z-scored scores, so that
# the slopes (SD per year) are comparable across tasks; its predictions are
# converted back to the score scale for the lines. (The paper plots the
# z-scale predictions over the raw scores, which misplaces the lines for tasks
# whose scores aren't near mean 0, SD 1.)
paper_age_figure <- \(coretask_scores) {
  contrasts(coretask_scores$site_label) <- contr.sum(nlevels(coretask_scores$site_label))
  age_mods <- coretask_scores |>
    nest(scores = -contains("task")) |>
    mutate(score_mean = map_dbl(scores, \(s) mean(s$score)),
           score_sd = map_dbl(scores, \(s) sd(s$score)),
           scores = map(scores, \(s) s |> mutate(score = scale(score)[, 1]))) |>
    mutate(score_age_mod = map(scores, \(s) lm(score ~ age * site_label, data = s)))
  age_seq <- seq(min(coretask_scores$age), max(coretask_scores$age), length.out = 100)
  sites_grid <- \(s) {
    datagrid(site_label = s, age = age_seq, newdata = coretask_scores) |>
      select(site_label, age) |>
      droplevels()
  }
  age_preds <- age_mods |>
    mutate(sites = map(scores, \(sc) unique(sc$site_label)),
           pred_grid = map(sites, sites_grid),
           preds = map2(score_age_mod, pred_grid, \(mod, pg) predictions(mod, newdata = pg) |> as_tibble())) |>
    select(contains("task"), score_mean, score_sd, preds) |>
    unnest(preds) |>
    mutate(across(c(estimate, conf.low, conf.high), \(x) x * score_sd + score_mean))
  age_slopes_overall <- age_mods |>
    mutate(slope = map(score_age_mod, \(mod) avg_slopes(mod, variable = "age") |> as_tibble())) |>
    select(contains("task"), slope) |>
    unnest(slope)
  age_labels <- coretask_scores |> count(item_task, task, task_category)

  ggplot(coretask_scores, aes(x = age, y = score, colour = site_label)) +
    facet_nested_wrap(vars(task_category, task),
                      nest_line = element_line(), solo_line = TRUE,
                      axes = "x", scales = "free_y") +
    geom_point(alpha = 0.2, size = 0.8) +
    geom_ribbon(aes(y = estimate, ymin = conf.low, ymax = conf.high, group = site_label),
                fill = "grey70", color = NA, alpha = 0.4,
                data = age_preds) +
    geom_line(aes(y = estimate), linewidth = 1, data = age_preds) +
    geom_label(data = age_slopes_overall, inherit.aes = FALSE,
               aes(label = sprintf("β = %.2f", estimate)),
               x = -Inf, y = Inf, hjust = "inward", vjust = "inward",
               size = 3, colour = "grey30", linewidth = 0) +
    geom_label(data = age_labels, inherit.aes = FALSE,
               aes(label = sprintf("N = %s", n)),
               x = Inf, y = -Inf, hjust = "inward", vjust = "inward",
               size = 3, colour = "grey30", linewidth = 0) +
    scale_x_continuous(breaks = seq(6, 14, 2)) +
    scale_colour_ptol() +
    guides(colour = guide_legend(override.aes = list(shape = NA, linetype = 1, linewidth = 2))) +
    labs(x = "Age (years)", y = "Ability (IRT score)", colour = "Site") +
    theme(legend.position = "bottom")
}

# fig-retest: Leipzig children's first vs second score, where the second run is
# less than 8 months after the first. (The paper requires every gap between a
# child's runs to be under 8 months; on its data no child had a third run, so
# the two rules agree, but on D1 the paper's rule would drop every child whose
# third run came later.)
# `first = 2` pairs the second and third runs instead, at any gap
paper_retest_data <- \(coretask_scores, first = 1, max_age_gap = if (first == 1) 8/12 else Inf) {
  retest_wide <- coretask_scores |>
    filter(site_label == "mpieva-de", run_number %in% c(first, first + 1)) |>
    mutate(run_number = run_number - first + 1) |>
    group_by(user_id, item_task) |>
    filter(any(run_number == 1), any(run_number == 2 & age_gap < max_age_gap)) |>
    ungroup() |>
    # excluded by hand in the paper
    filter(!(user_id == "2PAOjnbMxeLxztp2wtuR" & item_task %in% c("trog", "vocab"))) |>
    group_by(user_id, item_task) |>
    mutate(mean_age = mean(age), mean_age_gap = mean(age_gap, na.rm = TRUE)) |>
    ungroup() |>
    select(task_category, task, item_task, user_id, mean_age, mean_age_gap, run_number, score) |>
    pivot_wider(names_from = run_number, values_from = score, names_prefix = "run_")
  trt <- retest_wide |>
    summarise(test_retest_r = cor(run_1, run_2, use = "complete.obs"), n = n(),
              .by = c(task_category, task, item_task))
  list(retest_wide = retest_wide, trt = trt)
}

paper_retest_figure <- \(retest) {
  ggplot(retest$retest_wide, aes(run_1, run_2, colour = mean_age)) +
    facet_nested_wrap(vars(task_category, task), scales = "free", axes = "x",
                      nest_line = element_line(), solo_line = TRUE) +
    geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = "dotted") +
    geom_point(alpha = 0.5, size = 1) +
    geom_smooth(method = "lm", formula = y ~ x, colour = "grey40", linewidth = 0.6) +
    geom_label(data = retest$trt, inherit.aes = FALSE,
               aes(label = sprintf("r = %.2f", test_retest_r)),
               x = -Inf, y = Inf, hjust = "inward", vjust = "inward",
               size = 3, colour = "grey30", linewidth = 0) +
    geom_label(data = retest$trt, inherit.aes = FALSE,
               aes(label = sprintf("N = %s", n)),
               x = Inf, y = -Inf, hjust = "inward", vjust = "inward",
               size = 3, colour = "grey30", linewidth = 0) +
    scale_colour_viridis_b(limits = c(5, 13), end = 0.95) +
    guides(colour = guide_coloursteps()) +
    labs(x = "Score 1", y = "Score 2", colour = "Age (years)") +
    theme(legend.position = "bottom", aspect.ratio = 1)
}
