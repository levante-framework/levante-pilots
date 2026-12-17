# metrics for one calibration (see CALIBRATION_PLAN.md, "Notation" and "Metrics")
# usage: Rscript 03_summaries/calibration/metrics.R <stage>
# reads calibration/<stage>/ and writes tidy tables to calibration/<stage>/metrics/.
# The calibration's selected models score every data sample (D0, D1), so each
# psychometric table has one row set per condition calibration->data. Run the
# calibrations in order (stage0, stage1a, stage1b, stage1b_linked,
# stage2a_added), since score changes compare with the earlier calibrations'
# scores on the same data.

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(mirt)
  library(levantemodels)
})
source(here("calibration/stages.R"))

stage <- commandArgs(trailingOnly = TRUE)[1]
# calibration label of each stage directory; stage0_local is R0 with the tasks
# paper's inputs, kept to check the metrics against the paper. N1L is N1 on R0's
# scale (calibration/link_scale.R), and A2 is N1L with D2's datasets added as
# groups (calibration/add_groups.R). A3 is A2 with parameters for the items it
# lacks, estimated from D3r (calibration/add_items.R)
calibrations <- c(stage0 = "R0", stage1a = "N0", stage1b = "N1", stage1b_linked = "N1L",
                  stage2a_added = "A2", stage2b_items = "A3", stage2a = "N2", stage2b = "N3")
stopifnot("usage: metrics.R <stage>" = stage %in% c("stage0_local", names(calibrations)))
stage_exists <- \(s) dir.exists(here("calibration", s, "02_scoring_outputs"))
# data samples, each the scoring-ready data of the stage fit on it (new pipeline)
samples <- c(D0 = "stage1a", D1 = "stage1b") |> keep(\(s) file.exists(here("calibration", s, "01_fetched_data", "task_data_nested.rds")))
# a stage that adds groups (stages.R) is also scored on the data they come from,
# under its own models and under its base calibration's
added_from <- stages[[stage]]$data_stage
if (!is.null(added_from)) {
  added_data <- c(stage2a = "D2", stage2b = "D3", stage2b_1215 = "D3r")[[added_from]]
  samples[[added_data]] <- added_from
}
# earlier calibrations to compare with on the same data
compare_stages <- names(calibrations)[seq_len(match(stage, names(calibrations), nomatch = 1) - 1)] |>
  keep(stage_exists)
# whether the stage was fit on its own data (stage0 only rescores)
fitted <- stage == "stage0_local" || file.exists(here("calibration", stage, "02_scoring_outputs", "mod_selection.rds"))

min_age <- 5           # years
max_age <- 13          # years
min_retest_gap <- 2/12 # years: a run this soon after the previous one is dropped
max_retest_gap <- 8/12 # years
min_retest_pairs <- 20
min_age_runs <- 20     # first runs needed for a task x dataset's age relation
min_q3_pairs <- 50     # co-responses needed for an item pair's Q3 (and the mean Q3)
min_q3_flag <- 200     # co-responses needed for a pair to be flagged

stage_file <- \(s, ...) here("calibration", s, ...)
out_dir <- stage_file(stage, "metrics")
dir.create(out_dir, showWarnings = FALSE)
write_metric <- \(df, name) write_csv(df, file.path(out_dir, paste0(name, ".csv")))

# production v2_4 selection, used for stage0_local (whose mods_best.rds predates
# multigroup_dataset models)
v2_4_selection <- tribble(
  ~task,    ~model_set,           ~itemtype, ~invariance,
  "hf",     "multigroup_dataset", "rasch",   "scalar",
  "math",   "multigroup_dataset", "rasch",   "scalar",
  "matrix", "multigroup_dataset", "rasch",   "scalar",
  "mg",     "multigroup_dataset", "rasch",   "scalar",
  "mrot",   "multigroup_dataset", "2pl",     "scalar",
  "sds",    "multigroup_dataset", "rasch",   "scalar",
  "tom",    "multigroup_dataset", "2pl",     "scalar",
  "trog",   "multigroup_dataset", "rasch",   "scalar",
  "vocab",  "by_language",        "rasch",   "",
  "pa",     "by_language",        "rasch",   "",
  "swr",    "by_language",        "rasch",   ""
)

# ---- loading ----

registry_dir <- \(s) stage_file(s, "02_scoring_outputs", "model_registry")

# selected model per task (one row per task x subset)
read_selection <- \(s) {
  best_file <- stage_file(s, "02_scoring_outputs", "mods_best.rds")
  best <- if (file.exists(best_file)) read_rds(best_file)
  if (!is.null(best) && "differs_from_v2_4" %in% names(best)) {
    best |> select(task, model_set, subset, itemtype, nfact, invariance)
  } else {
    # by_language subsets are whatever languages the registry has
    v2_4_selection |>
      mutate(nfact = "f1") |>
      left_join(list.files(registry_dir(s), recursive = TRUE) |>
                  str_split_fixed("/", 4) |> as_tibble(.name_repair = \(n) c("task", "model_set", "subset", "file")) |>
                  distinct(task, model_set, subset) |>
                  filter(subset != "overlap_items"),
                by = c("task", "model_set"))
  }
}

model_path <- \(s, task, model_set, subset, itemtype, nfact, invariance) {
  file <- paste(c(task, itemtype, nfact, if (invariance != "") invariance), collapse = "_")
  file.path(registry_dir(s), task, model_set, subset, paste0(file, ".rds"))
}

read_selected_models <- \(s) {
  read_selection(s) |>
    mutate(path = pmap_chr(list(s, task, model_set, subset, itemtype, nfact, invariance), model_path),
           mod_rec = map(path, read_rds))
}

# runs of the stage with dataset and age, numbered within child x task as in the
# tasks paper: drop runs outside the age window and runs within
# min_retest_gap of the previous run
read_runs <- \(s) {
  read_rds(stage_file(s, "01_fetched_data", "runs_filtered_trials.rds")) |>
    select(dataset, task_id, user_id, run_id, age, adaptive, corpus, time_started)
}

# (numbered within task_id too, since a few runs carry another task's items)
number_runs <- \(scores_runs) {
  scores_runs |>
    filter(!is.na(age), age >= min_age, age <= max_age) |>
    arrange(user_id, task_id, task, time_started) |>
    mutate(gap_prelim = age - lag(age), .by = c(user_id, task_id, task)) |>
    filter(is.na(gap_prelim) | gap_prelim >= min_retest_gap) |>
    mutate(run_number = row_number(), age_gap = age - lag(age),
           .by = c(user_id, task_id, task)) |>
    select(-gap_prelim)
}

# registry scores of the selected models, one row per run
read_selected_scores <- \(s) {
  read_rds(stage_file(s, "02_scoring_outputs", "scores", "registry_scores.rds")) |>
    semi_join(read_selection(s),
              by = c("task", "model_set", "subset", "itemtype", "nfact", "invariance")) |>
    select(task, run_id, score = ability, se)
}

# ---- psychometrics (metric 3) ----

# var(theta) / (var(theta) + mean(SE^2)), per dataset and pooled
reliability <- \(scores) {
  bind_rows(scores, scores |> mutate(dataset = "all")) |>
    summarise(n = n(), rxx = var(score) / (var(score) + mean(se^2)),
              .by = c(task, dataset))
}

# score ~ age on each child's first run in the age window
age_relation <- \(scores_runs) {
  first_runs <- scores_runs |> filter(run_number == 1)
  bind_rows(first_runs, first_runs |> mutate(dataset = "all")) |>
    filter(n() >= min_age_runs, .by = c(task, dataset)) |>
    nest(data = -c(task, dataset)) |>
    mutate(stats = map(data, \(d) {
      ct <- cor.test(d$score, d$age)
      tibble(n = nrow(d), n_under6 = sum(d$age < 6),
             age_min = min(d$age), age_max = max(d$age),
             r = unname(ct$estimate), r_low = ct$conf.int[1], r_high = ct$conf.int[2],
             slope = unname(coef(lm(score ~ age, data = d))["age"]))
    })) |>
    select(-data) |>
    unnest(stats)
}

# retest pairs, overall and by form: a child's first and second runs at most
# max_retest_gap apart, and second and third runs at any gap (later waves)
retest <- \(scores_runs) {
  runs <- scores_runs |>
    # Stories' "cat-test" corpus is flagged adaptive but gives 3 random stories
    mutate(form = case_when(task_id == "theory-of-mind" & corpus %in% "theory-of-mind-item-bank-cat-test" ~ "3-story",
                            adaptive ~ "CAT",
                            TRUE ~ "fixed")) |>
    select(task, task_id, dataset, user_id, run_number, score, form, age_gap)
  pair_runs <- \(first, max_gap) {
    runs |>
      filter(run_number %in% c(first, first + 1)) |>
      mutate(run_number = run_number - first + 1) |>
      pivot_wider(names_from = run_number, values_from = c(score, form, age_gap)) |>
      filter(!is.na(score_1), !is.na(score_2), age_gap_2 <= max_gap) |>
      mutate(pair = glue::glue("runs {first}-{first + 1}"), forms = paste(form_1, form_2, sep = "-"))
  }
  pairs <- bind_rows(pair_runs(1, max_retest_gap), pair_runs(2, Inf))
  bind_rows(pairs |> mutate(forms = "all"), pairs) |>
    summarise(n_pairs = n(), r = if (n() > 2) cor(score_1, score_2) else NA,
              rho = if (n() > 2) cor(score_1, score_2, method = "spearman") else NA,
              gap_months = median(age_gap_2) * 12,
              .by = c(task, dataset, pair, forms)) |>
    filter(n_pairs >= min_retest_pairs) |>
    # Fisher-z 95% CI
    mutate(r_low = tanh(atanh(r) - 1.96 / sqrt(n_pairs - 3)),
           r_high = tanh(atanh(r) + 1.96 / sqrt(n_pairs - 3)),
           .after = r)
}

psychometrics <- \(scores, runs) {
  scores <- scores |> filter(is.finite(score), is.finite(se))
  scores_runs <- scores |> inner_join(runs, by = "run_id") |> number_runs()
  list(reliability = reliability(scores |> inner_join(runs |> select(run_id, dataset), by = "run_id")),
       age = age_relation(scores_runs),
       retest = retest(scores_runs))
}

# ---- scoring the data samples ----

# score a data sample's trials with the selected models. A calibration without
# H&F v2 items (R0) scores v2 mixed trials with the v1 items, as production does
sample_scores <- \(mods, sample_stage) {
  task_data <- read_rds(stage_file(sample_stage, "01_fetched_data", "task_data_nested.rds")) |>
    filter(item_task %in% mods$task)
  pmap(task_data, \(item_task, team, dataset, language, data) {
    mod <- mods |> filter(task == item_task,
                          model_set != "by_language" | subset == language)
    if (nrow(mod) == 0) return(NULL)
    mod_rec <- mod$mod_rec[[1]]
    spec <- mod |> select(model_set, subset, itemtype, nfact, invariance) |> as.list() |>
      c(redivis_source = stage)
    trials <- data |> mutate(dataset = dataset)
    if (item_task == "hf" && !any(grepl("_v2_", items(mod_rec)))) {
      trials <- trials |> mutate(item_uid = str_remove(item_uid, "_v2_[0-9]+ms$"))
    }
    model_items <- str_remove(items(mod_rec), "-\\d+$")
    suppressMessages(score_irt(trials, spec, mod_rec)) |>
      select(run_id, score, se = score_se) |>
      mutate(task = item_task, dataset = dataset,
             trials_in_model = mean(trials$item_uid %in% model_items))
  }) |>
    list_rbind()
}

# saved sample scores of a calibration (gitignored, with its other outputs)
sample_scores_file <- \(s) stage_file(s, "02_scoring_outputs", "scores", "sample_scores.rds")

# the items of a data sample, with whether the calibration's model has
# parameters for each (H&F v2 items mapped to v1 for R0, as in sample_scores)
item_coverage <- \(mods, sample_stage) {
  task_data <- read_rds(stage_file(sample_stage, "01_fetched_data", "task_data_nested.rds")) |>
    filter(item_task %in% mods$task)
  pmap(task_data, \(item_task, team, dataset, language, data) {
    mod <- mods |> filter(task == item_task,
                          model_set != "by_language" | subset == language)
    model_items <- if (nrow(mod) > 0) unique(str_remove(items(mod$mod_rec[[1]]), "-\\d+$")) else character()
    uids <- as.character(data$item_uid)
    if (item_task == "hf" && nrow(mod) > 0 && !any(grepl("_v2_", model_items))) {
      uids <- str_remove(uids, "_v2_[0-9]+ms$")
    }
    tibble(item_uid = uids) |>
      count(item_uid, name = "n_trials") |>
      mutate(task = item_task, dataset = dataset, language = language,
             by_language = nrow(mod) > 0 && mod$model_set == "by_language",
             has_model = nrow(mod) > 0, in_model = item_uid %in% model_items, .before = 1)
  }) |>
    list_rbind()
}

# the data a calibration was fit on (R0's is the paper's inputs; a stage built
# on another, by linking or adding groups, has its base's item parameters,
# following the chain, e.g. A2 -> N1L -> N1)
fit_stage <- \(s) {
  if (s == "stage0") return("stage0_local")
  base <- stages[[s]]$base_stage
  if (is.null(base)) s else fit_stage(base)
}

# why an item in the scored data has no parameters: whether it was in the
# calibration's fit data at all, and whether its responses varied there (items
# with one response value are dropped before fitting)
missing_reasons <- \(items_cov, s) {
  fit <- read_rds(stage_file(fit_stage(s), "01_fetched_data", "task_data_nested.rds")) |>
    unnest(data) |>
    mutate(item_uid = as.character(item_uid))
  by_task <- fit |> summarise(fit_trials = n(), fit_values = n_distinct(correct), .by = c(item_task, item_uid))
  by_lang <- fit |> summarise(fit_trials = n(), fit_values = n_distinct(correct), .by = c(item_task, language, item_uid))
  missing <- items_cov |> filter(has_model, !in_model)
  bind_rows(
    missing |> filter(!by_language) |> left_join(by_task, by = c("task" = "item_task", "item_uid")),
    missing |> filter(by_language) |> left_join(by_lang, by = c("task" = "item_task", "language", "item_uid"))
  ) |>
    mutate(reason = case_when(is.na(fit_trials) ~ "not in the fit data",
                              fit_values < 2 ~ "no response variance in the fit data",
                              TRUE ~ "other"))
}

# distinct items (and item-instance columns) in each selected model
model_items <- \(mods) {
  mods |>
    transmute(task, subset,
              n_items = map_int(mod_rec, \(r) n_distinct(str_remove(items(r), "-\\d+$"))),
              n_columns = map_int(mod_rec, \(r) length(items(r))))
}

# ---- fit ----

model_fit <- \(s) {
  tibble(path = list.files(registry_dir(s), recursive = TRUE)) |>
    separate_wider_delim(path, "/", names = c("task", "model_set", "subset", "file"),
                         cols_remove = FALSE) |>
    mutate(fit = map(path, \(p) {
      f <- read_rds(file.path(registry_dir(s), p))@fit
      tibble(logLik = f$logLik, AIC = f$AIC, BIC = f$BIC, SABIC = f$SABIC,
             converged = f$converged %||% NA, iterations = f$iterations %||% NA)
    })) |>
    unnest(fit) |>
    mutate(finite = is.finite(logLik) & is.finite(BIC)) |>
    select(-path)
}

# per-group single-group models of a ModelRecord
group_models <- \(mod_rec) {
  mod <- model_from_record(mod_rec)
  if (model_class(mod_rec) == "MultipleGroupClass") multigroup_extract_groups(mod) else list(all = mod)
}

# infit and person fit for every selected model; Q3 only for multigroup models
# (by-language swr has hundreds of items, and Q3 grows with items squared).
# M2 and PV_Q1 are left out: too slow for routine runs
item_person_fit <- \(mods) {
  mods |>
    mutate(stats = map2(mod_rec, model_set, \(mod_rec, model_set) {
      subs <- group_models(mod_rec)
      items <- multigroup_itemfit(subs, "infit")
      q3 <- if (model_set != "by_language") {
        imap(subs, \(m, g) {
          resp <- !is.na(m@Data$data)
          co <- crossprod(resp)
          q <- suppressMessages(residuals(m, type = "Q3", verbose = FALSE))
          keep <- upper.tri(q) & co >= min_q3_pairs & !is.na(q)
          tibble(group = g, item_1 = rownames(q)[row(q)[keep]], item_2 = colnames(q)[col(q)[keep]],
                 q3 = q[keep], n = co[keep])
        }) |> list_rbind() |>
          mutate(q3_dev = q3 - mean(q3), .by = group)
      }
      persons <- imap(subs, \(m, g) {
        tibble(group = g, Zh = personfit(m)$Zh)
      }) |> list_rbind()
      list(items = items, q3 = q3, persons = persons)
    }))
}

# ---- scale and item health ----

group_pars <- \(mods) {
  mods |>
    mutate(pars = map(mod_rec, \(r) {
      model_vals(r) |>
        filter(name %in% c("MEAN_1", "COV_11")) |>
        select(group, name, value) |>
        pivot_wider(names_from = name, values_from = value) |>
        mutate(reference = group == r@group_names[1])
    })) |>
    select(task, subset, pars) |>
    unnest(pars) |>
    rename(mean = MEAN_1, var = COV_11)
}

selected_coefs <- \(s) {
  read_rds(stage_file(s, "02_scoring_outputs", "all_coefs.rds")) |>
    semi_join(read_selection(s),
              by = c("task", "model_set", "subset", "itemtype", "nfact", "invariance"))
}

# item parameters per task x subset (scalar models share them across groups)
item_pars <- \(coefs) {
  coefs |>
    summarise(a1 = first(a1), d = first(d), difficulty = first(difficulty),
              n_responses = sum(n_responses), .by = c(task, subset, item))
}

shared_items <- \(s, mods) {
  mods |>
    filter(model_set != "by_language") |>
    mutate(n_items = map_int(mod_rec, \(r) length(items(r))),
           n_shared = pmap_int(list(task, model_set, itemtype, nfact, invariance),
                               \(...) {
      p <- model_path(s, ..1, ..2, "overlap_items", ..3, ..4, ..5)
      if (file.exists(p)) length(items(read_rds(p))) else NA_integer_
    })) |>
    select(task, n_items, n_shared)
}

# runs answering every item correctly or every item incorrectly
floor_ceiling <- \(s) {
  read_rds(stage_file(s, "01_fetched_data", "task_data_nested.rds")) |>
    unnest(data) |>
    rename(task = item_task) |>
    summarise(prop_correct = mean(correct), .by = c(task, dataset, run_id)) |>
    summarise(n_runs = n(), floor = mean(prop_correct == 0), ceiling = mean(prop_correct == 1),
              .by = c(task, dataset))
}

# ---- counts ----

counts <- \(s) {
  run_ex <- read_rds(stage_file(s, "01_fetched_data", "run_exclusions.rds"))
  final <- read_rds(stage_file(s, "01_fetched_data", "task_data_nested.rds")) |>
    unnest(data) |>
    select(item_task, dataset, task_id, run_id, item_uid)
  # task_id -> item_task by majority (a few trials carry another task's items)
  task_map <- final |> count(task_id, item_task) |> slice_max(n, by = task_id) |>
    select(task_id, task = item_task)
  trials <- read_rds(stage_file(s, "01_fetched_data", "trial_data.rds")) |>
    select(run_id, item_uid)
  prelim <- read_rds(stage_file(s, "01_fetched_data", "trials_prelim.rds")) |>
    select(run_id, item_uid)
  runs <- run_ex |>
    inner_join(task_map, by = "task_id") |>
    mutate(after_run_ex = !ex_empty & !ex_no_item_uid & !ex_straightlining &
             !ex_few_trials & !ex_incomplete & !ex_buggy & !is.na(ex_duplicate) & !ex_duplicate,
           after_few_valid = after_run_ex & !is.na(ex_few_valid_trials) & !ex_few_valid_trials)
  count_step <- \(step, run_ids, trial_df) {
    trial_df |>
      inner_join(runs |> filter(run_id %in% run_ids) |> select(run_id, task, dataset), by = "run_id") |>
      summarise(runs = n_distinct(run_id), trials = n(), items = n_distinct(item_uid, na.rm = TRUE),
                .by = c(task, dataset)) |>
      mutate(step = step)
  }
  bind_rows(
    count_step("raw", runs$run_id, prelim),
    count_step("run exclusions", runs$run_id[runs$after_run_ex], trials),
    count_step("few valid trials", runs$run_id[runs$after_few_valid], trials),
    final |>
      rename(task = item_task) |>
      summarise(runs = n_distinct(run_id), trials = n(), items = n_distinct(item_uid),
                .by = c(task, dataset)) |>
      mutate(step = "RT filter + item exclusions")
  ) |>
    relocate(step, .after = dataset)
}

# ---- run ----

mods <- read_selected_models(stage)

if (fitted) {
  message("counts")
  write_metric(counts(stage), "counts")
  write_metric(floor_ceiling(stage), "floor_ceiling")
}

message("selection")
write_metric(mods |> select(task, model_set, subset, itemtype, nfact, invariance), "selection")
sel_file <- stage_file(stage, "02_scoring_outputs", "mod_selection.rds")
if (file.exists(sel_file)) write_metric(read_rds(sel_file), "selection_bic")

message("psychometrics")
bind_conditions <- \(psy_list) {
  names(psy_list[[1]]) |>
    set_names() |>
    map(\(metric) imap(psy_list, \(psy, data) psy[[metric]] |> mutate(data = data, .before = 1)) |> list_rbind())
}
if (stage == "stage0_local") {
  # R0 on the paper's inputs: its own registry scores
  psy <- list(`D0 (paper)` = psychometrics(read_selected_scores(stage), read_runs(stage)))
} else {
  scored <- imap(samples, \(sample_stage, data) sample_scores(mods, sample_stage) |> mutate(data = data))
  dir.create(dirname(sample_scores_file(stage)), showWarnings = FALSE)
  write_rds(list_rbind(scored), sample_scores_file(stage), compress = "gz")
  psy <- imap(samples, \(sample_stage, data) {
    psychometrics(scored[[data]] |> select(task, run_id, score, se), read_runs(sample_stage))
  })
  # runs with no item in the model get no score
  write_metric(list_rbind(scored) |>
                 summarise(trials_in_model = first(trials_in_model), n_runs = n(),
                           n_unscored = sum(!is.finite(score)), .by = c(data, task, dataset)),
               "coverage")
  # items in the scored data without parameters in the model
  items_cov <- imap(samples, \(sample_stage, data) item_coverage(mods, sample_stage) |> mutate(data = data, .before = 1)) |>
    list_rbind()
  write_metric(items_cov |>
                 summarise(n_items = n(), n_missing = sum(!in_model), trials = sum(n_trials),
                           trials_missing = sum(n_trials[!in_model]),
                           .by = c(data, task, dataset, has_model)),
               "item_coverage")
  write_metric(missing_reasons(items_cov, stage) |> arrange(data, task, desc(n_trials)),
               "items_missing")
}
write_metric(model_items(mods), "model_items")
iwalk(bind_conditions(psy), \(df, name) write_metric(df, name))

# a stage that adds groups: scores of the data the groups come from, against
# the base calibration's scores of it (which puts datasets that aren't in a
# model under the pooled prior of its groups)
if (!is.null(added_from)) {
  message("added groups")
  base_scores <- sample_scores(read_selected_models(stages[[stage]]$base_stage), added_from)
  write_rds(base_scores, stage_file(stage, "02_scoring_outputs", "scores", "base_sample_scores.rds"),
            compress = "gz")
  added <- read_csv(stage_file(stage, "added_groups.csv"), show_col_types = FALSE) |>
    distinct(task, dataset = group) |>
    mutate(added = TRUE)
  write_metric(scored[[added_data]] |>
                 inner_join(base_scores |> select(task, run_id, score_base = score),
                            by = c("task", "run_id")) |>
                 filter(is.finite(score), is.finite(score_base)) |>
                 summarise(n = n(), r = cor(score, score_base),
                           mean_shift = mean(score - score_base),
                           sd_ratio = sd(score) / sd(score_base),
                           .by = c(task, dataset)) |>
                 left_join(added, by = c("task", "dataset")) |>
                 mutate(added = coalesce(added, FALSE)),
               "added_groups_shift")
}

# H&F reliability and age relation by form (v1 or v2 runs), per data sample
if (stage != "stage0_local") {
  hf_by_form <- imap(samples, \(sample_stage, data) {
    forms <- read_rds(stage_file(sample_stage, "01_fetched_data", "task_data_nested.rds")) |>
      filter(item_task == "hf") |>
      unnest(data) |>
      distinct(run_id, hf_form)
    hf_scores <- scored[[data]] |>
      filter(task == "hf", is.finite(score), is.finite(se)) |>
      inner_join(forms, by = "run_id")
    # each child's first run of each form, aged min_age-max_age (v2 runs are
    # mostly later waves, so a child's first run overall is rarely v2)
    first_runs <- hf_scores |>
      select(task, run_id, score, se, hf_form) |>
      inner_join(read_runs(sample_stage), by = "run_id") |>
      filter(!is.na(age), age >= min_age, age <= max_age) |>
      slice_min(time_started, n = 1, with_ties = FALSE, by = c(user_id, hf_form))
    reliability <- bind_rows(hf_scores, hf_scores |> mutate(dataset = "all")) |>
      summarise(n = n(), rxx = var(score) / (var(score) + mean(se^2)), sd = sd(score),
                .by = c(dataset, hf_form))
    age <- bind_rows(first_runs, first_runs |> mutate(dataset = "all")) |>
      summarise(n_age = n(), r_age = cor(score, age),
                r_age_low = tanh(atanh(r_age) - 1.96 / sqrt(n_age - 3)),
                r_age_high = tanh(atanh(r_age) + 1.96 / sqrt(n_age - 3)),
                .by = c(dataset, hf_form))
    left_join(reliability, age, by = c("dataset", "hf_form")) |> mutate(data = data, .before = 1)
  }) |>
    list_rbind()
  write_metric(hf_by_form |> filter(!is.na(hf_form)), "hf_by_form")
}

message("scale")
write_metric(group_pars(mods), "group_pars")
write_metric(shared_items(stage, mods), "shared_items")
coefs <- selected_coefs(stage)
write_metric(coefs |>
               summarise(n_items = n_distinct(item),
                         low_n = sum(n_responses < 100), extreme_d = sum(abs(d) > 8),
                         .by = c(task, subset, group)),
             "item_health")

if (length(compare_stages) > 0 && stage != "stage0_local") {
  message("change from ", paste(compare_stages, collapse = ", "))
  current <- read_rds(sample_scores_file(stage))
  # scores of the same runs under two calibrations, per data sample
  change_scores <- \(prev) {
    current |>
      inner_join(read_rds(sample_scores_file(prev)) |> select(data, task, run_id, score_prev = score),
                 by = c("data", "task", "run_id")) |>
      filter(is.finite(score), is.finite(score_prev)) |>
      (\(d) bind_rows(d, d |> mutate(dataset = "all")))() |>
      summarise(n = n(), r = cor(score, score_prev),
                mean_shift = mean(score - score_prev),
                sd_ratio = sd(score) / sd(score_prev),
                .by = c(data, task, dataset)) |>
      mutate(vs = calibrations[[prev]], .before = 1)
  }
  # parameters of the items both calibrations have
  item_pairs <- \(prev) {
    item_pars(coefs) |>
      inner_join(item_pars(selected_coefs(prev)),
                 by = c("task", "subset", "item"), suffix = c("", "_prev")) |>
      mutate(vs = calibrations[[prev]], .before = 1)
  }
  pairs <- map(compare_stages, item_pairs) |> list_rbind()
  # the mean shift is mostly the scale's origin moving; the shift relative to
  # it is how much items move against each other
  change_items <- pairs |>
    mutate(shift = difficulty - difficulty_prev) |>
    summarise(n_items = n(), r_difficulty = cor(difficulty, difficulty_prev),
              mean_shift = mean(shift),
              median_abs_rel_shift = median(abs(shift - mean(shift))),
              moved = sum(abs(shift - mean(shift)) > 0.5),
              r_slope = if (sd(a1) > 0 && sd(a1_prev) > 0) cor(a1, a1_prev) else NA,
              .by = c(vs, task, subset))
  write_metric(map(compare_stages, change_scores) |> list_rbind(), "change_scores")
  write_metric(change_items, "change_items")
  write_metric(pairs, "item_pairs")
}

message("fit")
write_metric(model_fit(stage), "fit_models")
fits <- item_person_fit(mods)
unnest_fit <- \(part) fits |> select(task, subset, itemtype, stats) |>
  mutate(stats = map(stats, part)) |> unnest(stats)
write_metric(unnest_fit("items"), "fit_items")
# a pair is flagged only with enough co-responses that sampling error (about
# .14 at 50, .07 at 200) is well under the .2 threshold (decided 2026-11-24)
q3_flagged <- \(q3) abs(q3$q3_dev) > .2 & q3$n >= min_q3_flag
write_metric(unnest_fit("q3") |> filter(q3_flagged(pick(everything()))), "fit_q3_flagged")
write_metric(unnest_fit("q3") |>
               summarise(n_pairs = n(), n_flagged = sum(q3_flagged(pick(everything()))), mean_q3 = mean(q3),
                         .by = c(task, subset, group)),
             "fit_q3")
write_metric(unnest_fit("persons") |>
               summarise(n = n(), finite = mean(is.finite(Zh)),
                         aberrant = mean(Zh < -2, na.rm = TRUE),
                         .by = c(task, subset, group)),
             "fit_persons")

message("done: ", out_dir)
