# where Same and Different's 2PL gain over Rasch comes from, and which classes
# of match-block items need their own slope (review of 2026-11-25;
# CALIBRATION_PLAN.md, "Model selection")
# usage: Rscript 03_summaries/calibration/sds_slopes.R
#
# Refits each calibration's SDS scalar multigroup model on the items every
# dataset shares (the fit selection compares) with slopes constrained equal
# within classes of items: one class is equivalent to the Rasch model, one per
# item is the 2PL. The refits start from the stored 2PL model's parameter
# table, so data, groups, guessing floors, priors and the scalar constraints
# are the same; the one- and per-item-class refits reproduce the stored Rasch
# and 2PL log-likelihoods.
#
# Match-block item classes are every distinct partition defined by a subset of
# the features below; the same and dimensions blocks always have a slope each.
# Each partition is fit on N1's data, on two random halves of its children
# (to check that the ranking isn't an artefact of searching on one sample), and
# on N0's data. Writes calibration/stage1b/metrics/sds_slope_classes.csv and
# sds_slopes.csv.

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(levantemodels)
  library(mirt)
})

set.seed(20261125)

# match items are named sds_<k>match_choice<j>_<m>m<n>n: the j-th pick of a
# k-pick trial, after m new matches and n new non-matches. A pick that repeats
# an earlier one counts as neither, so j - 1 - m - n earlier picks were repeats
# (recode_sds() in levantemodels)
match_features <- \(items) {
  parts <- str_match(items, "sds_(\\d)match_choice(\\d+)_(\\d+)m(\\d+)n")
  k <- as.integer(parts[, 2]); j <- as.integer(parts[, 3])
  m <- as.integer(parts[, 4]); n <- as.integer(parts[, 5])
  tibble(item = items,
         first = j == 1,
         nonmatch_before = n > 0,
         repeat_before = j - 1 - m - n > 0,
         error_before = n > 0 | j - 1 - m - n > 0,
         set_size = k,
         last = j == k,
         matches_2plus = m >= 2)
}
feature_names <- c("first", "nonmatch_before", "repeat_before", "error_before",
                   "set_size", "last", "matches_2plus")

block_of <- \(items) case_when(str_detect(items, "dimensions") ~ "dimensions",
                               str_detect(items, "_same_") ~ "same",
                               .default = "match")

# every distinct partition of the match items defined by a subset of the
# features, named by the smallest subset defining it; plus Rasch and the 2PL
partitions <- \(items) {
  feats <- match_features(items[block_of(items) == "match"])
  subsets <- map(0:length(feature_names), \(n) combn(feature_names, n, simplify = FALSE)) |>
    list_flatten()
  schemes <- map(subsets, \(s) {
    match_class <- if (length(s) == 0) rep("match", nrow(feats)) else
      paste("match", do.call(paste, c(map(s, \(f) paste0(f, "=", feats[[f]])), sep = ",")))
    classes <- set_names(block_of(items), items)
    classes[feats$item] <- match_class
    list(name = if (length(s) == 0) "block" else paste("block +", paste(s, collapse = " + ")),
         classes = classes,
         key = paste(as.integer(factor(classes, levels = unique(classes))), collapse = "."))
  })
  # keep the first (smallest) subset defining each partition
  schemes <- schemes[!duplicated(map_chr(schemes, "key"))]
  c(list(list(name = "rasch", classes = set_names(rep("all", length(items)), items)),
         list(name = "2pl", classes = set_names(items, items))),
    schemes)
}

# the stored model's parameter table, for a sample of its runs: presentations
# with a single response category in the sample are dropped, and the rest keep
# the stored values, estimation flags, bounds and priors
sample_pars <- \(rec, rows) {
  dat <- rec@data[rows, , drop = FALSE]
  group <- factor(rec@groups[rows], levels = rec@group_names)
  keep <- apply(dat, 2, \(x) n_distinct(na.omit(x)) > 1)
  dat <- dat[, keep, drop = FALSE]
  stored <- model_vals(rec)
  vals <- multipleGroup(dat, model = 1, group = group, itemtype = "2PL", pars = "values")
  # overwrite in place: mirt needs the table's columns as it generated them
  idx <- match(paste(vals$group, vals$item, vals$name), paste(stored$group, stored$item, stored$name))
  stopifnot("parameters missing from the stored model" = !anyNA(idx))
  for (col in c("value", "lbound", "ubound", "est", "prior.type", "prior_1", "prior_2")) {
    vals[[col]] <- stored[[col]][idx]
  }
  list(data = dat, group = group, vals = vals)
}

fit_classes <- \(s, classes) {
  vals <- s$vals
  base <- str_remove(vals$item, "-\\d+$")
  vals$value[vals$name == "a1"] <- 1
  # intercepts shared by an item's presentations and groups (scalar); slopes
  # shared within a class
  constrain <- c(split(vals$parnum[vals$name == "d"], base[vals$name == "d"]),
                 split(vals$parnum[vals$name == "a1"], classes[base[vals$name == "a1"]])) |>
    unname()
  multipleGroup(s$data, model = 1, group = s$group, itemtype = "2PL", pars = vals,
                constrain = constrain, verbose = FALSE)
}

read_overlap_2pl <- \(stage) {
  read_rds(here("calibration", stage, "02_scoring_outputs", "model_registry", "sds",
                "multigroup_dataset", "overlap_items", "sds_2pl_f1_scalar.rds"))
}

# the samples: N1's data, two halves of its children (within each dataset),
# and N0's data
n1 <- read_overlap_2pl("stage1b")
children <- read_rds(here("calibration/stage1b/01_fetched_data/run_data.rds")) |>
  distinct(run_id, user_id)
half <- tibble(run_id = n1@runs, group = n1@groups) |>
  left_join(children, by = "run_id") |>
  mutate(user_id = coalesce(user_id, run_id)) |>
  distinct(group, user_id) |>
  mutate(half = sample(rep_len(c("A", "B"), n())), .by = group)
run_half <- tibble(run_id = n1@runs, group = n1@groups) |>
  left_join(children, by = "run_id") |>
  mutate(user_id = coalesce(user_id, run_id)) |>
  left_join(half, by = c("group", "user_id")) |>
  pull(half)
n0 <- read_overlap_2pl("stage1a")
samples <- list(
  list(sample = "N1", rec = n1, rows = seq_along(n1@runs)),
  list(sample = "N1, half A", rec = n1, rows = which(run_half == "A")),
  list(sample = "N1, half B", rec = n1, rows = which(run_half == "B")),
  list(sample = "N0", rec = n0, rows = seq_along(n0@runs)))

# each sample's fits run in parallel and are kept in calibration/cache/ (delete
# a sample's file to refit it)
cache_dir <- here("calibration/cache/sds_slopes")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
results <- map(samples, \(s) {
  cache_file <- file.path(cache_dir, paste0(make.names(s$sample), ".rds"))
  if (file.exists(cache_file)) return(read_rds(cache_file))
  items <- unique(str_remove(colnames(s$rec@data), "-\\d+$"))
  sp <- sample_pars(s$rec, s$rows)
  message(s$sample, ": ", length(partitions(items)), " partitions")
  res <- parallel::mclapply(partitions(items), \(p) {
    mod <- fit_classes(sp, p$classes)
    slopes <- coef(mod, simplify = TRUE)[[1]]$items[, "a1"] |>
      enframe("column", "a1") |>
      mutate(item = str_remove(column, "-\\d+$"), class = p$classes[item]) |>
      distinct(item, class, a1)
    list(fit = tibble(sample = s$sample, scheme = p$name, n_classes = n_distinct(p$classes),
                      n_items = length(items), n_runs = length(s$rows),
                      logLik = extract.mirt(mod, "logLik"), BIC = extract.mirt(mod, "BIC")),
         slopes = slopes |> mutate(sample = s$sample, scheme = p$name, .before = 1))
  }, mc.cores = 8)
  failed <- map_lgl(res, \(r) inherits(r, "try-error"))
  if (any(failed)) stop(s$sample, ": ", sum(failed), " fits failed: ", res[[which(failed)[1]]])
  write_rds(res, cache_file)
  res
}) |> list_flatten()

fits <- map(results, "fit") |> list_rbind() |>
  mutate(share_of_gain = (logLik - logLik[scheme == "rasch"]) /
           (logLik[scheme == "2pl"] - logLik[scheme == "rasch"]),
         delta_bic = BIC - min(BIC), rank = rank(BIC), .by = sample)
out <- here("calibration/stage1b/metrics")
write_csv(fits, file.path(out, "sds_slope_classes.csv"))
write_csv(map(results, "slopes") |> list_rbind(), file.path(out, "sds_slopes.csv"))
