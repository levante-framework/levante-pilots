# the tasks paper's inputs as flat tables, for the Redivis dataset
# levante-paper-tasks (sourced by upload_paper_inputs.R)
#
# Each input file is one or more tables. Nested columns are unnested into long
# tables: task_data_nested's trials into `trials`, mod_subgroup_stats' rxx into
# `subgroup_rxx`, and each of mod_stats' list columns into its own table. Every
# table has a row_order column, since Redivis doesn't keep row order, and the
# dataset's `schema` table records each column's R class, since the round trip
# through parquet doesn't keep them all (integer vs double, POSIXct time zone).
# The tasks paper rebuilds the files' objects from the tables (its inputs.R);
# keep the two in step when changing the tables.

paper_files <- c(
  run_exclusions       = "01_fetched_data/run_exclusions.rds",
  runs_filtered_trials = "01_fetched_data/runs_filtered_trials.rds",
  task_data_nested     = "01_fetched_data/task_data_nested.rds",
  child_subgroups      = "01_fetched_data/child_subgroups.rds",
  item_counts          = "01_fetched_data/item_counts.rds",
  item_exclusions      = "01_fetched_data/item_exclusions.rds",
  all_coefs            = "02_scoring_outputs/all_coefs.rds",
  mod_stats            = "02_scoring_outputs/mod_stats.rds",
  mod_subgroup_stats   = "02_scoring_outputs/mod_subgroup_stats.rds",
  mod_subgroup_bic     = "02_scoring_outputs/mod_subgroup_bic.rds",
  registry_scores      = "02_scoring_outputs/scores/registry_scores.rds",
  scores_custom        = "02_scoring_outputs/scores/scores_custom.rds",
  scores_mefs          = "02_scoring_outputs/scores/scores_mefs.rds"
)
flat_files <- c("run_exclusions", "runs_filtered_trials", "all_coefs",
                "registry_scores", "scores_custom", "scores_mefs", "mod_subgroup_bic",
                "child_subgroups", "item_counts", "item_exclusions")
mod_stats_lists <- c("overlap_bic", "scalar_rxx", "lang_bic", "lang_rxx")

add_order <- \(df) dplyr::mutate(df, row_order = seq_len(dplyr::n()), .before = 1)

# named list of objects (names as in paper_files) -> named list of tables
paper_tables <- function(objects) {
  tables <- purrr::map(objects[flat_files], add_order)
  tables$trials <- objects$task_data_nested |>
    add_order() |>
    dplyr::rename(group_order = "row_order") |>
    tidyr::unnest("data") |>
    add_order()
  tables$subgroup_rxx <- objects$mod_subgroup_stats |>
    add_order() |>
    dplyr::rename(group_order = "row_order") |>
    tidyr::unnest("rxx") |>
    add_order()
  stats <- objects$mod_stats |> add_order() |> dplyr::rename(task_order = "row_order")
  tables$mod_stats_tasks <- stats |> dplyr::select(-dplyr::all_of(mod_stats_lists)) |> add_order()
  for (l in mod_stats_lists) {
    tables[[paste0("mod_stats_", l)]] <- stats |>
      dplyr::select("task_order", "task", dplyr::all_of(l)) |>
      tidyr::unnest(dplyr::all_of(l)) |>
      add_order()
  }
  tables
}

# each table's columns and their R classes, with factors' levels (separated by
# "|") and POSIXct columns' time zones
paper_schema <- function(tables) {
  purrr::imap(tables, \(t, name) tibble::tibble(
    table = name, column = names(t),
    class = unname(purrr::map_chr(t, \(x) class(x)[1])),
    tz = unname(purrr::map_chr(t, \(x) if (inherits(x, "POSIXct")) attr(x, "tzone") %||% "" else NA_character_)),
    levels = unname(purrr::map_chr(t, \(x) {
      if (!is.factor(x)) return(NA_character_)
      stopifnot("a factor level contains |" = !any(grepl("|", levels(x), fixed = TRUE)))
      paste(levels(x), collapse = "|")
    })))) |>
    purrr::list_rbind() |>
    # Redivis stores "" as null, so the local time zone ("") is recorded as NA
    dplyr::mutate(tz = dplyr::na_if(.data$tz, ""))
}
