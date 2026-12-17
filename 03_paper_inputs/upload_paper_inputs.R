# upload the tasks paper's inputs (03_paper_inputs/build_paper_inputs.R) to the
# access-controlled Redivis dataset levante-paper-tasks, for the paper's
# co-authors (D1 is under embargo, so the inputs can't go in git)
# usage: Rscript 03_paper_inputs/upload_paper_inputs.R
#
# Writes the inputs as tables (03_paper_inputs/paper_inputs_tables.R), plus a
# `schema` table of each column's R class (also kept as
# outputs/paper_inputs/schema.csv). Each upload replaces every table in a
# new version, reads the tables back from Redivis, and releases only if each
# matches the local one exactly once its columns' classes and row order are
# restored. The tasks paper (its inputs.R) rebuilds its .rds files from these
# tables; after a release, set paper_inputs_version there to the new tag.

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})
source(here("03_paper_inputs/paper_inputs_tables.R"))

dataset_name <- "levante_paper_tasks:2atc"
dir <- here("outputs/paper_inputs")
objects <- map(paper_files, \(f) read_rds(file.path(dir, f)))
tables <- paper_tables(objects)
schema <- paper_schema(tables)
write_csv(schema, file.path(dir, "schema.csv"), na = "NA")
tables$schema <- add_order(schema)

org <- redivis::redivis$organization("levante")
ds <- org$dataset(dataset_name)
if (!ds$exists()) {
  ds$create(public_access_level = "none", description = paste(
    "Inputs of the LEVANTE tasks paper (levante-framework/tasks-paper): D1 data",
    "and N1 scores of the four pilot datasets, from the 2026-11 recalibration.",
    "Under embargo; made by levante-pilots 03_paper_inputs/upload_paper_inputs.R."))
  message("created ", dataset_name, " (no public access); grant co-authors access on Redivis")
}

# errors, harmlessly, when a draft is already open
tryCatch(ds$get()$create_next_version(), error = \(e) message(conditionMessage(e)))
draft <- org$dataset(dataset_name, version = "next")

# tables of earlier versions that aren't inputs any more (v1.0's file index)
for (t in draft$list_tables()) {
  if (!t$name %in% names(tables)) t$delete()
}

stage <- file.path(tempdir(), "paper_inputs")
dir.create(stage, showWarnings = FALSE)
iwalk(tables, \(x, name) {
  path <- file.path(stage, paste0(name, ".parquet"))
  arrow::write_parquet(x, path)
  t <- draft$table(name)
  if (!t$exists()) t$create(upload_merge_strategy = "replace")
  t$update(upload_merge_strategy = "replace")
  # uploads within one version append, so clear any from an earlier attempt
  for (u in t$list_uploads()) u$delete()
  t$upload(paste0(name, ".parquet"))$create(path, type = "parquet", replace_on_conflict = TRUE,
                                            wait_for_finish = TRUE, raise_on_fail = TRUE)
  message("uploaded ", name, " (", nrow(x), " rows)")
})

# read back, and compare with the local tables once each column has its local
# class and the rows their local order
restore <- \(back, local) {
  back <- back[, names(local)] |> arrange(row_order)
  for (col in names(local)) {
    x <- back[[col]]
    back[[col]] <- switch(class(local[[col]])[1],
      character = as.character(x),
      glue = glue::as_glue(as.character(x)),
      numeric = as.numeric(x),
      integer = as.integer(x),
      logical = as.logical(x),
      factor = factor(as.character(x), levels = levels(local[[col]])),
      POSIXct = lubridate::with_tz(as.POSIXct(x), attr(local[[col]], "tzone") %||% ""),
      stop("no restore rule for class ", class(local[[col]])[1]))
  }
  as_tibble(back)
}
same <- imap_lgl(tables, \(local, name) {
  back <- draft$table(name)$to_tibble()
  setequal(names(back), names(local)) && identical(restore(back, local), local)
})
walk(names(same), \(t) message(if (same[[t]]) "PASS  " else "FAIL  ", t))
if (!all(same)) stop("tables read back differ from the local ones; draft left unreleased")

manifest <- yaml::read_yaml(file.path(dir, "manifest.yml"))
draft$get()
# release() can error after the release succeeds (redivis R client 0.12), so
# the tag is read back from the dataset
try(draft$release(release_notes = glue::glue(
  "Tasks paper inputs built {manifest$date} at levante-pilots {str_sub(manifest$git_sha, 1, 7)}: ",
  "{manifest$data}; {manifest$models}; {manifest$scoring}. Stored as tables; ",
  "the tasks paper's inputs.R rebuilds its .rds files from them, with the schema table.")), silent = TRUE)
tag <- org$dataset(dataset_name)$get()$properties$version$tag
message("released ", dataset_name, " ", tag,
        "; set paper_inputs_version in the tasks paper's inputs.R to it")
