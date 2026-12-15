---
name: release-paper-inputs
description: >
  Build and release a new version of the LEVANTE tasks paper's inputs: rerun
  what a change affects in stage1b, build calibration/paper_inputs/, upload a
  checked version to Redivis levante_paper_tasks:2atc, point the paper's
  inputs.R at it, and record it. Use when asked to rebuild, release or upload
  the paper inputs, to bump the paper's inputs version, or after changing
  anything the inputs are built from.
argument-hint: "[what changed, if not obvious from git]"
---

# Release the tasks paper's inputs

The paper (`../papers/tasks-paper`) reads only the Redivis dataset
`levante_paper_tasks:2atc`, at the version pinned by `paper_inputs_version`
in its `inputs.R`. This repo builds those inputs from stage1b (data D1,
models N1) and releases them. Background: `CALIBRATION_PLAN.md`, "Tasks
paper". What changed, per whoever invoked this: $ARGUMENTS

Run everything from this repo's root. Each R step loads the project's renv
(`.Rprofile`); filter its startup messages out of logs rather than bypassing
it.

## 1. What changed, and what it affects

- `git status` and `git diff` here and in `../papers/tasks-paper`; the
  current version is `paper_inputs_version` in the paper's `inputs.R`, and
  `calibration/paper_inputs/manifest.yml` records the last build.
- Map the change to what must rerun (all with `CALIB_STAGE=stage1b`):

  | Changed | Rerun |
  |---|---|
  | `01_fetch_data/02_scoring_prep.qmd` | that notebook (writes `run_exclusions`, `runs_filtered_trials`, `task_data_nested` in `calibration/stage1b/01_fetched_data/`) |
  | `02_score_data/01_fit_irt/02_subgroup_invariance.qmd` | that notebook (`child_subgroups`, `child_sex`, subgroup BICs) |
  | fit or extraction notebooks, `stages.R` | a refit of N1. Don't start one without asking: it changes the paper's models and takes a long time |
  | `calibration/build_paper_inputs.R` or `paper_inputs_tables.R` only | nothing; go to step 3 |

- Commit the change being released before building (step 3 records the
  commit in `manifest.yml` and the release notes). Leave unrelated
  uncommitted work alone.

## 2. Rerun the affected notebooks

- Back up the files the notebook overwrites (e.g. copy them to `scratch/`)
  and note their MD5s.
- `CALIB_STAGE=stage1b quarto render <notebook>`, logging to a file. A render
  can exit 0 after an R error: check the log for "Error encountered when
  rendering".
- Compare each output with its backup. Only what the change should touch may
  differ: e.g. for a new column, the same rows in the same order, the old
  columns identical, the new column added. Anything else changing is a
  finding to report before going on.

## 3. Build

- `Rscript calibration/build_paper_inputs.R`. It stops on failed checks
  (runs scored twice, scores differing from the models' runs, by-language
  scores differing from the models' own). Investigate a failure; don't
  loosen a check to get past it.
- Review `git diff calibration/paper_inputs/` (`MD5SUMS`, `manifest.yml`):
  exactly the files you expect should have changed.
- A **new input file** needs adding to `paper_files` (and `flat_files` if
  it's a flat table) in both `calibration/paper_inputs_tables.R` and the
  paper's `inputs.R`, which mirror each other. A new column in an existing
  table needs nothing: the `schema` table records column classes.

## 4. Upload and release

- `Rscript calibration/upload_paper_inputs.R`. It opens a new draft version,
  uploads every table, reads each back and releases only if all match
  (`PASS`/`FAIL` per table). Redivis assigns the tag; the script prints it
  (`released levante_paper_tasks:2atc vX.Y`).
- If it stops with a FAIL, the draft stays unreleased; fix and rerun (it
  clears earlier uploads in the draft).

## 5. Point the paper at it, and check

- Set `paper_inputs_version` in `../papers/tasks-paper/inputs.R` to the new
  tag.
- Check the paper can read it without rendering: from the paper's root,
  `Rscript -e 'source("inputs.R"); d <- paper_inputs_dir()'` downloads the
  version into `inputs/<tag>/` and rebuilds the files; then read the changed
  file there and confirm the change (e.g. the new column).
- Don't render the paper if a preview is running (see the paper's
  CLAUDE.md). A new version reruns every cached chunk, so the next render is
  a full one.

## 6. Record and commit

- `CALIBRATION_PLAN.md`, "Tasks paper": update "Current version" (tag and
  date) and add the previous one to "Earlier" with a few words on what
  changed.
- Commit in this repo (the tracked files in `calibration/paper_inputs/`:
  `MD5SUMS` and `manifest.yml` from the build, `schema.csv` from the upload;
  the plan; any script changes) and in the paper (`inputs.R`), one commit each. Push
  only when asked.
- Report: the tag, what changed in the inputs, the checks done, and anything
  unexpected.
