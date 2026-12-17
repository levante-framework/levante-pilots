@../levante-data-meta/CLAUDE.md

## levante-pilots

IRT model calibration for LEVANTE. Current work is the staged recalibration on
branch `recalibration-2026-11`: `CALIBRATION_PLAN.md` holds the plan, the
notation (data D0–D3; calibrations R0, N0/N1, N1L, A2), decisions and results.
Read its opening sections before calibration work. (A `RELEASE_TODO.txt`
checklist for promoting the models to production may exist in some local
checkouts; it isn't in git.)

Several people and their Claude sessions work in this repo.

### Working in this repo

- Edit and commit directly on the current branch in this checkout, **not in a
  git worktree** (background sessions included). A worktree lacks the
  gitignored stage data (`calibration/*/01_fetched_data`,
  `02_scoring_outputs`, `calibration/cache`) and the `../levante-analysis`
  sibling the report sources.
- A checkout may hold someone's uncommitted work. Check `git status` first;
  don't commit or overwrite changes you didn't make (set them aside with a
  tagged `git stash push -m <tag> -- <path>` if a git operation needs a
  clean file).
- Commit your own changes; push only when the person you're working with
  asks.
- Temporary files (one-off scripts, plots, notes to look at) go in
  `scratch/` (gitignored) and are never committed.

### Running things

- R: this repo's renv library, without activating renv (its lockfile is stale):
  `RENV_ACTIVATE_PROJECT=FALSE R_LIBS="$PWD/renv/library/macos/R-4.5/aarch64-apple-darwin20"`.
  `RENV_ACTIVATE_PROJECT=FALSE` alone falls back to the user library, whose
  levantemodels and mirt fail `check_packages()`. Each stage
  in `calibration/stages.R` pins the levantemodels and mirt versions, and the
  notebooks stop if the installed ones differ. Install mirt from r-universe
  (`install.packages("mirt", repos = "https://philchalmers.r-universe.dev")`);
  building it from source needs a Fortran toolchain.
- Notebooks need `CALIB_STAGE` (e.g. `CALIB_STAGE=stage1b quarto render
  <file>`; pipeline order in `_quarto.yml`) and write to `calibration/<stage>/`:
  `manifest.yml`, `01_fetched_data/`, `02_scoring_outputs/`, `metrics/`. Data
  and registries are gitignored; config, manifests and metrics are committed.
  Adding groups: `CALIB_STAGE=stage2a_added Rscript calibration/add_groups.R`;
  adding items (CAT parameters): `CALIB_STAGE=stage2b_items Rscript
  calibration/add_items.R`, with the stage's levantemodels first in `R_LIBS`
  (`stages.R`);
  metrics: `Rscript 03_summaries/calibration/metrics.R <stage>`.
- Before refitting a stage in place, move it to
  `calibration/archive_<stage>_<YYYYMMDD>/` (gitignored).
- Fits are slow: run them in the background, do checks on the data while they
  run, and stop (and confirm stopped) any R or quarto processes you started
  once they're no longer needed — leftover fits have hogged the CPU before.
- Render reports with `quarto render` (rmarkdown leaves `@fig-`/`@tbl-`
  cross-refs unresolved). The calibration report is
  `03_summaries/calibration/calibration_report.qmd`.
- Networked lookups are cached in `calibration/cache/` (delete a file to
  refetch); everything after the fetch step works offline.
- `01_fetch_data/01_fetch_task_data.qmd` rebuilds
  `levantemodels::process_trials()` by hand: mirror upstream changes to it
  there.

### Tasks paper inputs

`Rscript calibration/build_paper_inputs.R`, then `Rscript
calibration/upload_paper_inputs.R` (a new version of Redivis
`levante_paper_tasks:2atc`, read back and checked before release). Then set
`paper_inputs_version` in `../papers/tasks-paper/inputs.R` to the new tag.
Keep `calibration/paper_inputs_tables.R` in step with the paper's
`paper_objects()`.
