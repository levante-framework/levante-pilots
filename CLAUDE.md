@../levante-data-meta/CLAUDE.md

## levante-pilots

The public reference for the tasks paper's IRT models: N1 (the 2026-11
recalibration's models) fit on D1 (the four pilot datasets at their
2026-11-10 versions), and the paper's inputs built from them. `README.md`
describes the data, models and pipeline. It is meant to stay frozen once the
paper is out: change the paper's models here only on purpose, and expect to
release new paper inputs.

Later calibrations (the stage system, production releases, CAT parameters)
are in the private repo levante-framework/levante-calibration, checked out
as `../levante-calibration`. Exploratory notebooks are on the branch
`archive/exploratory`.

### Working in this repo

- A checkout may hold someone's uncommitted work. Check `git status` first;
  don't commit or overwrite changes you didn't make.
- Edit in this checkout, not in a git worktree: a worktree lacks the
  gitignored outputs and cache.
- Commit your own changes; push only when the person you're working with
  asks.
- Temporary files go in `scratch/` (gitignored) and are never committed.

### Running things

- R: this repo's renv library. `config.R` pins levantemodels and mirt, and
  the notebooks stop if the installed ones differ. Install mirt from
  r-universe (`install.packages("mirt", repos =
  "https://philchalmers.r-universe.dev")`); building it from source needs a
  Fortran toolchain.
- Notebooks in `_quarto.yml` order (`quarto render <file>`) write to
  `outputs/`; child-level data there are gitignored (D1 is under embargo).
  Fitting is slow: run it in the background, and stop (and confirm stopped)
  any R or quarto processes you started once they're no longer needed.
- Networked lookups are cached in `cache/` (delete a file to refetch);
  everything after the fetch works offline.
- `01_fetch_data/01_fetch_task_data.qmd` rebuilds
  `levantemodels::process_trials()` by hand.

### Tasks paper inputs

`Rscript 03_paper_inputs/build_paper_inputs.R`, then `Rscript
03_paper_inputs/upload_paper_inputs.R` (a new version of Redivis
`levante_paper_tasks:2atc`, read back and checked before release). Then set
`paper_inputs_version` in `../papers/tasks-paper/inputs.R` to the new tag.
Keep `03_paper_inputs/paper_inputs_tables.R` in step with the paper's
`paper_objects()`. The `release-paper-inputs` skill has the full procedure.
