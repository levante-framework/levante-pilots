# Handoff: applying item exclusions with `apply_exclusions()`

For whoever runs the next calibration (this repo) and updates the Redivis
processing workflow (`process_dataset:zr0v`). Last updated 2026-11-09.

## What's in place

- **Exclusion table:** `levante_metadata_items:czjv:v4_3` (released), table
  `exclusions:0b5t`.
  - 65 rows, one per item × dataset × language, synced from the Airtable
    `exclusion` table, where each record has a `reason`.
  - ToM rows use story-level uids, e.g. `tom_story5_reference_reference`.
  - A blank `dataset`, `language`, `start_date` or `end_date` means
    unrestricted.
- **levantemodels at `main` 9b61429 or later** has what's needed:
  - `fetch_exclusions()` and `apply_exclusions()` (#28; schema in
    `?apply_exclusions`);
  - the ToM uid and chance fixes (#27);
  - the downward-extension matrix uid fix (#35);
  - `add_item_ids()` stops on conflicting item uid sources instead of
    duplicating the trial (#36). No current dataset has a conflict.

## 1. Calibration: `01_fetch_data/02_scoring_prep.qmd`

Replace the `anti_join` at the end of the recoding chunk:

```r
# exclude items that are marked for exclusion
exclusions <- redivis$organization("levante")$dataset("levante_metadata_items:czjv")$table("exclusions:0b5t")$to_tibble()
trial_data_included <- trial_data_coded |> anti_join(exclusions)
```

with:

```r
# exclude items that are marked for exclusion (scoped by dataset, language, date)
exclusions <- fetch_exclusions(version = "v4_3")
trial_data_included <- trial_data_coded |> apply_exclusions(exclusions)
```

- **The current code no longer works against v4_3.** The `anti_join()` is a
  natural join, so it now also joins on `language`, `start_date`, `end_date`
  and `reason`, and matches almost nothing.
- **The trial data already has the columns the scoped rows need:** `dataset`,
  `language` (full locale, e.g. `es-CO`) and a POSIXct `timestamp`.
  `apply_exclusions()` stops if a row uses a scope column the trials don't
  have.
- **Pinning:** the code above pins `v4_3`. Use the same tag in processing
  (section 2), and update both together if the table changes.

### Check that every record matches something

Run once on the calibration trials. A record that matches nothing is either
expected (below) or a typo in Airtable:

```r
removes <- map_int(seq_len(nrow(exclusions)), \(i)
  nrow(trial_data_coded) - nrow(suppressMessages(apply_exclusions(trial_data_coded, exclusions[i, ]))))
exclusions |> mutate(removes) |> filter(removes == 0)
```

- **Expected to match nothing:** `sds_3unique_choice1/2`, because
  `recode_sds()` drops that block.
- **May match nothing** if the calibration sample lacks their data:
  `vocab_word_tourniquet`, `vocab_word_suede` and `math_slider_6_10`. They
  have 4, 13 and 26 trials in the v5.0 release.
- **Rough size:** on the v5.0 release trials for the 7 tasks with exclusions,
  the table removes about 26.6k of 1.35M trials.

## 2. Processing and scoring: Redivis `process_dataset:zr0v`

Edit the notebook on Redivis. After `trial_data_coded <- ... |> recode_trials()`,
add:

```r
# exclude items that are marked for exclusion (same table version as calibration)
exclusions <- fetch_exclusions(version = "v4_3")
trial_data_included <- trial_data_coded |> apply_exclusions(exclusions)
```

and build `task_trials` (the scoring input) from `trial_data_included`
instead of `trial_data_coded`.

- **Apply exclusions once, here,** rather than through `score(exclusions =)`.
  That levantemodels hook is unused and can be removed once this is in place
  (Mike's suggestion on levantemodels #28).
- **The columns are already there:** `trial_data_coded` has `dataset`,
  `language` and `timestamp` at this point.
- **Pin the levantemodels version** the notebook installs, to 9b61429 or
  later.
- **Open decision: the released `trials` table.** Build `trial_data_out` from
  `trial_data_included`, which drops excluded trials from releases, or keep all
  trials?
  - Mike prefers dropping them, plus publishing a small table of what was
    dropped: uid, scope, reason and trial count.
  - Scores are the same either way, since they come from `task_trials`.

## 3. Other things to fix before the refit

- **`01_fetch_data/01_fetch_task_data.qmd` selects `"response_type"`.**
  levantemodels renamed it to `response_source`, so that `select()` errors.
- **Keep `remove_invalid_trials = FALSE` in 01.** 01 rebuilds
  `process_trials()` from internals, and the ToM uid fix in `add_item_ids()`
  counts questions within whole runs.
- **01's `dataset_spec` pins the four pilots' raw datasets at old versions**
  (e.g. Western `v15_28`). Update it to the data and datasets the refit should
  use. If it includes the under-6 datasets (register row 11), their matrix data
  is now kept, thanks to #35.
- **Re-fetch the raw data with current levantemodels.** The ToM uid fixes
  change trials in DE, Western, Bogotá, rural and LangCog downex. The ToM chance
  changes (.33 → .5 for 3 items) take effect at the refit.
- **Known losses that can't be recovered, so don't chase them:**
  - early Bogotá vocab (36 runs, 2024-05-28/29) and memory (896 trials);
  - the story-1 `1d` emotion question (331 trials).

  An item uid audit of all raw datasets found no other trials lost to uid
  problems.

## Rollout order

1. Calibration: sections 1 and 3, then the record-match check, then refit.
2. Release the new registry and scoring table.
3. Processing: section 2 with the same exclusions tag, then reprocess the
   datasets.

## References

- levantemodels #28: the `apply_exclusions()` schema, and Mike's comments on
  where exclusions should be applied.
- levantemodels #27: the ToM audit evidence.
- levante-analysis `register/fixes.csv` and the task reports: item-health
  evidence for the non-ToM exclusions.
- levante-analysis `studies/2026-09_stories/stories_item_actions.csv`: ToM
  evidence.
