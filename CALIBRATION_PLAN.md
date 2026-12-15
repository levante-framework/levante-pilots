# Recalibration plan (2026-11-10, updated 2026-11-24)

This plan refits the LEVANTE IRT models with three kinds of change:
- data collected since the last calibration;
- the processing fixes in `levantemodels` (≥ 9b61429, now 897e8b2);
- the item-level findings in `levante-analysis/register/fixes.csv`.

The edits required in this repo are listed in `HANDOFF_item_exclusions.md`.
The pipeline order is `_quarto.yml`. The baseline is the released models
(R0, below).

**Scope for now: the 4 pilot datasets.** The tasks paper uses them, so the
models should be settled on them before other sites are added. Adding sites
(D2, D3) is on hold.

## Notation

**Data** (raw versions of Bogotá, rural, DE, Western):

| Label | Data | Last run per dataset |
|---|---|---|
| **D0** | the previously pinned versions: v15_0, v14_1, v14_1, v15_28 | 2025-11-05, 2025-11-14, 2026-03-31, 2026-07-30 |
| **D1** | the versions as of 2026-11-10: v21_0, v20_1, v19_0, v19_5 | 2026-10-23 to 2026-11-08 |
| D2 | D1 + rfp1, rfp2, partner_mpib and Cape Coast (on hold) | |
| D3 | D2 + Boston, Sparklab, LangCog downex, Leuphana (on hold) | |

**Calibrations** (a letter for the pipeline, a digit for the data):
- **R0:** the released models (`levante_metadata_scoring:e97h:v2_4`), fit on
  D0 with the released pipeline. They are identical to the August 2026 local
  fit that the tasks paper uses (all 136 models, same parameters; checked
  2026-11-11).
- **N0, N1:** the new pipeline fit on D0 and D1 (later N2, N3). Once a new
  calibration is released it becomes R1, and R0 keeps its name.
- **A2:** N1 with the D2 datasets added as groups, without refitting (see
  "Adding groups").
- **N1L:** N1 carried onto R0's scale, with H&F's Rasch model (see "Scale
  linking"). It was the release candidate until linking was dropped
  (2026-12-03); the candidate is now A2 rebuilt on N1.

**Conditions** are written `calibration→data`: the data being scored with a
calibration's models. The scored data are always processed with the new
pipeline. The one exception is the paper's R0→D0, which is kept only as a
check that the metrics reproduce the paper.

| Comparison | Conditions | Question |
|---|---|---|
| Code | R0→D0 vs N0→D0 | What do the processing and modeling changes do? |
| New data | N0→D1 vs N1→D1 (or N0→D0 vs N1→D0) | How do the models change with the new data? |
| Sample | N1→D0 vs N1→D1 | How does the new data change the metrics under the same models? |
| Release | R0→D1 vs N1L→D1 | What would releasing N1L change? |
| Added groups | N1→D2 vs A2→D2 | What does scoring the D2 datasets under their own priors change? |

Where each one lives, in `calibration/`:

| Directory | Contents |
|---|---|
| `stage0_local/` | R0 with the paper's inputs (D0, released processing, 212 Western runs missing; see `LEVANTE.md`) |
| `stage0/` | R0 scored on D1 (`build_stage0.R`, no refit) |
| `stage1a/` | N0 |
| `stage1b/` | N1 |
| `stage2a/`, `stage2b/` | data for N2 and N3 (fetched, not fit) |
| `stage2a_added/` | A2 (`add_groups.R`, no refit) |
| `stage1b_linked/` | N1L (`link_scale.R`, no refit) |

## The new pipeline

Every N calibration includes these changes:
- the SDS match-block fix and status/gate items;
- the ToM uid and chance fixes;
- the downex matrix uids;
- exclusions v4_3;
- the memory sparse-item exclusions and three below-chance exclusions;
- Hearts & Flowers v2 as its own form.

The H&F change is part of the pipeline, not a separate modeling stage, even
though it barely touches D0 (23 v2 runs, all Western).

**Memory sparse-item exclusions.**
- **The rule:** exclude any item with fewer than 100 responses in the 4
  pilot datasets combined. Repeated presentations share one difficulty (the
  model string's `CONSTRAIN`, verified on every selected model 2026-11-11),
  so responses are counted per item, summed over its repeats.
- **What it removes, in D1:**
  - both length-8 items (2 responses each);
  - `backward_3grid_len7` (65 responses; 30 in D0);
  - `backward_2grid_len7` (25 responses).

  No other site has any length-8 responses.
- **Where the rows live:** `calibration/exclusions_local.csv` (the
  `local_exclusions` setting in `stages.R`). `02_scoring_prep.qmd` appends
  them to exclusions v4_3. They should be added to the Airtable exclusions
  table and the file removed.
- **Not applied to other tasks** (decided 2026-11-12):
  - **Matrix set 3** keeps its items, though 52 of 79 have under 100
    responses. It is DE's retest set, so excluding it would leave DE's
    matrix retest runs unscorable.
  - **swr de-DE and en-US** keep theirs too. Almost every item is under 100,
    as expected for a large bank of which each child sees a small subset.

**Below-chance exclusions** (also in `exclusions_local.csv`). These come from
a below-chance screen of D1 against `levante-analysis/register/fixes.csv`
(2026-11-12):

| Item | Language | Accuracy | n | Chance |
|---|---|---|---|---|
| `vocab_word_cloak` | es-CO | .05 | 515 | .25 |
| `math_fraction_28_39_712` | es-CO | 0 | 32 | .25 |
| `math_fraction_13_23_1` | es-CO | .13 | 127 | .25 |
| `tom_story13_reality_known_false_belief` | es-CO, es-AR | .24 | 1,374 | .5 |
| `vocab_word_intersection` | es-AR (es-CO: flat with age) | .16 | 505 | .25 |

`math_fraction_28_39_712` was already excluded for de-DE. The first three rows
are scoped to es-CO, where the evidence is; whether to extend them to es-AR (as
v4_3 does for its Spanish rows) is for the upstream table.

**Story 13's false-belief item** (added 2026-11-25,
`03_summaries/calibration/story13_check.R`):
- A false-belief item that young children fail is below chance by design, so
  the evidence is that older children fail it too.
- In Spanish it stays below chance at every age: .22–.26 under 10, and .38 at
  10+ (n = 76). Story 1's false-belief item rises past chance in Spanish by
  8–10 (.58, then .67 at 10+), and story 13's is .89 at 10+ in de-DE.
- Under N1 its Spanish accuracy is 0.31–0.34 below what children's scores
  predict, and its infit is 1.24 in Bogotá and 1.10 in rural Colombia (0.64 in
  Leipzig).

So it points to a translation or key problem, and it is excluded for both
Spanish locales. Two more go to the Stories study's translation check, not
excluded:
- story 7's false-belief item in Spanish: flat at about .4 at every age (.44
  at 10+, n = 101);
- story 13's in en-GB (Sheffield, D2): about .47, n ≈ 60, against .86–1.0 for
  story 1.

**D2 screen** (2026-11-25, `03_summaries/calibration/below_chance.R stage2a`,
writing `calibration/stage2a/below_chance.csv`):
- **The rule:** item × language accuracy below chance at one-sided binomial
  p < .01, with at least 20 responses, in the datasets the stage adds. Each hit
  is judged by its accuracy by age: a hit that rises with age is developmental.
- **Hits:** 10 cells.
  - `vocab_word_intersection` in es-AR (.06–.21 at every age) is excluded for
    es-AR and es-CO. In es-CO, which is in the pilots, it is above chance but
    flat with age (.34–.46), while de-DE, en-GB and en-US rise to .87–.99.
  - Story 13's false-belief item was already excluded.
  - Kept, since they rise with age:
    - the moral-reasoning items of stories 14 (es-AR), 2 and 8 (es-CO, the
      younger-sibling datasets);
    - `swr_etsuriod`.
  - Kept: `math_fraction_512_16_14` in en-GB (.06, n = 51). Sheffield's
    children are 6–10, while the other languages' responses come from 10+, so
    age and language can't be separated.
  - Not modelled: the two `sre` hits.

Other below-chance items stay in:
- the es-CO swr words: in lexical decision this can be by design (register
  row 19);
- `matrix_set1_md_mat78` in es-CO: only marginally below chance (.22, p = .01).

The rest of the register's recalibration rows are covered by v4_3 and the
pipeline. The exceptions are rows 4, 10 and 33 (D2/D3, or the matrix
retest-set linking) and row 20 (polygon keys, an item-bank check).

**Hearts & Flowers v2** (levantemodels #41; follows
`levante-analysis/studies/2026-10_hf-v2-redesign` §11):
- **Form:** `hf_forms()` labels each run by its variant. A variant is v2 if
  any of its runs has more than 32 mixed-block trials, or its first run is on
  or after 2026-04-23. The two signals agree on every pilot variant. In D1,
  1,786 H&F runs are v1 and 1,052 are v2 (26–55% per dataset).
- **Coding:**
  - v1, and v2's pure blocks, keep the 2 s cutoff. It is deliberate: it
    makes the task harder to score at ceiling.
  - v2's mixed trials are cut at their own window: 3, 2 and 1.5 s for
    trials 1–16, 17–32 and 33–48.
  - Timeouts score incorrect.
- **Items:**
  - the pure-block items are shared by both forms and anchor the scale,
    coded the same way in both;
  - v1's mixed items are unchanged;
  - v2's mixed items are form-specific and split by window, e.g.
    `hf_heartsflowers_heart_switch_v2_1500ms`.

  Heart and flower trials remain separate items.
- **Guessing floors:** in Rasch models, the v2 mixed items get estimated
  floors, capped at chance (0.5). Each floor is shared across an item's
  repeated columns and, in scalar models, across groups. On D1 they come out
  at 0.5 for 3 s, .29–.46 for 2 s and .10–.44 for 1.5 s. In 2PL models the
  floor stays at 0.5: with a free slope, the free floors went to 0.
- **Caveat from the study:** the common scale holds from about age 7.
  Cross-form comparisons for younger children aren't trustworthy.
- **Production follow-up:** `score()` doesn't yet attach `hf_form`, so
  production scoring would still code v2 runs as v1.

## Setup

### Environment

- **levantemodels:** main at 897e8b2 (≥ 9b61429 plus #37, #38, #39, #41).
- **mirt:** ≥ 1.48.4, which includes philchalmers/mirt@3505531. This Mac
  can't build mirt from source (no gfortran toolchain: `emutls_w` not
  found), so install the r-universe binary:

  ```r
  install.packages("mirt", repos = "https://philchalmers.r-universe.dev")
  ```

  Both are installed in the renv library and recorded in `renv.lock` with
  `renv::record()`. Each manifest records them too.

  The rest of the lockfile is stale: it was written under R 4.6.0 (this
  machine has 4.5.3), it still lists `rlevante`, and many packages differ
  from what is installed. A full `renv::snapshot()` is a separate cleanup.

**What the mirt fix changes for us: nothing on current models.** The fix
targets likelihood underflow for response patterns with several hundred or
more items. Before the fix, such patterns gave NaN logLik/BIC/G2 and EAP
scores, and were silently dropped from estimation. Checked 2026-11-10 on the
local registry:
- every model's BIC is finite;
- every registry score is finite;
- for 4 models (pa, vocab, mrot, tom), mirt 1.46.1 and 1.48.4 give
  identical logLik and EAP differences under 4e-15.

Our runs are well under 200 items each. So the update is a guard, not a
source of new statistics. It matters if longer patterns ever appear, e.g.
pooled multi-wave data.

### Pipeline fixes

| # | File | Fix | Status |
|---|---|---|---|
| P1 | `01_fetch_task_data.qmd` | `response_type` → `response_source`. `dataset_spec` comes from the stage config. Keep `remove_invalid_trials = FALSE` | done |
| P2 | `02_scoring_prep.qmd` | Replace the natural `anti_join(exclusions)` with `fetch_exclusions(version = "v4_3")` + `apply_exclusions()`, plus the local exclusions. Save the record-match check as `exclusion_matches.csv` | done |
| P3 | `01_fit_irt_modular.qmd` | Remove the duplicate serial `tom` refit and `sre` from `irt_tasks`. For N2/N3, fit {Rasch, 2PL} × scalar on all datasets. The invariance test (configural vs metric vs scalar) stays on the 4 pilot datasets (see P8) | done (N2/N3 part pending) |
| P4 | `02_compare_models.qmd` | Codify selection (below) and write `mods_best.rds` | done |
| P5 | `04_extract_model_coefs.qmd` | Fix the `registry_helper.R` path and pass `regdir` to `list_models()` / `load_models()` | done |
| P6 | `_quarto.yml` | Drop `score_general.qmd` and `combine_scores.qmd` from the calibration flow. Both are broken (`site`, `runs_filtered` and `cat_tasks` are undefined, and the SRE formula is stale), and the metrics come from registry scores. Leave the files for the paper | done |
| P7 | levantemodels | `fit_task_models_multigroup(reference_group =)`, plus `model_from_record()` keeping the fitted group order (#37). Pass `pilot_mpieva_de_main` from N2 on. For N0/N1 it is already the alphabetically first group | done |
| P8 | levantemodels | Add group pooling and a one-step scalar fit for many-dataset fits (N2/N3 only; details below) | pending |
| P9 | `02_scoring_prep.qmd` | Attach `hf_forms()` before `recode_trials()` (#41) | done |

Why P7 is needed: mirt treats the alphabetically first group as N(0, 1). In
N2 that would be `partner_mpib_de_main`, which shifts every task's origin.

P8's rules:
- A dataset needs ≥ 100 runs for a task to be its own group. Smaller
  datasets are pooled by site. In D3, the ones under 100 for most tasks are
  Cape Coast, rfp1_mpib_de, Peru, Leuphana and LangCog.
- **Configural models need every item in every group.** If a group has no
  responses to an item, mirt refuses to fit the configural model. This is
  why `overlap_items` keeps only items with variance in every group (checked
  2026-11-10 by simulation). The "in every group" rule therefore stays.
  With about 20 groups the shared set may shrink to very few items, so:
  - **Invariance tests stay on the 4 pilot datasets**, where the shared set
    is large. Report their result as evidence for choosing scalar models.
  - **Scalar models for N2/N3 are fit in one step on all items.** A scalar
    model accepts items that some groups never saw, because each item's
    parameters are shared across groups and estimated from the groups that
    answered it. This replaces the current two-step fit (fit on shared
    items, then fix those parameters in the all-items fit), whose anchors
    would rest on the shrunken shared set.
  - **Verify the change of method on D1:** fit it both one-step and
    two-step. Expect scores to agree at r ≈ 1 and item parameters to match
    closely. Report the comparison, so that the method change is not
    confused with the D1 → D2 data change.
- `by_language` tasks get their own model for a language with ≥ 200 runs.
  Smaller languages are scored with the nearest locale's model (e.g. es-AR
  → es-CO, de-CH → de-DE). This also resolves register row 28 (German swr
  is unscored: R0's registry has a de-DE swr model, but production's scoring
  table has no Leipzig swr row).

Checks before the first fit (all passed for N0 and N1):
- **SDS:** the share of runs with match-block items in Aug–Oct 2026 is back
  to the July rate (93–99% per dataset, against about 1% in recent
  releases).
- **ToM:** uid changes appear only in DE, Western, Bogotá and rural.
- **Exclusions:** every record matches trials, apart from the handoff's
  expected-empty ones.

For N2: decide whether the younger-sibling datasets (`*_intl_ys`, which
include children under 5) go into D2 or D3, and run the Cape Coast data
check (scoring coverage, the below-chance screen, age completeness; register
rows 30 and 37).

### Stage config and outputs

`calibration/stages.R` defines each stage:
- `dataset_spec`;
- the exclusions version and `local_exclusions`;
- the expected levantemodels and mirt versions, which a stage's `packages`
  overrides.

A stage that adds groups (`stage2a_added`) has `base_stage`, `data_stage`
and `min_runs` instead (see "Adding groups").

Notebooks resolve paths with `stage_path()`, keyed on the `CALIB_STAGE` env
var, e.g. `CALIB_STAGE=stage1a quarto render`.
- The notebooks stop if `CALIB_STAGE` is unset, so they never overwrite
  `01_fetched_data/` and `02_scoring_outputs/` (the tasks paper's old inputs;
  it now reads from Redivis, see "Tasks paper").
- The notebooks also stop if the installed levantemodels or mirt differs
  from `expected_packages`.

Each stage writes to `calibration/<stage>/`:
- `manifest.yml`: stage, date, git SHA, package versions, raw dataset refs,
  exclusions version, local exclusions, and total fit time;
- `01_fetched_data/`, in the same layout as today;
- `02_scoring_outputs/`: `model_registry/`, `mod_stats.rds`,
  `mod_selection.rds`, `mods_best.rds`, `scores/registry_scores.rds`,
  `all_coefs.rds`;
- `exclusion_matches.csv`;
- `metrics/` (tidy tables).

Data and registries are gitignored. The config, manifests and metrics are
committed.

**Offline work.** Everything after the fetch step runs without a network.
`cached()` in `stages.R` keeps the networked lookups in `calibration/cache/`
(gitignored):
- exclusions v4_3;
- the R0 scoring table;
- the R0 registry (`registry_v2_4/`).

D2 and D3 are already fetched: `stage2b/` at the versions as of 2026-11-11,
and `stage2a/` subset from it. Delete a cache file to refetch it.

Storage: commit `metrics/` and the manifests. Upload the final
calibration's registry and fetched data to Redivis, in a dataset alongside
`levante_analysis_snapshots:1p2m`.

## Adding groups

A2 adds datasets to a calibration's scalar models without refitting them.
It is an alternative to N2's full refit for scoring sites that weren't in
the calibration: N1's item parameters and groups stay as they are, so scores
of the four pilots don't change.

- **What is estimated:** each added dataset's latent mean and variance, with
  every item parameter and every N1 group's mean and variance fixed
  (`levantemodels::add_groups_multigroup()`, #42). Each dataset's estimates
  depend only on its own data.
- **Which datasets:** the D2 datasets (`stage2a/01_fetched_data/`) with at
  least 100 runs answering the model's items, per task. This is the same
  threshold as P8's. The others are scored under the pooled prior of N1's
  groups, as under N1, and are listed in `skipped_groups.csv`.
- **Which models:** N1's selected scalar multigroup models. By-language
  models have no groups and are copied unchanged.
- **Run:** `CALIB_STAGE=stage2a_added Rscript calibration/add_groups.R`,
  then `Rscript 03_summaries/calibration/metrics.R stage2a_added`.
- **The added data must be processed with N1's pipeline.** `add_groups.R`
  stops if `stage2a`'s scoring prep used a different levantemodels than
  `stage1b`'s. `02_scoring_prep.qmd` records its levantemodels in the
  manifest (`scoring_prep_levantemodels`). `stage2a`'s scoring prep was
  rerun on 2026-11-19 with 897e8b2: its earlier data (2026-11-11,
  e626000) predated the H&F v2 form and the local exclusions. The earlier
  data is in `calibration/archive_stage2a_prep_20261119/` (gitignored).
- **Datasets that aren't added don't move.** They are scored under the
  pooled prior of N1's four datasets only: `pooled_group_model()` leaves out
  added groups (decided 2026-11-19, levantemodels #42). Pooling the added
  groups too moved these datasets' D2 scores by up to 0.12 logits (ToM about
  −0.11 for every one).
- **Each task is saved as soon as it's fit** (`02_scoring_outputs/added/`),
  and a rerun fits only the remaining tasks. Delete `02_scoring_outputs/` to
  start over. The full stage takes about 90 s.
- **Outputs**, in `calibration/stage2a_added/`:
  - `02_scoring_outputs/`: N1's registry with the extended models in place,
    and its `mods_best.rds` and `all_coefs.rds` (with the added groups);
  - `added_groups.csv`: each group's runs, items, and mean and variance
    with their standard errors;
  - `skipped_groups.csv`;
  - `manifest.yml`.
- **Checks** (in `metrics.R` and the report's A2 section):
  - A2 must score D0 and D1 exactly as N1 (`change_scores` vs N1), and the
    D2 datasets that aren't added exactly as N1 (`added_groups_shift`);
  - the D2 datasets' scores under A2 against N1's pooled prior
    (`added_groups_shift`);
  - **The check on scalar invariance for the added datasets** (decided
    2026-11-25; `03_summaries/calibration/item_dif.R`): observed against
    expected accuracy per item × dataset, given the runs' scores.
    - An item is off if they differ by more than .10, with |z| > 3 and at
      least 30 responses.
    - A dataset is flagged if its share of items off is more than 5 points
      above the most among N1's datasets on D1.
    - It replaces the infit 0.7–1.3 rule, whose noise depends on the number
      of responses. On that rule the Colombian datasets looked clean, though
      21–24% of their Math items have |z| > 2, and Berlin and Sheffield were
      flagged mostly for having fewer responses.
  - **The below-chance screen runs on the added data first**, as for any new
    dataset (`below_chance.R`).
  - **Result on A2** (2026-11-25):
    - Math is the only task where the added datasets clearly differ: 9–14% of
      items are off, against at most 2% in N1's datasets. Each site has a
      profile: Berlin finds number identification harder than expected,
      Sheffield fractions, and UTDT arithmetic harder and number
      identification easier, which suggests curriculum differences.
    - UTDT's shape rotation is off on the polygon items, which have the
      suspected key problem (register row 20).
    - The younger-sibling datasets are off in Stories and H&F, but they are
      left out of A2.
    - Decision: score the added sites with A2, and document Math's
      differential item functioning for them. Address it in N2 (e.g. partial
      invariance).

## Group priors in scoring

**Decision (confirmed with the team 2026-12-03): score every dataset under the
pooled prior**, the equal-weight mixture of the calibration's datasets'
latent distributions, so that the same responses get the same score in any
dataset. Added groups keep their estimated distributions for the record but
aren't used as priors. Production needs this in `score()` (see the rollout).

**Question (2026-11-25):** under each dataset's own prior, the same responses
score lower in a dataset with a lower mean. Should every dataset be scored
under one pooled prior instead, or without a prior (WLE)?

`03_summaries/calibration/prior_scoring.R` scores N1's four datasets (D1) and
A2's added datasets (D2) three ways with A2's models: own prior (EAP), the
pooled prior of N1's four datasets (EAP), and WLE. Results (open for
decision):
- **Gaps between datasets:** WLE, which uses no prior, gives almost the same
  gaps as the own priors (a median of .97 of their size, for datasets more than
  0.25 logits from Leipzig). So the own priors reflect gaps in the responses
  rather than creating them. The pooled prior shrinks the gaps to .82 of their
  size, e.g. ToM rural Colombia −2.01 → −1.49.
- **The tradeoff:**
  - the pooled prior gives the same responses the same score, but understates
    how far apart the datasets are;
  - WLE does both, but is noisier: reliability is a median of .02 lower than
    under the own priors, and up to .22 lower (SDS, Berlin), mostly in ToM and
    SDS.
- **Other details:**
  - Warm's WLE is finite even for runs with every item right or wrong;
  - rank order within a dataset barely changes under any method (r ≥ .95).

## Scale linking

**Superseded (decided with the team 2026-12-03): don't link the new
calibration to R0's scale.** Scoring every dataset under the pooled prior
changes released scores anyway, so keeping R0's origin isn't worth the extra
step. Consequences:

- **What's released:** N1's own scale (Leipzig's mean at 0 for multigroup
  models, each language's sample for by-language models), not N1L. A2 has to
  be rebuilt on N1 (`stage2a_added`'s `base_stage` from `stage1b_linked` to
  `stage1b`, then `add_groups.R`).
- **Scores move by more than the prior change:** unlinked, N1's scale sits
  0.06–0.49 logits below R0's on the multigroup tasks (most for H&F, −0.47),
  and the by-language tasks shift by up to 0.4 per language (the negatives of
  `link_constants.csv`'s B). Every site is rescored, so scores within a
  release stay comparable; the release note must say that every task's scale
  changes and that scores shouldn't be compared across releases.
- **Moot:** `link_scale.R`'s stale stored scores in linked records.
- **Still worth considering for N2:** a fixed reference sample (below), which
  would keep the origin from moving between calibrations without linking.

The analysis that led to the earlier decision is kept below.

**Earlier decision (2026-11-25): link each new calibration to the previous
scale, instead of re-anchoring on Leipzig.**

- **Why:** every calibration fixes its reference group's mean at 0: Leipzig's
  runs for multigroup models, and each language's sample for by-language
  models. D1 adds Leipzig's later waves, so its runs are older (mean age 9.1
  → 9.6 years), and re-anchoring that sample at 0 moves every score down. N1's
  scale sits 0.06–0.49 logits below R0's on the multigroup tasks (most for
  H&F). Without linking, each release would show this as a spurious decline.
- **Method** (`03_summaries/calibration/linking.R`):
  - constants for θ_old = A·θ_new + B, by Stocking–Lord on the items both
    calibrations share, weighted by the old calibration's D1 scores;
  - A = 1 when both models are Rasch, whose unit is set by the slope;
  - an item whose difficulty, carried onto the old scale, still differs by
    more than 0.5 logits is left out, and the constants are refit, one item
    at a time.

  Plain mean/mean and median constants are kept as checks.
- **Checks:**
  - R0 vs N0 (same data, only the pipeline differs) gives |B| ≤ .07 for every
    task;
  - the score changes on D1 have the sign and roughly the size −B predicts;
  - the methods agree within about .08. They differ most where many items
    drift: math (67 of 362), swr en-US (109 of 521) and de-DE (127 of 390),
    and vocab de-DE.
- **N1L** (`calibration/link_scale.R`, stage `stage1b_linked`):
  - N1's selected models, with H&F's Rasch model, carried onto R0's scale:
    a / A, d − a·B / A, group means A·μ + B and variances A²·σ²;
  - same likelihood as N1. Scores are A·θ + B up to the scoring grid's
    numerical error (residual SD ≤ .008 per task × dataset, against median
    SEs of about .5; checked 2026-11-25). On D1, N1L's pooled means differ
    from R0's by at most .04 logits on every linked task (H&F −.001);
  - the constants are in `link_constants.csv`. The by-language tasks are
    linked per language. German swr uses R0's de-DE registry model, which
    production's scoring table never assigned.
- **Not linked** (`unlinked.csv`):
  - ToM, whose model type changes (2PL → Rasch). Half its shared items fail
    the drift screen, and its scale breaks with this release;
  - SDS, until its model is chosen. A Rasch SDS would link cleanly (B = .36,
    2 of 33 items drifting).

  The release note must say that these tasks' scales change.
- **Later:** a fixed reference sample (e.g. each Leipzig child's first run)
  would keep new waves from moving the origin at all. Consider it for N2.

## Model selection

For each task, the candidates are `multigroup_dataset` × {Rasch, 2PL} ×
{configural, metric, scalar}.
- In N0/N1, compare them on the items shared by every group.
- In N2/N3, take invariance from the pilot-dataset test and compare Rasch vs
  2PL scalar on all items. Both are fit to the same data, so their BICs are
  comparable.

1. Choose the lowest BIC.
2. If configural wins, the task uses `by_language`.
3. Report the full ΔBIC table.
4. Flag every task where the winner differs from R0. Those go to human
   review before release; the rule does not override production on its own.

**N1 differs from R0 on three tasks** (rerun of 2026-11-12, on the items every
dataset shares). Decisions of 2026-11-24:

| Task | R0 | N1 by BIC | Margin | Decision |
|---|---|---|---|---|
| H&F | Rasch scalar | 2PL scalar (floors fixed at 0.5) | 7 | **Rasch scalar with estimated floors.** The rule is overridden: the margin is small, Rasch matches the H&F v2 study and keeps R0's unit |
| SDS | Rasch scalar | 2PL scalar | 274 | **One slope per class of items** (decided 2026-11-25). The 5 classes (match first picks, later picks with no earlier non-match, picks after a non-match; same; dimensions) beat the 2PL by 94 BIC and Rasch by 367 on N1. They are the best of 112 partitions in each half of N1's children and on N0 (see below). Rasch and 2PL give the same reliability, age and retest, but Rasch puts the Colombian datasets' SD at 0.72–0.84 of Leipzig's, against 0.92–0.97 under the class model |
| ToM | 2PL scalar | Rasch scalar | 83 | **Rasch scalar**, as the rule picks |

**SDS slope classes** (`03_summaries/calibration/sds_slopes.R`, 2026-11-25):
- **The search:** every distinct partition of the match-block items defined
  by a subset of seven features, 112 partitions on N1's shared items. The
  features are first pick, an earlier non-match, an earlier repeat, any
  earlier error, set size, last pick, and two or more earlier matches. The
  same and dimensions blocks always have a slope each.
- **Samples:** each partition is fit on N1's data, on each half of N1's
  children, and on N0.
- **The winner:** the 5-class partition (first pick; later pick with no
  earlier non-match; pick after a non-match) is best in both halves and on N0.
  The halves' rankings agree (Spearman .996). On N1's full data a 7-class
  variant that also splits off two or more earlier matches is 3.7 BIC better,
  but it ranks 2nd and 4th in the halves.
- **Repeats:** counting earlier repeats as errors is worse (23 BIC on N1).
  Picks after a repeat behave like clean picks, not like picks after a
  non-match.
- **Slopes** (N1; the halves within about 0.1):

  | Class | Slope |
  |---|---|
  | match, first pick | 0.73 |
  | match, later pick, no earlier non-match | 1.69 |
  | match, pick after a non-match | 0.69 |
  | same | 1.28 |
  | dimensions | 0.95 |

  The 5 classes capture 79–85% of the 2PL's gain over Rasch with 4 extra
  parameters.

Stories 13–18 (Leipzig's retest form) aren't among the shared items, so the
invariance test never covers them, and the Stories study found them
non-invariant across languages. Decided 2026-11-24: keep the single scalar
model and state this as a caveat in the report and the release note.

## Metrics

Computed by `03_summaries/calibration/metrics.R <stage>` for every
calibration, per task × dataset unless noted. Each calibration's selected
models score both D0 and D1, giving the conditions above. This replaces the
earlier "own sample" vs "fixed sample" split.

**Definitions used throughout:**
- *Age window:* 5–13 years, first run per child. Report under-6s separately.
- *Retest pairs:* following the tasks paper, drop runs within 2 months of
  the child's previous run, then pair the first two runs when they are at
  most 8 months apart. Report only datasets with ≥ 20 pairs (so far only
  DE).
- *Empirical reliability:* var(θ̂) / (var(θ̂) + mean(SE²)), computed from
  scores, so every model type gets a per-dataset value.

**Reproduction check (passed 2026-11-11).** On R0→D0 (paper inputs), the
script reproduces:
- all 10 DE reliabilities in the paper to 3 decimals;
- 7 of 9 retest correlations exactly.

trog and vocab match once one child is excluded
(`2PAOjnbMxeLxztp2wtuR`, θ ≈ −5 on both CAT runs). The paper excludes that
child by hand; the script doesn't. That single pair moves trog's retest r
from .48 to .64, so Spearman ρ is reported alongside r.

1. **Counts:** runs, trials and distinct items at each filter step: raw →
   run exclusions (`ex_*`) → few valid trials → RT filter and item
   exclusions. The last two are combined because `02_scoring_prep.qmd`
   doesn't save the trials between them.
2. **Selected model per task:** the calibration × task matrix, the ΔBIC
   tables, and the differences from R0.
3. **Psychometrics for the selected model:**
   - empirical reliability;
   - r(score, age) and age slope (θ/year), with n and age range;
   - test–retest r and ρ, with n pairs and median gap, overall and within
     form (fixed–fixed, CAT–CAT; register row 25).
4. **Change between calibrations**, on the same scored data, against the
   previous calibration and against R0:
   - for common runs: score r, mean shift and SD ratio;
   - for common items: r of difficulties, items that move > 0.5 logits,
     responses per item × group (flag < 100; register rows 1–3), and
     |d| > 8.
5. **Model fit:**

   | Statistic | Scope | Use |
   |---|---|---|
   | logLik, AIC, BIC, SABIC, plus a finiteness check | every model | selection; underflow guard |
   | Convergence flag, EM iterations | every model (R0 records predate the field) | flag non-converged fits |
   | **Infit/outfit** | per item × group (groups extracted first; NaN on the pooled multigroup object) | Rasch item misfit, flag outside 0.7–1.3 |
   | **Q3 residual correlations** | multigroup tasks, pairs with ≥ 50 co-responses | local dependence; mainly ToM stories and SDS blocks |
   | **Person fit (Zh)** | runs, per group | share of aberrant runs (Zh < −2) per dataset; data quality, not used for exclusion |

   - **Dropped for speed:** M2/RMSEA/CFI on the by-language models (4–17 s
     each, and stalled for over 90 minutes on swr es-CO) and PV-Q1 (up to
     18 s per group).
   - **M2 on multigroup models fails** on sparse data (`diag(V)`
     non-positive).
   - **Q3 is skipped for by-language models,** since swr has hundreds of
     items and the computation grows with items squared.
   - **The Q3 flag:** |Q3 − mean Q3| > .2, for pairs with ≥ 200
     co-responses (decided 2026-11-24). At 50 co-responses, sampling error
     alone (about .14) made the flag catch about 10% of pairs. Not yet
     changed in `metrics.R`.
6. **Scale and score health:**
   - the reference group, and group means and variances;
   - shared items per task (items present in every group);
   - floor and ceiling: the share of runs with every item wrong or every
     item right;
   - the share of included runs with a score, and items in the scored data
     that the model lacks (runs with no model item go unscored);
   - the below-chance item × dataset screen on each new dataset, run before
     it enters a fit.

## Report

`03_summaries/calibration/calibration_report.qmd` reads every stage's
`metrics/` and `manifest.yml`, and labels everything with the notation
above. Sections:
1. Status and findings.
2. The calibrations.
3. The selected-model matrix.
4. Counts.
5. Psychometrics: dot plots per task across conditions, colored by dataset.
6. Stability of scores and items, including the release comparison
   (R0→D1 vs N1→D1).
7. Fit statistics.
8. An appendix on scale and diagnostics.

Plots use the tasks paper's settings (`levante-data-meta/plot_settings.R`,
with Paul Tol's palette for sites, as in `ms.qmd`'s `settings` chunk).

## Findings

The current results are in the report
(`03_summaries/calibration/calibration_report.qmd`), which computes them from
the metrics. In brief (N1 vs R0, on D1, rerun of 2026-11-12):
- rank order holds: scores correlate at r = .96–1.00, lowest for ToM;
- for the tasks whose model type is unchanged, means shift −0.24 to +0.10
  logits with the spread unchanged. This is the origin moving with Leipzig's
  larger sample;
- reliability, age correlation and retest barely depend on the calibration
  (median difference .005 in reliability), except for ToM. The data matter
  more than the models;
- Leipzig's H&F v2 runs are much weaker than its v1 runs (reliability .73
  against .92), under every calibration.

Data notes:
- **227 early Bogotá runs** (April–June 2024, no ages) are in v15_0 (D0) but
  not in v21_0 (D1). Treated as a deliberate cleanup of the raw dataset
  (decided 2026-11-24).
- **A few trials carry another task's items or are duplicated across runs**
  (e.g. 76 vocab trials with H&F items in D1). levantemodels #43 (merged
  2026-11-19) drops them, but N0/N1 predate it (see below).

## Order of work

Done:
1. Copied the paper inputs to `calibration/stage0_local/` (md5s match).
2. Ran P1–P7 and the stage config, fit N0 and N1, built R0→D1, and passed
   the pre-fit checks.
3. Wrote `metrics.R` and passed the reproduction check.
4. Added the memory exclusions and the H&F v2 form (#41, P9). Checked the
   levante-analysis fix register and added three below-chance exclusions.
5. Reran N0 and N1 with these changes (2026-11-12), scored every calibration
   on D0 and D1, and switched the metrics and report to the new labels.
   Checked N1 against the H&F, Stories and SDS studies.
6. Built A2 (levantemodels #42, #46; 2026-11-19) and added it to the report.

**Decisions of 2026-11-24:**
- H&F: Rasch scalar with estimated floors; ToM: Rasch scalar; SDS pending (see
  "Model selection").
- Stories 13–18: keep the single scalar model, with a caveat.
- Q3 flag: |Q3 − mean Q3| > .2 with ≥ 200 co-responses.
- **levantemodels fixes after 897e8b2** (#43 trial filter, #47 slider floor
  0.15 instead of 0.067, which affects math): too small to refit for on their
  own. Include them, with a new pin, in any refit made for another reason,
  such as a model change or new data.
- A2: leave the younger-sibling datasets (`*_intl_ys`) out of the added
  groups. They stay on the pooled prior until the younger-children stage.
- The pooled prior that leaves out added groups (#46) needs no further
  sign-off.

**Decisions of 2026-11-25:**
- Link to the previous scale (see "Scale linking"). N1L is built. A2 should
  be redone on N1L. (Reversed 2026-12-03: no linking; A2 is to be rebuilt on
  N1.)
- SDS: use an intermediate model with one slope per class of items, since it
  fits considerably better than Rasch and the 2PL and represents the datasets'
  variability better than Rasch. The classes are settled (see "Model
  selection"). It needs slope-class constraints in levantemodels' fitting,
  and SDS's scale breaks with this release, as ToM's does.
- Exclude story 13's false-belief item and `vocab_word_intersection` for
  es-CO and es-AR (see "Below-chance exclusions").
- Score the added sites with A2, with Math's differential item functioning
  documented. Its invariance check is now `item_dif.R` (see "Adding groups").
- Q3: applied in `metrics.R` (flagged only with ≥ 200 co-responses; the mean
  Q3 still uses pairs with ≥ 50).

Next:
7. Investigations:
8. Apply the decisions:
   - the H&F model override: done in N1L (`selection_overrides` in
     `stages.R`). In a refit, put it in `02_compare_models.qmd`.

   A refit is now needed, for the SDS slope classes and the story 13 and
   `vocab_word_intersection` exclusions. **Set-up decided 2026-11-25:**
   - keep D1's pinned raw versions, so the refit differs from N1 only in the
     decided changes;
   - refit both N0 and N1, keeping the staged design;
   - archive the current stages (`calibration/archive_*`) and refit in place
     under the same names.

   **Code changes before it (done 2026-11-25):**
   - levantemodels #48 merged (`2PLclass`, `sds_slope_classes()`; on N1's
     data it reproduces the 5-class BIC, 41,736.5). Pinned at e8e6561 in
     `stages.R` and `renv.lock`; this pin also has #43 and #47;
   - `01_fit_irt_modular.qmd` fits an SDS-only `2PLclass` candidate;
   - `02_compare_models.qmd` applies review overrides (H&F Rasch), with each
     override's reason kept in `mods_best.rds`;
   - the report labels `2plclass`;
   - `linking.R` reads the refit's selection;
   - N1L (`stage1b_linked`) needs no overrides. The SDS-Rasch variant stage
     is retired;
   - A2 is built on N1L (`base_stage = "stage1b_linked"`), on the new pin.
     `exclude_groups` leaves out the `*_intl_ys` datasets, and the report's
     A2 text follows A2's base;
   - `metrics.R` orders N1L before A2, and follows base stages to the fit
     data.

   **Done 2026-11-25.**
   - **The fetch notebook was missing #43's filters:**
     `01_fetch_task_data.qmd` rebuilds `process_trials()` by hand. Added
     there; D0 loses 27 trials, D1 786 (363 wrong-task) and D2 1,046.
   - **Selection:** SDS `2PLclass` on N1 (94 BIC ahead of the 2PL, 365 of
     Rasch) and also on N0. ToM Rasch on N1, 2PL on N0. H&F Rasch by
     override (the 2PL leads by 7.6).
   - **N1L:** linked tasks' means are within .03 logits of R0 on D1. SDS
     and ToM are unlinked.
   - **A2:** 20 groups from 3 datasets. Math still differs in all three
     (11–14% of items off), as does shape rotation at UTDT (polygon items).
   - The earlier fits are in `calibration/archive_*_20261125`.

   **Run order:**
   1. Archive `stage1a`, `stage1b`, `stage1b_linked`,
      `stage1b_linked_sds_rasch`, `stage2a_added`, and `stage2a`'s scoring
      prep.
   2. For `stage1a` and then `stage1b`: fetch, scoring prep, fit, compare,
      extract.
   3. Scoring prep for `stage2a`, on the new pin.
   4. `metrics.R` for `stage0`, `stage1a` and `stage1b`.
   5. `linking.R`, then `link_scale.R` and `metrics.R` for `stage1b_linked`.
   6. `add_groups.R` and `metrics.R` for `stage2a_added`.
   7. `item_dif.R` and `prior_scoring.R`.
   8. Render the report. Move to a levantemodels pin
   that includes #43, #47 and the slope-class constraints. Rerun the scoring
   prep and the fit, then relink with `linking.R` and `link_scale.R`. Redo A2
   on the relinked calibration, without the `*_intl_ys` datasets.
9. Then, if the 4-pilot models are settled: P8, the Cape Coast check, N2,
   N3.
10. Render the report. Choose the calibration whose models go to production.

After this repo's work, follow the handoff's rollout. Decided 2026-12-03:
every dataset is scored under the pooled prior, and the released models are
N1 (plus added groups) on N1's own scale, without linking to R0 (see "Group
priors in scoring" and "Scale linking").
1. **Release the registry and scoring table as v2_5 (R1).**
   - Release N1's models, or A2 rebuilt on N1, not N1L.
   - The scoring table needs a Leipzig swr row: v2_4 has none, though its
     registry has the de-DE model.
   - Upload order (levante-data-tools `scripts/registry/`):
     `sanitize_registry.R`, `upload_registry.R` (delete the old files first),
     then `update_registry_params.R` and `update_registry_group_params.R`.
   - The public registry gets only sanitized records. Keep the full records,
     and the fetched data, in a non-public Redivis dataset.
   - If A2 is used, add the `registry_version` column to `scoring_models`.
2. **Production processing:**
   - score every dataset under the pooled prior in `score()` (today it uses a
     dataset's own group when the model has it);
   - make production scoring attach `hf_form` (`score()` and
     `process_dataset:zr0v`);
   - use exclusions v4_3 plus the local exclusions, after moving them to the
     Airtable exclusions table;
   - pin a levantemodels that includes #43, #45, #46 and #47.
3. **Reprocess every site with `force_data_refresh.py`.** A registry change
   doesn't trigger reprocessing on its own.
4. **CAT parameters:** run `update_corpus_params.R`, deploy and promote the
   corpus, and name `corpus` in the dev → prod sync. The CAT ignores
   discrimination (core-tasks#449), so 2PL tasks are administered as Rasch.

The report serves as the release note. It must say that every task's scale
changes (no linking), not only SDS's and ToM's.

## Tasks paper

**Decided 2026-12-02:** the tasks paper moves from R0→D0 to N1 on D1 (D2's
pilot datasets are D1's versions, so D2 restricted to the pilots is D1), with
SDS 2PL by item class, Stories Rasch and H&F Rasch, and with every dataset
scored under the pooled prior. It doesn't wait for the production release.
Its scores were linked to R0 (N1L) until inputs v2.3 (2026-12-03), when
linking was dropped (see "Scale linking").

**Separation (2026-12-02):** levante-pilots builds the paper's inputs and
uploads them to the access-controlled Redivis dataset `levante_paper_tasks:2atc`
(D1 is under embargo). The paper reads only that dataset: its `inputs.R`
fetches a pinned version once into `inputs/` (gitignored) and rebuilds the
`.rds` files its chapters read. It no longer reads this repo.

- `calibration/build_paper_inputs.R` builds the inputs in
  `calibration/paper_inputs/` (`MD5SUMS`, `manifest.yml` and `schema.csv`
  tracked).
  - `registry_scores.rds` has only the selected models' scores, scored with
    `score_irt()`.
  - The pooled-prior scores match `prior_scoring.R`'s exactly.
  - `mod_stats.rds` is N1's, with the selected multigroup models' empirical
    reliabilities recomputed from the pooled-prior scores.
  - `mod_subgroup_stats.rds` (reliability by age group and sex) is computed
    from the paper's scores within each subgroup.
  - `mod_subgroup_bic.rds` (invariance across age group and sex) comes from
    `02_score_data/01_fit_irt/02_subgroup_invariance.qmd`, now run on
    stage1b (2026-12-03): configural and scalar versions of each
    site-invariant task's selected model (SDS's class model included), by
    age group and by sex. Scalar is preferred everywhere (ΔBIC 122–2,428).
  - Sex comes from the sites' demographic files (the mental-rotation paper's
    `sex_data_cleaned.rds`), with the caregiver survey's `ChildSexBirth` at
    D1's versions filling gaps (`stage1b/01_fetched_data/child_sex.rds`):
    2,080 of D1's 2,810 children, against 1,777 from the files alone. The
    two sources disagree for 25 of the 1,033 children both cover; the files
    win. Leipzig stays at 218 of 356 without newer site files.
  - SRE and MEFS are rebuilt from D1 as in `score_general.qmd`.
- `calibration/paper_inputs_tables.R` flattens the files into 16 tables:
  nested columns become long tables, every table gets a `row_order` column,
  and a 17th, `schema`, records each column's R class.
- `calibration/upload_paper_inputs.R` uploads the tables, reads them back,
  and releases only if each matches the local one exactly once classes and
  row order are restored. Then set `paper_inputs_version` in the paper's
  `inputs.R`. Its `paper_objects()` mirrors `paper_tables()` here; change
  them together.
- Versions: v1.0 held the files as files, v2.0 as tables, v2.1 added the
  `schema` table, v2.2 the subgroup BICs and the combined sex source, and
  v2.3 dropped the linking to R0, v2.4 added `child_subgroups` (each run's age
  group and sex) with factor levels in the schema, and v3.0 (2026-12-10) refit the subgroup BICs with age groups [5, 9) and
  [9, 13), and v3.1 (2026-12-11) added `item_counts` (items
  administered per task, for the paper's item count table), v3.2 corrected its Stories count to
  before item exclusions (89, not 84), v3.3 counts items from all pilot trials,
  before run exclusions too (Same & Different 61, not 58), v3.4 adds each
  task's maximum trials per administration from the same unfiltered trials,
  and v3.5 (2026-12-14; the one the paper reads) adds `item_exclusions` (each
  excluded item's reason and scope, for the item screening text) and excludes
  one glitched Memory run (1.0.0-beta.21, 83 trials) as buggy in the scoring
  prep. That run is no longer scored, but N1 was not refit without it. Redivis picks the tags itself. The paper's knitr cache keys on the version
  (`cache.inputs`), so a new version reruns every chunk.
- The child-level files were untracked from `02_scoring_outputs/scores/` and
  gitignored; their D0 versions stay in git history. The D1 copies promoted
  into `01_fetched_data/` and `02_scoring_outputs/` on 2026-12-02 aren't read
  by anything any more.
- The paper's `task_mods` (`_01-tasks.qmd`) names SDS `2plclass` and Stories
  `rasch`. Its text was updated to the N1 models and numbers (tasks-paper
  commits 2026-12-07 to 12-14).
- `link_scale.R` links the records' parameters but not their stored scores
  (`@scores`), so `levantemodels::scores()` on an N1L record (and on A2's,
  built from them) returns N1-scale scores, off by B. Scoring with
  `score_irt()` is unaffected. Moot since linking was dropped (2026-12-03).
