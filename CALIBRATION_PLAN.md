# Recalibration plan

Last updated 2026-12-17. Started 2026-11-10.

This recalibration refits the LEVANTE IRT models with:
- data collected since the last calibration;
- the processing fixes in `levantemodels`;
- the item-level findings in `levante-analysis/register/fixes.csv`.

It produces two things: the candidate production scoring models (release
v2_5) and the inputs to the tasks paper. Related files:
- `RELEASE_TODO.txt`: the checklist for the production rollout;
- `HANDOFF_item_exclusions.md`: how exclusions are applied;
- `03_summaries/calibration/calibration_report.qmd`: the results, which also
  serve as the release note.

## Status

**Settled:** N1, the new pipeline fit on the four pilot datasets at their
2026-11-10 versions (D1). Its models are final:
- SDS: 2PL with one slope per class of items;
- ToM (Stories): Rasch;
- H&F: Rasch, with estimated floors on the v2 mixed items;
- the other tasks: the lowest-BIC model, as in R0.

Every dataset is scored under the pooled prior, on N1's own scale, with no
linking to R0. The tasks paper already uses N1 on D1 (inputs v3.7).

**Release candidate:** A2, which is N1 with the other sites' datasets added
as groups, without a refit. Rebuilt on N1 on 2026-12-15 (the N1L-based A2 is
in `archive_stage2a_added_20261215`). The candidate scores
(`stage2a_added/02_scoring_outputs/scores/candidate_scores_2026-12-15.csv`)
score every dataset under the pooled prior; the pilot datasets' scores equal
the tasks paper's (inputs v3.5).

**CAT item parameters:** A3 (`stage2b_items`, 2026-12-17) is A2 plus 44 items
A2 lacks (11 Math, 21 Matrix, 10 ROAR-Word en-US, 1 SDS, 1 Vocabulary de-DE),
estimated from D3r with every A2 parameter fixed. D3r and A3 run on
levantemodels 055afdb (#50 merged, plus `matrix_downex_item15`'s recoded
answer), installed outside renv. The report's
"Item parameters for the CAT (A3)" compares the corpus's R0 parameters with
A3's, task by task. See "Item parameters for the CAT".

**Decided 2026-12-17:** A3 is released as v2_5, so that downex runs are
scored with their items and the CAT gets the new items. Vocabulary in
languages with no model is scored with the nearest locale's model
(es-AR and es-PE → es-CO, en-GB → en-US); nl-NL stays unscored until it has
its own model. N1 is refit on the current scoring prep before anything is
released, so that the code reproduces N1, A2, A3 and the paper's inputs (see
"Known discrepancies").

**In progress: N1 refit** (2026-12-17; previous N1 in
`archive_stage1b_20261217`). Then, in order: A2 on the new N1 (stage2a
re-prepped; `archive_stage2a_prep_20261217`), A3, metrics, item DIF, the
report, and paper inputs v3.8.

**Next:**
1. **Repository split** (below), after the refit chain and before the
   production rollout.
2. **Production rollout** of A3, tracked in `RELEASE_TODO.txt` (summary under
   "Release"), including CAT parameters to the corpus (step 4).
3. **Open:** confirm that Math is released despite the added sites'
   differential item functioning (see "Adding groups").
4. **Later, N2:** a full refit with the other sites included (see "Next
   calibration").

**Repository split** (decided 2026-12-17):
- **levante-pilots** (public) becomes the tasks paper's reference and is
  frozen once the paper is out: one pipeline, N1 on D1, through to the
  paper's inputs, with no stage system. Check: a fresh run reproduces
  `paper_inputs/MD5SUMS`.
- **A new private repo** takes the stage system (`stages.R`, stage
  directories, `add_groups.R`, `add_items.R`, metrics, the report, this plan,
  `RELEASE_TODO.txt`), the production release and later calibrations, made
  with `git filter-repo` on those paths: `levante-framework/levante-calibration`
  (created 2026-12-17, empty). Stage data and full registries go to the
  Redivis dataset `levante_metadata_calibration:0m1q` (created 2026-12-17,
  no version released; public access: overview only) as files, one version
  per stage change; git holds code, manifests, metrics and reports.
- **Exploratory notebooks** (`03_explore_tasks/`, most of `03_summaries/`,
  `old_prep_process/`, old fit code) leave levante-pilots' main but stay on
  an `archive/exploratory` branch.
- First tag the current state of `recalibration-2026-11`. Afterwards update
  levante-data-meta (`LEVANTE.md`, `ARCHITECTURE.md`), the paper's
  `inputs.R` comments, and the `release-paper-inputs` skill.

Known discrepancies:
- one glitched Memory run (1.0.0-beta.21, 83 trials) is now excluded in the
  scoring prep as buggy, but N1 was fit with it and wasn't refit;
- the English ROAR-Word run labelled de-DE is excluded as buggy since
  2026-12-17; only D3r was re-prepped with it. D1's and D2's preps still
  include it, but it's unscored (no German items), and the paper counts only
  core tasks' exclusions;
- since 2026-12-15 the scoring prep counts a run's valid trials after the
  item exclusions (before, runs left with < 10 trials by them were kept).
  In D1 this drops 234 runs (186 Pattern Matching, 47 ToM, 1 TROG) that N1
  was fit with; N1 wasn't refit, and the paper doesn't score them (v3.7).
  A2's data (`stage2a`) and candidate scores predate the fix and still
  include such runs; D3r's prep was rerun with it on 2026-12-17 (it drops 501
  Matrix and 91 ToM runs there, none with downex items).

## Notation

**Data** (raw versions of Bogotá, rural Colombia, DE, Western):

| Label | Data |
|---|---|
| D0 | the previously pinned versions: v15_0, v14_1, v14_1, v15_28 |
| **D1** | the versions as of 2026-11-10: v21_0, v20_1, v19_0, v19_5 |
| D2 | D1 + rfp1, rfp2, partner_mpib and Cape Coast |
| D3 | D2 + Boston, Sparklab, LangCog downex and Leuphana (younger children) |
| D3r | D3 at its 2026-12-15 versions, plus Tübingen (`beta_tubingen_de_main`, new) |

**Calibrations:**

| Label | What | Stage directory (`calibration/`) |
|---|---|---|
| R0 | the released models (`levante_metadata_scoring:e97h:v2_4`), fit on D0 with the old pipeline; identical to the August 2026 fit the paper used | `stage0_local/` (paper inputs), `stage0/` (scored on D1) |
| N0 | the new pipeline on D0 | `stage1a/` |
| **N1** | the new pipeline on D1 | `stage1b/` |
| **A2** | N1 plus D2's datasets as groups, no refit | `stage2a_added/` (data in `stage2a/`) |
| **A3** | A2 plus parameters for the items it lacks, estimated from D3r, no refit (for the CAT) | `stage2b_items/` (data in `stage2b_1215/`) |
| N1L | N1 linked to R0's scale. **Retired** | `stage1b_linked/` |
| N2, N3 | future full refits on D2, D3 | `stage2a/`, `stage2b/` (fetched, not fit) |

Once released, a calibration becomes R1. Earlier fits are kept in
`calibration/archive_*_<date>/`.

**Conditions** are written `calibration→data`, e.g. N1→D0 is D0 scored with
N1's models. Scored data always go through the new pipeline (except the
paper's R0→D0, kept to check that the metrics reproduce the paper).

| Comparison | Conditions | Question |
|---|---|---|
| Code | R0→D0 vs N0→D0 | What do the processing and modeling changes do? |
| New data | N0→D1 vs N1→D1 | How do the models change with the new data? |
| Sample | N1→D0 vs N1→D1 | How does the new data change the metrics under the same models? |
| Release | R0→D1 vs N1→D1 | What does releasing N1 change? |
| Added groups | N1→D2 vs A2→D2 | What does adding the D2 datasets as groups change? |

## The new pipeline

Every N calibration includes:
- the SDS match-block fix and status/gate items;
- the ToM uid and chance fixes;
- the downex matrix uids;
- levantemodels #43, which drops trials that carry another task's items or
  are duplicated across runs. `01_fetch_task_data.qmd` rebuilds
  `process_trials()` by hand, so the filters were added there too;
- the slider floor of 0.15 instead of 0.067 (#47, affects math);
- Hearts & Flowers v2 as its own form (below);
- exclusions v4_3 plus the local exclusions (below).

### Item exclusions

The local exclusions are in `calibration/exclusions_local.csv` (11 rows).
`02_scoring_prep.qmd` appends them to v4_3. They have been entered in
Airtable, and the file can go once a released exclusions version includes
them.

| Items | Scope | Reason |
|---|---|---|
| Memory: both length-8 items, `backward_3grid_len7`, `backward_2grid_len7` | all | fewer than 100 responses in the 4 pilots (counted per item, summed over repeats, which share a difficulty) |
| `vocab_word_cloak` (.05, n = 515), `math_fraction_28_39_712` (0, n = 32), `math_fraction_13_23_1` (.13, n = 127) | es-CO | below chance |
| `tom_story13_reality_known_false_belief` | es-CO, es-AR | below chance at every age in Spanish (.38 at 10+), against .89 at 10+ in de-DE; misfit under N1. A translation or key problem |
| `vocab_word_intersection` | es-CO, es-AR | below chance in es-AR at every age; flat with age in es-CO (.34–.46) while other languages reach .87–.99 |

**The below-chance screen** (`03_summaries/calibration/below_chance.R
<stage>`), run on every new dataset before it enters a fit:
- flag item × language accuracy below chance at one-sided binomial p < .01,
  with at least 20 responses;
- judge each hit by accuracy by age. A hit that rises with age is
  developmental and kept (e.g. the moral-reasoning story items and
  `swr_etsuriod` in D2).

**Kept on purpose:**
- the sparse items of matrix set 3 (DE's retest set; excluding them would
  leave its retest runs unscorable) and of swr (each child sees a small subset
  of a large bank);
- below-chance swr words in es-CO (can be by design in lexical decision,
  register row 19) and `matrix_set1_md_mat78` in es-CO (marginal);
- `math_fraction_512_16_14` in en-GB, where age and language are confounded.

**Sent to the Stories study and task teams, not excluded:** story 7's
false-belief item in Spanish (flat at about .4), story 13's in en-GB (about
.47), and the shape-rotation polygon keys (register row 20).

### Hearts & Flowers v2

Follows `levante-analysis/studies/2026-10_hf-v2-redesign` (levantemodels #41).
- **Form:** `hf_forms()` labels a variant v2 if any of its runs has more than
  32 mixed-block trials or its first run is on or after 2026-04-23. In D1,
  1,786 runs are v1 and 1,052 v2.
- **Coding:** v1 and v2's pure blocks keep the 2 s cutoff. v2's mixed trials
  are cut at their own windows (3, 2 and 1.5 s for trials 1–16, 17–32,
  33–48). Timeouts score incorrect.
- **Items:** the pure-block items are shared by both forms and anchor the
  scale. v2's mixed items are form-specific and split by window, e.g.
  `hf_heartsflowers_heart_switch_v2_1500ms`.
- **Floors:** in the Rasch model, the v2 mixed items get estimated guessing
  floors, capped at 0.5, shared across repeats and groups. On D1 they are 0.5
  at 3 s, .29–.46 at 2 s and .10–.44 at 1.5 s.
- **Caveat:** the common scale holds from about age 7. Cross-form comparisons
  for younger children aren't trustworthy.

## Model selection

Candidates per task: `multigroup_dataset` × {Rasch, 2PL} × {configural,
metric, scalar}, compared on the items every group shares, plus `2PLclass`
for SDS.
1. Choose the lowest BIC. If configural wins, the task uses `by_language`.
2. Report the full ΔBIC table.
3. Every task whose winner differs from R0 goes to human review. Review
   overrides are applied in `02_compare_models.qmd`, and each one's reason is
   kept in `mods_best.rds`.

**N1's differences from R0:**

| Task | R0 | N1 by BIC | Decision |
|---|---|---|---|
| H&F | Rasch scalar | 2PL scalar, by 7.6 | **Rasch scalar** by override: small margin, matches the H&F v2 study, allows estimated floors |
| SDS | Rasch scalar | 2PL-class scalar (94 ahead of 2PL, 365 of Rasch) | **2PL-class**, as the rule picks |
| ToM | 2PL scalar | Rasch scalar, by 83 | **Rasch scalar**, as the rule picks |

**SDS slope classes** (`03_summaries/calibration/sds_slopes.R`; levantemodels
#48, `sds_slope_classes()`). All 112 partitions of the match-block items by
subsets of seven features were fit on N1, on each half of N1's children and
on N0. The best in both halves and on N0 has five classes:

| Class | Slope (N1) |
|---|---|
| match, first pick | 0.73 |
| match, later pick, no earlier non-match | 1.69 |
| match, pick after a non-match | 0.69 |
| same | 1.28 |
| dimensions | 0.95 |

It captures 79–85% of the 2PL's gain over Rasch with 4 extra parameters.
Picks after a repeat behave like clean picks. Rasch would understate the
Colombian datasets' spread (SD 0.72–0.84 of Leipzig's, against 0.92–0.97).

**Caveat:** Stories 13–18 (Leipzig's retest form) aren't among the shared
items, so the invariance test doesn't cover them, and the Stories study found
them non-invariant across languages. They stay in the single scalar model,
with the caveat in the report.

## Scoring and scale

**Pooled prior.** Every dataset is scored under the pooled prior, the
equal-weight mixture of the calibration's datasets' latent distributions, so
that the same responses get the same score in any dataset. Added groups keep
their estimated distributions for the record but aren't part of the pooled
prior (#46).
- Under each dataset's own prior, the same responses score lower in a dataset
  with a lower mean.
- WLE, which uses no prior, gives almost the same gaps between datasets as the
  own priors (.97 of their size). So the own priors reflect gaps in the data
  rather than create them.
- The pooled prior shrinks gaps to about .82 of their size. WLE is noisier
  (reliability a median of .02 lower, up to .22 lower).
- Rank order within a dataset barely changes under any method (r ≥ .95).
- Analysis: `03_summaries/calibration/prior_scoring.R`.

**No linking.** N1 is released on its own scale: Leipzig's mean is 0 for
multigroup models, and each language's sample for by-language models.
- Because D1 adds Leipzig's later, older waves, N1's origin sits 0.06–0.49
  logits below R0's on the multigroup tasks (most for H&F), and by-language
  tasks shift by up to 0.4.
- Every site is rescored, so scores within a release stay comparable. The
  release note must say that every task's scale changes and that scores
  aren't comparable across releases.
- For N2, consider a fixed reference sample (e.g. each Leipzig child's first
  run), which would keep new waves from moving the origin.

## Adding groups (A2)

A2 scores sites that weren't in the calibration without refitting it, so
the pilots' scores don't change.
- **Estimated:** each added dataset's latent mean and variance, with every
  item parameter and N1 group fixed (`add_groups_multigroup()`, #42).
- **Datasets:** D2's datasets with at least 100 runs answering a model's
  items, per task. The younger-sibling datasets (`*_intl_ys`) are left out
  until a stage for younger children. Datasets left out are listed in
  `skipped_groups.csv`.
- **Models:** N1's selected scalar multigroup models. By-language models are
  copied unchanged.
- **Same pipeline:** `add_groups.R` stops if `stage2a`'s scoring prep used a
  different levantemodels from the base stage's.
- **Run:** `CALIB_STAGE=stage2a_added Rscript calibration/add_groups.R`
  (about 90 s; each task is saved once fit, so delete `02_scoring_outputs/`
  to start over).
- **Outputs:** the extended registry, `mods_best.rds` and `all_coefs.rds`,
  plus `added_groups.csv` (each group's runs, items, mean and variance with
  SEs) and `skipped_groups.csv`.

**Checks:**
- A2 scores D0, D1 and the datasets that aren't added exactly as N1 does;
- **scalar invariance for the added datasets**
  (`03_summaries/calibration/item_dif.R`): compare observed and expected
  accuracy per item × dataset, given the runs' scores.
  - An item is off if they differ by more than .10, with |z| > 3 and at least
    30 responses.
  - A dataset is flagged if its share of items off is more than 5 points
    above the highest among N1's datasets.

**Result** (rechecked on A2 on N1, 2026-12-15; unchanged): Math is the
only task where the added datasets clearly differ, with 11–14% of items off
against at most 2% in N1's datasets. Each site has its own profile (Berlin:
number identification; Sheffield: fractions; UTDT: arithmetic), which suggests
curriculum differences. UTDT's shape rotation is off on the polygon items.
Decision: score the added sites with A2, document Math's DIF, and address it
in N2 (e.g. partial invariance).

## Release

Tracked in `RELEASE_TODO.txt`. In brief:
1. **Registry and scoring table v2_5:**
   - release A3 (A2 with the CAT items; pending the decision under
     "Status"), with sanitized records in the public registry
     and the full records and fetched data in a non-public Redivis dataset;
   - upload with levante-data-tools `scripts/registry/` (sanitize, upload,
     then update the params and group params);
   - the scoring table needs the selected models, rows for the added
     datasets, the Leipzig swr row v2_4 lacks, and the language mappings.
2. **Production code:**
   - `score()` scores every dataset under the pooled prior;
   - production attaches `hf_form` before `recode_trials()`;
   - `process_dataset:zr0v` is pinned to levantemodels ≥ e8e6561;
   - decide whether production applies exclusions at all.
3. **Reprocess** every site with `force_data_refresh.py`, and spot-check
   against the candidate export.
4. **CAT parameters:** `update_corpus_params.R` (appends v2_5's rows), point
   the corpus at registry version v2_5, then deploy and promote the corpus. The CAT uses difficulty, discrimination and the
   corpus chance level (core-tasks#450); set the Math sliders' chance to .15.
5. **Release note:** the report. It must say that every task's scale changes,
   that SDS's and Stories' models change, and that German ROAR-Word is newly
   scored.

## Item parameters for the CAT

Decided 2026-12-15: estimate parameters for as many items as possible to
improve the CATs, including downex items, before a full refit. The new items
are estimated with every A2 item and group parameter fixed (fixed item
parameter calibration, as `add_groups_multigroup()` does for groups), so the
scale doesn't move again after v2_5. A full N3 refit waits for P8.
Since core-tasks#450 (2026-12-02) the CAT uses difficulty, discrimination and
the item's chance level (3PL), so 2PL items keep their slopes.

**D3r** (`stage2b_1215`, fetched 2026-12-15 on levantemodels e8e6561; 18
datasets with trials). The downex datasets have no new versions since
November (Sparklab v12_0, 490 runs; LangCog v14_0, 45). Boston grew to 1,100
runs, Leuphana to 291, and Tübingen has 48.

**Items without A2 parameters** with at least 100 responses (SRE, which isn't
IRT, left out; `scratch/` scripts, not committed):
- Math: 11 early-numeracy items (counting, identifying and comparing small
  numbers), 466–651 responses, from Sparklab and Boston (median age about 4).
  Every Sparklab run also answers a median of 18 items with parameters.
- Matrix: 15 downex items (149–154 responses, median age 4.2, Boston and the
  German young-child datasets), whose runs answer a median of 4–7 items with
  parameters; and `matrix_set3_md_mat5`, answered correctly by everyone, so
  not estimable.
- ROAR-Word: one word; about 12 more have 50–100 responses, nearly all easy.
- Items in the corpus that no child in D3r answered can't be estimated.

**Below-chance screen** (`stage2b_1215/below_chance.csv`, 19 cells): every
hit outside SRE rises with age (developmental, kept) or is already known
(Sheffield's fractions), except `matrix_downex_item18`: 0 of 28 in de-DE and
.16 of 123 in en-US (median age 3.8, chance .25). Its key is correct (task
team, 2026-12-17): it is too hard for these ages, so it is estimated.

**A3** (`stage2b_items`, built 2026-12-17 by `calibration/add_items.R`):
- **Method:** `add_items_multigroup()` and, for by-language models,
  `add_items_pooled()` (levantemodels #50). Every A2 item and group parameter
  is fixed (checked: the 2,817 A2 items' parameters are unchanged). New items
  are parameterized as their model's (Rasch; 2PL with slope classes for SDS),
  with floors at chance and the fit's priors (`irt_priors` in `stages.R`,
  shared with the fit notebook). Runs outside
  A2's groups that answered a new item form new groups (one per dataset with
  ≥ 100 such runs, the rest pooled; a pooled group under 100 runs is fixed at
  the pooled prior), whose means and variances are estimated with the items.
- **Settings:** every new item whose responses vary is estimated, however few
  its responses (decided 2026-12-17; a first build required ≥ 100 and held
  items 15 and 18, archived in `archive_stage2b_items_20261217`).
  `matrix_downex_item15` was miskeyed: levantemodels 055afdb recodes it
  (90 responses flip; accuracy .26 → .34), and D3r was re-prepped on it.
- **Result:** 44 items, all models converged (about 2 min):
  - Math: 11 early-numeracy items, difficulties −6.1 to −2.8 (SE .11–.22);
    Sparklab is a new group (488 runs, mean −4.65);
  - Matrix: 15 downex items, −5.7 to 2.9; item 15 at −1.35 (SE .62), item 18
    at 2.89 (SE 1.6, mostly the prior). Boston is a new group (125 runs, mean
    −4.46). Plus 6 set 2/3 items with 2–18 responses (SE 1.1–2.1);
  - ROAR-Word en-US: 10 words (36–218 responses); SDS: one 4-match item (13
    responses, its class's slope .69); Vocabulary de-DE: `vocab_word_potato`.
- **Not estimated** (one response value): 19 Matrix items, 10 German
  ROAR-Word items (always logged correct, cause unknown; levante-data-meta
  `KNOWN_ISSUES.md`), 2 Memory, 2 SDS, 1 ROAR-Word en-US. A de-DE run that
  served the English items (`u5MZUov0LEanWlfsfFAv`) is excluded as buggy in
  the scoring prep since 2026-12-17; it had added 120 one-response "items".
- **Corpus change, R0 → A3** (report, "Item parameters for the CAT"): 2,346
  → 2,861 items with parameters. 2,319 are kept, 498 are new in N1 (440 German
  ROAR-Word, 14 H&F v2, 14 each Vocabulary and ROAR-Word en-US), 44 are new in
  A3, and 27 are dropped (all excluded now).
- **Outputs:** `added_items.csv`, `no_var_items.csv`, `added_groups.csv` and
  `metrics/`; the registry and `all_coefs.rds` in
  `02_scoring_outputs/` (gitignored).

**Corpus update:** `update_corpus_params.R` (levante-data-tools) appends the
release's rows to the Airtable parameters table, each tagged with its
`model_registry_version`; the corpus specifies which version maps its items to
parameters. So A3's rows go in alongside R0's, and the CAT switches when the
corpus is pointed at v2_5. Items without v2_5 rows (the 27 dropped) then have
no parameters.

**Guessing floors:** the CAT takes an item's floor from its corpus chance
level, not the model's `g`. They differ for 41 Math slider items (model .15
since levantemodels #47, corpus .10); the corpus chance should become .15.

## Next calibration (N2, N3)

On hold until the release. N2 refits on D2, and N3 on D3.
- **Reference group:** pass `reference_group = "pilot_mpieva_de_main"`
  (#37). Otherwise mirt anchors the alphabetically first group
  (`partner_mpib_de_main`).
- **P8 (levantemodels, pending): group pooling and a one-step scalar fit.**
  - A dataset needs ≥ 100 runs on a task to be its own group. Smaller ones are
    pooled by site.
  - Configural models need every item in every group, so with about 20 groups
    the shared set shrinks. The invariance test therefore stays on the 4 pilot
    datasets, and its result is taken as evidence for scalar models.
  - Scalar models are fit in one step on all items, replacing the two-step
    fit. Rasch vs 2PL scalar are compared on all items.
  - Verify the method change on D1 (one-step vs two-step: expect r ≈ 1 for
    scores) so it isn't confused with the data change.
  - `by_language` tasks get their own model for a language with ≥ 200 runs.
    Smaller languages use the nearest locale's model.
- **Before fitting:** decide whether the younger-sibling datasets go into D2
  or D3, and run the Cape Coast data check (scoring coverage, the
  below-chance screen, age completeness; register rows 30 and 37).
- **Also:** partial invariance for Math, a fixed reference sample, and
  register rows 4, 10 and 33 (D2/D3 and matrix retest-set linking).

## Running the pipeline

How to run notebooks and scripts (renv, `CALIB_STAGE`, archiving, caching,
renders) is in `CLAUDE.md`. Specific to this calibration:
- **Pins:** levantemodels e8e6561 and mirt b8d16ef (`expected_packages` in
  `stages.R`, also in `renv.lock`). `stage2b_1215` and `stage2b_items` pin
  levantemodels 055afdb, installed in `calibration/lib/` and put first in
  `R_LIBS` (see `stages.R`). The rest of `renv.lock` is stale (written
  under R 4.6.0, lists `rlevante`); a full `renv::snapshot()` is a separate
  cleanup.
- **Stage config:** `calibration/stages.R` gives each stage its
  `dataset_spec`, exclusions version and `local_exclusions`. A stage that adds
  groups has `base_stage`, `data_stage`, `min_runs` and `exclude_groups`
  instead.
- **Stage outputs** (`calibration/<stage>/`): `manifest.yml`,
  `01_fetched_data/`, `02_scoring_outputs/` (registry, `mod_stats.rds`,
  `mod_selection.rds`, `mods_best.rds`, `scores/registry_scores.rds`,
  `all_coefs.rds`), `exclusion_matches.csv` and `metrics/`.

### Run order for a refit

1. For each refit stage (`stage1a`, `stage1b`): fetch, scoring prep, fit,
   compare, extract (`_quarto.yml` order).
2. Scoring prep for `stage2a`, on the same pin.
3. `metrics.R` for `stage0`, `stage1a` and `stage1b`.
4. `add_groups.R` and `metrics.R` for `stage2a_added`.
5. `item_dif.R` and `prior_scoring.R`.
6. Scoring prep for `stage2b_1215`, then `add_items.R` and `metrics.R` for
   `stage2b_items` (its levantemodels is in `calibration/lib/`; see
   `stages.R`).
7. Render the report.

Archive the stages being replaced first (`calibration/archive_*_<date>`).

### Metrics

`03_summaries/calibration/metrics.R <stage>` scores D0 and D1 with each
calibration's selected models, per task × dataset.
- **Definitions:**
  - age window 5–13, first run per child (under-6s reported separately);
  - retest pairs as in the tasks paper: drop runs within 2 months of the
    previous one, then pair the first two runs at most 8 months apart; report
    datasets with ≥ 20 pairs;
  - empirical reliability = var(θ̂) / (var(θ̂) + mean(SE²)).
- **Tables:** counts at each filter step; the selected model per task and
  ΔBIC; reliability, age correlation and slope, retest r and ρ (overall and
  within form); score and item changes between calibrations; fit statistics;
  scale and score health (group means and variances, shared items, floor and
  ceiling, coverage).
- **Fit statistics:** logLik/AIC/BIC with a finiteness check; convergence;
  infit/outfit per item × group (flag outside 0.7–1.3); Q3 for multigroup
  tasks (flag |Q3 − mean Q3| > .2 for pairs with ≥ 200 co-responses); person
  fit Zh (share < −2). M2 and PV-Q1 are dropped for speed.
- **Reproduction check** (passed): on R0→D0 the script reproduces the paper's
  DE reliabilities and retest correlations, given the paper's one
  hand-excluded child (`2PAOjnbMxeLxztp2wtuR`). Spearman ρ is reported
  alongside r for this reason.

### Report

`03_summaries/calibration/calibration_report.qmd` reads every stage's
`metrics/` and manifest: status and findings, the calibrations, the selected
models, counts, psychometrics, stability (including R0→D1 vs N1→D1), fit, and
a scale and diagnostics appendix. Plots use the tasks paper's settings
(`levante-data-meta/plot_settings.R`).

**Headline findings** (N1 vs R0 on D1):
- rank order holds (r = .96–1.00, lowest for ToM);
- reliability, age correlation and retest barely depend on the calibration,
  except for ToM. The data matter more than the models;
- Leipzig's H&F v2 runs are much weaker than its v1 runs (reliability .73
  against .92) under every calibration.

## Tasks paper

The paper uses N1 on D1 (D2 restricted to the pilots is D1) with the selected
models above, pooled-prior scores and no linking. It doesn't wait for the
production release.
- This repo builds the inputs (`calibration/build_paper_inputs.R` →
  `calibration/paper_inputs/`), flattens them into tables
  (`paper_inputs_tables.R`), and uploads them to the access-controlled
  Redivis dataset `levante_paper_tasks:2atc` (`upload_paper_inputs.R`, which
  releases only if the tables read back identically). D1 is under embargo.
- The paper reads only that dataset: its `inputs.R` fetches a pinned
  `paper_inputs_version`. Its `paper_objects()` mirrors `paper_tables()` here;
  change them together. A new version reruns every cached chunk.
- **Contents:** the selected models' pooled-prior scores; `mod_stats` with
  reliabilities recomputed from them; reliability and invariance by age group
  ([5, 9), [9, 13)) and sex (from `02_subgroup_invariance.qmd` on stage1b;
  scalar preferred everywhere); child sex from site files with the caregiver
  survey filling gaps; SRE and MEFS; item counts; and item exclusions.
- **Current version: v3.8** (2026-12-17): N1 refit on the current scoring
  prep. Earlier: v1.0 files, v2.0 tables,
  v2.1 schema, v2.2 subgroup BICs and the combined sex source, v2.3 no
  linking, v2.4 `child_subgroups`, v3.0 new age groups, v3.1–v3.4 item counts
  and maximum trials, v3.5 `item_exclusions` and the glitched Memory run
  excluded, v3.6 `age` in `run_exclusions`; v3.7 valid trials counted after
  the item exclusions (234 fewer runs scored).

## Decision log

- **2026-11-10:** scope set to the 4 pilot datasets; adding sites on hold.
  mirt ≥ 1.48.4 adopted as an underflow guard (no change on current models).
- **2026-11-11:** pipeline fixes P1–P7 done (fetch and exclusion handling,
  model comparison codified, broken scoring notebooks dropped from the
  calibration flow, reference group argument). N0 and N1 fit; metrics
  reproduce the paper.
- **2026-11-12:** memory sparse-item rule (not extended to matrix set 3 or
  swr); first three below-chance exclusions; H&F v2 form. N0 and N1 refit.
- **2026-11-19:** A2 built (#42). Groups that aren't added stay on the pooled
  prior of N1's datasets only (#46), since pooling added groups moved them by
  up to 0.12.
- **2026-11-24:** H&F Rasch by override; ToM Rasch; Stories 13–18 kept in one
  scalar model with a caveat; Q3 flag at ≥ 200 co-responses; `*_intl_ys` left
  out of A2; 227 early Bogotá runs missing from D1 accepted as a cleanup;
  levantemodels #43 and #47 to be folded into the next refit.
- **2026-11-25:** SDS slope classes; story 13's false-belief item and
  `vocab_word_intersection` excluded in Spanish; `item_dif.R` replaces the
  infit rule for added groups; A2's Math DIF documented. Decided to **link to
  R0's scale** and built N1L. Refit N0 and N1 in place on levantemodels
  e8e6561 (with #43, #47, #48); earlier fits in `archive_*_20261125`.
- **2026-12-02:** tasks paper moved to N1 on D1 and separated from this repo
  through Redivis. Pooled prior for every dataset.
- **2026-12-03 (with the team):** pooled prior confirmed. **Linking dropped**,
  since the prior change moves released scores anyway; N1L retired and A2 to
  be rebuilt on N1. Paper inputs v2.3.
- **2026-12-10 to 12-14:** paper inputs v3.0–v3.5 (subgroups, item counts,
  item exclusions, glitched Memory run).
- **2026-12-17:** CAT items: A3 built (`add_items.R`); `matrix_downex_item15`
  recoded (levantemodels 055afdb) and item 18's key confirmed; every new item
  estimated, without a response minimum; 2PL items keep their slopes, since
  the CAT is 3PL (core-tasks#450); priors shared with the fit (`irt_priors`).
- **2026-12-15:** A2 rebuilt on N1 (`base_stage = "stage1b"`). The same 20
  task × dataset groups are added; each group's mean differs from the
  N1L-based A2's by exactly the linking constant (0 for SDS and Stories), and
  A2 scores D0 and D1 exactly as N1. The item DIF result is unchanged.
  `export_scores.R` now scores every dataset under the pooled prior and drops
  the `scale` column (every task's scale is new). The report drops N1L from
  its comparisons. Scoring prep now counts valid trials after the item
  exclusions; paper inputs v3.7 drop the 234 D1 runs this excludes, without
  refitting N1.
- **2026-12-17 (later):** A3 to be released as v2_5; vocabulary in
  es-AR and es-PE scored with es-CO's model and en-GB with en-US's; nl-NL
  unscored until modeled. N1 refit on the current scoring prep, with A2, A3
  and the paper's inputs rebuilt on it. Repository split: levante-pilots is the paper's frozen reference, and
  the stage system moves to a new private repo, its data shared on Redivis.
