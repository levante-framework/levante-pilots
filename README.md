# levante-pilots

The psychometric models of the LEVANTE core tasks paper, "Creation and
validation of the LEVANTE core tasks: Internationalized measures of learning
and development for children ages 5-12 years" (Kachergis*, O'Reilly*,
Braginsky* et al.; preprint at
[https://osf.io/preprints/psyarxiv/r4dhw_v1](https://osf.io/preprints/psyarxiv/r4dhw_v1)).
This repository fits the IRT models that score the tasks on the four pilot
datasets and builds the inputs the paper's code
([tasks-paper](https://github.com/levante-framework/tasks-paper)) reads.

This is NOT the place to get LEVANTE data for further analysis: use the
official data release ([researcher.levante-network.org/data](https://researcher.levante-network.org/data))
and the `levante` R package. Later calibrations of the production scoring
models are maintained separately by the LEVANTE data team. Earlier
exploratory analyses of the pilots are on the branch `archive/exploratory`.

## Data and models

- **Data:** the pilot datasets of Bogotá and rural Colombia (Universidad de
  los Andes), Leipzig (MPI EVA) and Western Ontario, at the Redivis versions
  in `config.R`. Items are excluded per the released exclusions table plus
  `exclusions_local.csv`; runs with fewer than 10 valid trials after
  exclusions are dropped.
- **Models:** for each task, multigroup IRT models across datasets
  (Rasch and 2PL × configural, metric and scalar invariance), fit with
  `levantemodels` and `mirt`, with priors on item parameters (`config.R`).
  Vocabulary, Language Sounds and ROAR-Word are modeled by language.

### Model selection

Models are compared by BIC on the items every dataset shares. The task uses
the lowest-BIC model; if a configural model wins, it uses by-language models
instead. Exceptions and specifics:

- **Hearts & Flowers:** Rasch, chosen over the 2PL (ahead by 7.6 BIC) to keep
  one unit across the task's two forms. The second form's mixed-block items
  are split by response window and get estimated guessing floors (capped at
  0.5).
- **Same & Different:** a 2PL with one slope per class of items, five in
  all: three kinds of match-block picks, the "same" items and the dimension
  items (`levantemodels::sds_slope_classes()`).
- **Stories (theory of mind):** Rasch, by BIC.

### Scoring

Scores are expected a posteriori estimates. Multigroup models score every
dataset under the pooled prior (the equal-weight mixture of the four
datasets' latent distributions), so that the same responses get the same
score in any dataset; by-language models score each language under its own
sample's distribution.

## Running

Fetching needs access to the LEVANTE pilot datasets on Redivis (they are
under embargo). Everything after the fetch works offline.

1. R 4.5 with the packages in `renv.lock`; `levantemodels` and `mirt` must
   be the commits in `config.R` (the notebooks check).
2. `quarto render` runs the notebooks in `_quarto.yml`: fetch, scoring prep,
   fitting, model selection and extraction, and invariance across age group
   and sex. They write to `outputs/` (data gitignored, except
   `manifest.yml` and `exclusion_matches.csv`). Fitting takes about half an
   hour.
3. `Rscript 03_paper_inputs/build_paper_inputs.R` builds the paper's inputs in
   `outputs/paper_inputs/`; `outputs/paper_inputs/MD5SUMS` lists the files of
   the released version, so a rerun can be checked against it.
4. `Rscript 03_paper_inputs/upload_paper_inputs.R` releases them to the
   access-controlled Redivis dataset `levante_paper_tasks`, which the paper
   reads (maintainers only). The dataset also keeps the paper's models: the
   full model registry (every candidate model, as fitted) is in its file
   table `model_registry`, since the production scoring registry moves on to
   newer models.
