# Circular transfer prediction (ICE direct returns)

This folder (`code/circular_transfer_prediction/`) builds and compares models that predict whether a person transferred between ICE detention facilities will be **sent directly back to the facility they just came from** on their next move. All of the code is native R. DuckDB does the heavy SQL work, and every model reads the same feature files.

> **Status:** these scripts are a new R implementation of an earlier Python model tournament. R fits do **not** inherit the earlier Python validation results. They need to be assessed anew, and validation on data after June 2026 is not part of these scripts.

---

## Where this fits in the project pipeline

The pipeline runs in one direction, and each step only reads what the step before it wrote:

```
project root (~/)
│
├── 1. Data cleaning            <CLEANING_SCRIPT>          (other student)
│        ↓
├── 2. Pre-processing           <PREPROCESSING_SCRIPT>     (other student)
│        ↓  writes detention-stints-latest-*.csv and
│        ↓  detention-stays-latest_*.csv into data/processed/
│
└── code/circular_transfer_prediction/   (this folder)
         3. load_data.R        → labels + features (tune/select/final.parquet)
         4. model scripts      → predictions + model files
         5. compare_models.R   → metrics, calibration, paired Brier tables
```

> **TODO:** replace `<CLEANING_SCRIPT>` and `<PREPROCESSING_SCRIPT>` with the real file names and commands, and confirm the output folder they write to.

### Hand-off contract between pre-processing and this folder

`load_data.R` looks in the folder passed to `--data-dir` for CSV files whose names match these two patterns. Every column is read as text and parsed inside DuckDB.

**Stint files: `detention-stints-latest-*.csv`** (one row per detention stint)

| Column | Meaning / requirement |
|---|---|
| `stay_ID` | Stay key; must link to the stays file |
| `unique_identifier` | Person ID; exactly one per stay |
| `stint_ID` | Stint ID |
| `detention_facility_code` | Recorded facility code (required on every kept row) |
| `book_in_date_time`, `book_out_date_time` | Stint timestamps (book-in required on every kept row) |
| `stay_book_in_date_time`, `stay_book_out_date_time` | Stay timestamps; must agree with the stays file |
| `detention_release_reason` | Stint disposition; `transferred` marks a confirmed move |
| `duplicate_drop_row` | `true` rows are excluded; blank means `false` |
| `file_original`, `sheet_original`, `row_original` | Provenance back to the raw release |

**Stay files: `detention-stays-latest_*.csv`** (one row per stay; note the underscore)

| Column | Meaning / requirement |
|---|---|
| `stay_ID` | Unique, nonmissing |
| `unique_identifier` | Person ID |
| `stay_book_in_date_time`, `stay_book_out_date_time` | Stay start/end (end blank = open stay) |
| `stay_release_reason`, `stay_release_reason_simple` | `simple` values `released` / `deported` count as verified exits |
| `n_stints` | Must equal the number of non-dropped stints for that stay |

The label SQL **aborts** with an error rather than guessing when:
- a kept stint has no book-in time or facility code,
- stay IDs are missing or repeated,
- the kept stints for a stay do not match its `n_stints`, person, or start time.

If `load_data.R` stops with one of these errors, fix the problem upstream in cleaning or pre-processing. Don't patch it here.

---

## Quick start

From the project root:

```bash
# 1–2. Upstream cleaning and pre-processing (other student's scripts)
Rscript <CLEANING_SCRIPT>
Rscript <PREPROCESSING_SCRIPT>

# 3–5. This folder
cd code/circular_transfer_prediction
Rscript load_data.R --data-dir ../../data/processed --output-dir features
Rscript compare_models.R --folder features --output-dir results --run
```

`compare_models.R --run` fits every registered model at its saved settings, builds the blend, and writes the comparison tables. A full run fits eight learners on more than a million rows, so expect it to take a while.

The raw input folder and the `--output-dir` must not overlap, so use sibling folders. Feature inputs (`--folder`) and model results (`--output-dir`) also have to be different folders.

---

## Installation

R packages from CRAN:

```r
install.packages(c("DBI", "duckdb", "digest",          # loader (required)
                   "Matrix", "glmnet", "ranger",       # elastic net, extra trees
                   "lightgbm", "xgboost"))             # boosting models
```

**CatBoost** is not on CRAN. Install the binary that matches your OS and architecture from the [official instructions](https://catboost.ai/docs/en/installation/r-installation-binary-installation). For example, on Windows x86_64:

```r
install.packages("remotes")
remotes::install_url("https://github.com/catboost/catboost/releases/download/v1.2.10/catboost-R-windows-x86_64-1.2.10.tgz")
```

On macOS and Linux, use the matching binary from the same page. `extra_trees.R` needs a version of `ranger` that supports `min.bucket`, so update from CRAN if it complains.

If a package is missing, the scripts stop and print the install command. They never drop a model from a comparison without telling you.

---

## Files

All scripts sit at the same level and source each other by relative path, so **keep them together in one folder**.

| File | Role |
|---|---|
| `load_data.R` | Builds labels and features from the cleaned CSVs (original SQL embedded), checks them, and defines shared constants (`FEATURES`, `CODES`, `SEED = 812`, `THREADS = 6`) and `load_stage()` |
| `compare_models.R` | Shared fitting interface, CLI parsing, manifests, metrics, and the comparison driver |
| `overall_rate.R` | Baseline: training prevalence for everyone |
| `pooled_route.R` | Baseline: smoothed directed-route rate (strength 5); unseen routes get the overall rate |
| `elastic_net.R` | `glmnet` logistic elastic net (α = 0.2, C = 0.025, fit on up to 300k rows) |
| `extra_trees.R` | `ranger` extremely randomized trees (80 trees, depth 20, min leaf 15, up to 250k rows) |
| `histogram_gradient_boosting.R` | LightGBM, numeric features only: an *analogue* of sklearn's HistGradientBoosting, not a port |
| `lightgbm_model.R` | LightGBM with origin/destination codes as categoricals; also holds the shared `fit_lightgbm_native()` |
| `lightgbm_no_calendar.R` | Ablation: the same model without `calendar_day` |
| `xgboost_model.R` | XGBoost, CPU histogram trees (350 rounds, depth 5) |
| `catboost_model.R` | CatBoost with origin, destination, and route as factors (`has_time = TRUE`, 280 rounds, depth 8) |
| `equal_weight_blend.R` | Fixed equal-weight average of `lightgbm_no_calendar`, `lightgbm`, `elastic_net` |
| `RandomBasisRegressions.R` | **Not part of the pipeline.** Standalone teaching plots of random polynomial / RBF / Matérn basis regressions |

---

## Step 3: `load_data.R` (labels and features)

```bash
# From the cleaned CSVs
Rscript load_data.R --data-dir /path/to/data/processed --output-dir features

# Or from an existing labels file (skips the label step)
Rscript load_data.R --labels /path/to/ice_direct_return_labels.parquet --output-dir features
```

| Option | Default | Notes |
|---|---|---|
| `--data-dir DIR` | — | Folder that holds the stint and stay CSVs |
| `--labels FILE` | — | Use an existing labels parquet in place of `--data-dir` |
| `--output-dir DIR` | — | Required |
| `--threads N` | 6 | DuckDB threads |
| `--memory-limit` | `7GB` | DuckDB memory limit; DuckDB writes temporary files to a staging folder when it runs over |
| `--overwrite` | off | Replace existing outputs |
| `--strict-original` | off | Fail if counts differ from the archived extract (otherwise just a warning) |

**Outputs** (published only after every check passes):

- `ice_direct_return_labels.parquet`, `ice_direct_return_counts.csv` (only when built from CSVs)
- `tune.parquet`, `select.parquet`, `final.parquet`: one feature file per stage
- `data_loading_summary.rds`: counts, SHA-256 hashes, package versions, settings

In Positron or RStudio you can `source("load_data.R")` and then call `load_stage("features", "final")`, which returns `list(train, test)`.

### How the outcome is defined

A visit after the first in a stay is a *candidate arrival* if the inbound move is a confirmed transfer. Its label `direct_return` is:

- **TRUE**: the next recorded move is a transfer back to the origin facility code
- **FALSE**: the next move is a transfer somewhere else, **or** the person leaves custody through a verified release or deportation
- **Unknown (NA)**: the order or transfer evidence can't be established, or the stay is still open

There is no fixed time window: the outcome is whatever the next move turns out to be. Unknown outcomes are **never** counted as 0. Facility identity is the *recorded code* only, with no physical-site merging.

### Features

- **Rates** (shrunk toward the global rate known at the time): `asof_rate`, `route_rate` (strength 5), `origin_rate` (20), `destination_rate` (20), `recent_route_rate` (90-day, strength 10). Early history falls back to 0.062.
- **Time**: `arrival_hour`, `arrival_weekday`, `arrival_month`, `calendar_day` (days since 2022-10-01)
- **Counts / durations**: custody days, inbound hours, time since last arrival, prior arrivals in the stay and per person, 30-day route and destination volume, visit number, and history support counts (`route_labels`, and so on)
- **Categorical**: `origin_code`, `destination_code`, `route` (`origin>destination`)

The outcome-history features only use outcomes that were **resolved before** the feature date. The SQL checks this, and `load_stage()` checks it again.

### Time splits

| Stage | Training arrivals (resolved before cutoff) | Evaluation partition(s) |
|---|---|---|
| `tune` | before 2025-07-01 | `validation`: Jul–Sep 2025 (outcomes resolved by 2025-10-01) |
| `select` | before 2025-10-01 | `validation`: Oct–Dec 2025 (outcomes resolved by 2026-01-01) |
| `final` | before 2026-01-01 | `jan_mar` and `apr_jun` 2026 (unknown outcomes kept) |

For arrivals in an evaluation period, features are frozen at the cutoff date. The `tune` and `select` stages re-run the saved settings after the fact. They are **not** a fresh grid search, and January–June 2026 has already been looked at.

---

## Step 4: fitting individual models

Each model script works on its own:

```bash
Rscript elastic_net.R --folder features --output-dir results --stage final
Rscript xgboost_model.R --folder features --output-dir results --config max_depth=8
Rscript lightgbm_model.R --show-grid     # print saved settings and reference grid
```

| Option | Default | Notes |
|---|---|---|
| `--folder` | `features` | Folder with the stage parquet files |
| `--output-dir` | `results` | |
| `--stage` | `final` | `tune`, `select`, or `final` |
| `--threads` | 6 | |
| `--config k=v ...` | saved settings | Only keys listed in the script's `DEFAULT_CONFIG` |
| `--show-grid` | | Print the settings and exit |
| `--overwrite` | off | |

Run the blend only after its three members exist for the same stage and feature file:

```bash
Rscript equal_weight_blend.R --folder features --output-dir results --stage final
```

**Per-model outputs** in `results/`:
- `<stage>_<model>_predictions.rds`: evaluation keys, metadata, and `p_<model>`
- `<stage>_<model>_manifest.rds`: feature-file hash, config, package versions, script hash, fit time
- Saved model files: `.rds` (glmnet, ranger), `.txt` (LightGBM), `.ubj` (XGBoost), `.cbm` (CatBoost), plus `_preprocessing.rds`

The manifest is written last, so an interrupted run can't pass as a finished one.

---

## Step 5: `compare_models.R` (comparison)

```bash
# Fit everything, then compare
Rscript compare_models.R --folder features --output-dir results --run

# Compare predictions that already exist (no fitting)
Rscript compare_models.R --folder features --output-dir results

# Only some models
Rscript compare_models.R --folder features --output-dir results --models pooled_route elastic_net lightgbm
```

Registered model names: `overall_rate pooled_route elastic_net extra_trees hist_gradient_boost lightgbm lightgbm_no_calendar xgboost catboost top_three_blend`.

**Outputs** (`<stage>_…` in `--output-dir`):

| File | Contents |
|---|---|
| `_comparison_metrics.csv` | n, positives, prevalence, mean forecast, **Brier**, **log loss**, average precision, ROC AUC for all arrivals, each partition, each month, and subgroups (resolved by quarter end, new person, new stay, unseen route, route support 1–19 / 20+) |
| `_calibration.csv` | Reliability bins (0–.01–.02–.05–.10–.20–.40–.70–1) per period and model |
| `_paired_brier.csv` | Brier difference vs. `pooled_route` with approximate 95% CIs clustered by person |
| `_comparison_manifest.rds` | Run summary and links to each model's manifest |

Rows with unknown outcomes keep their forecasts and are counted in `unknown`, but they are left out of the scores.

### Checks that will stop a comparison

- A model was fit on a **different feature file** (SHA-256 mismatch). Regenerate its predictions.
- Arrival keys, outcomes, or metadata don't line up exactly. Models are never compared on a shared subset of rows.
- A blend member was re-run after the blend was built. Rebuild `equal_weight_blend.R`.
- `pooled_route` and `overall_rate` disagree on unseen routes.

---

## Workflow tips

- **Same features everywhere:** if you re-run `load_data.R`, re-run every model before comparing.
- **`--run` uses saved settings only.** To try another config, run that model's own script with `--config`, then compare without `--run`.
- **Changed data:** if the upstream cleaning changes the input, the counts will differ from the archived extract (`ORIGINAL_LABEL_COUNTS` in `load_data.R`). You'll get a warning, and earlier performance numbers no longer apply.
- **Reproducibility:** the seed is 812 and LightGBM runs in deterministic mode. Package versions are recorded in each manifest, and an upgrade can still shift predictions slightly.
- Rankings are **descriptive**. Nothing here re-selects, recalibrates, or overwrites the original frozen elastic-net model.

---

## Adding a model

Create `<name>.R` next to the others. Define `NAME`, `GRID`, `DEFAULT_CONFIG`, and:

```r
fit_predict(train, test, config, save_target, threads, seed)
# returns list(predictions = <numeric in [0,1], length nrow(test)>,
#              fit_seconds = <scalar>, implementation = <string>,
#              model_files = <optional paths starting with save_target>)
```

Then register it in `ICE_MODEL_SCRIPTS` and `ICE_ENGINE_DEPENDENCIES` in `compare_models.R`. Save external-pointer models with the package's own save function, not `saveRDS`.
