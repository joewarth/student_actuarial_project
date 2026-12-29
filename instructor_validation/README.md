# Instructor-only student-proxy benchmark

Assess how much predictive signal a sophisticated model can recover using only information available to a student. This is a diagnostic of the simulation, not a model students receive.

**Keep this entire folder private.** It lives alongside `simulation/` and `student_data/`, not inside the templates or student packages. It includes a local ignore-all `.gitignore`; also add `/instructor_validation/` to the repository root `.gitignore` before committing anything. Deliver this folder separately to the instructor if needed.

## Method

- **Training:** one actual student group, Years 1–4, from its `history.sqlite`, evaluated December 31, 2025. Do not combine multiple group samples.
- **Target:** reported incurred loss / actual earned car-year exposure, weighted by earned exposure. No LDFs, trending, base rate calibration, loss capping, or ultimate-loss truth in the training labels. Incomplete incurred development is an intentional simplification of this preliminary assessment.
- **Predictors:** all exposed rating fields, policy-level driver aggregates, vehicle count and driver/vehicle ratio, observed prior account and vehicle claim experience known before inception, and 2020–2024 ACS ZCTA geodemographics. ZIP is a categorical feature. Raw identification fields, policy year, realized current-term coverage dates, exposure and current-term loss outcomes are excluded from the predictor matrix. No instructor simulation data or census tracts are used.
- **Incumbent:** frozen 100-band OLS rating plan; its risk factors are multiplied by $700. A constant premium scale does not affect ordered Gini. The incumbent is a benchmark, not a challenger input.
- **Tuning:** XGBoost `reg:tweedie` likelihood; Optuna TPE selects variance power, rounds, depth, learning rate, child weight, sampling and regularization. Five fixed, account-disjoint validation folds. All terms and vehicles belonging to an account remain in one fold. Maximize the mean fold-level ordered Gini of the challenger relative to the incumbent.
- **Holdout:** fit the selected specification on all four historical years, then predict all feature-only Year 5 vehicles. The separate evaluation script joins the predictions to the private Year 5 ultimate losses and earned exposure. No holdout result goes back into tuning.

The frozen incumbent was trained on the baseline Years 1–3, so the incumbent's baseline-year CV comparison is in-sample for the incumbent. The challenger itself remains account-out-of-fold. Use the independent Year 5 result for the credible comparison rather than treating the tuning metric as an unbiased holdout.

The student assignment ultimately uses Years 2–4 and selected development/trend adjustments. This Year 1–4, raw-incurred assessment deliberately deviates from the assignment to investigate recoverable signal quickly.

## Setup

Run from the main capstone repository root in the existing R/renv environment. A generated student package (default `group_01`) must already contain both SQLite databases, the frozen incumbent model and its scoring helper. The instructor's private Year 5 evaluation truth must exist for the final evaluation only.

Install any missing R packages in the project's environment: `xgboost` (version 3.0 or later for native factor predictors), `reticulate`, `DBI`, `RSQLite`, `dplyr`, `tidycensus`, `tigris`, `sf`. The ACS pull uses the existing Census API key configuration and caches its estimates locally.

Optuna is Python-based. Install it in the Python environment that R/reticulate will use; there is no Python modeling script.

```powershell
python -m pip install optuna
$env:RETICULATE_PYTHON = (Get-Command python.exe).Source
```

If needed, install the R dependencies using:

```powershell
Rscript.exe -e "renv::install(c('xgboost','reticulate','DBI','RSQLite','dplyr','tidycensus','tigris','sf'))"
```

Set the group, trial count, and thread count in `R/00_config.R`. The default is 20 trials times five folds (100 fits), so runtime depends on hardware; set `n_trials <- 2L` for a quick smoke test before the full study.

## Run

```powershell
Rscript.exe .\instructor_validation\R\01_prepare_validation_data.R
Rscript.exe .\instructor_validation\R\02_tune_xgboost.R
Rscript.exe .\instructor_validation\R\03_evaluate_year5.R
```

Run the three scripts in order and stop if any script fails. Do not rerun tuning in response to the Year 5 metric. If experimenting repeatedly after observing Year 5, that year is no longer an untouched holdout.

## Evaluation

The primary ordered Gini ranks ascending challenger / incumbent predicted price, with cumulative incumbent earned premium on the horizontal axis and cumulative actual ultimate loss on the vertical axis. Equal-relative-score ties are collapsed. Gini is one minus twice the area under the ordered Lorenz curve. Positive values mean improved segmentation of the incumbent's premium; zero means no gain under this ordering. This is **not** challenger absolute Gini minus incumbent absolute Gini.

The scripts also calculate standalone exposure-weighted absolute Gini for both models, the difference, and the reverse ordered Gini. Global multiplicative rate changes are irrelevant to these rank-based statistics.

Outputs are stored under `output/group_01/` (or the configured group):

- `training_summary.csv`, `predictor_missingness.csv`, `account_folds.csv`
- `optuna_trials.csv`, `best_cv_params.rds`, `best_cv_summary.csv`, `best_oof_predictions.rds`
- `student_proxy_xgb.ubj`, `feature_spec.rds`, `fitted_model_metadata.rds`, `feature_importance.csv`
- `year5_predictions.csv`, `year5_gini_summary.csv`, `year5_double_lift.csv`

For the reproducibility assessment, inspect `challenger_vs_incumbent_ordered_gini` in `year5_gini_summary.csv` first.

## References

- American Community Survey 2024 five-year detailed tables: https://api.census.gov/data/2024/acs/acs5/variables.html
- ACS extraction: https://walker-data.com/tidycensus/reference/get_acs.html
- XGBoost R DMatrix/categorical support: https://xgboost.readthedocs.io/en/stable/r_docs/R-package/docs/reference/xgb.DMatrix.html
- Optuna Trial API: https://optuna.readthedocs.io/en/stable/reference/generated/optuna.trial.Trial.html
