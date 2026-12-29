# Instructor-only model evaluation and market competition

Evaluate the common Year 5 holdout once students submit their final pricing models. The Gini competition evaluates discrimination independently of pricing level; the market competition evaluates both pricing level and risk segmentation.

## Run a mock competition

From the repository root, using the existing R/renv environment:

```powershell
Rscript.exe .\evaluation\R\01_prepare_evaluation.R
Rscript.exe .\evaluation\R\02_generate_mock_submissions.R
Rscript.exe .\evaluation\R\03_validate_submissions.R
Rscript.exe .\evaluation\R\04_evaluate_gini.R
Rscript.exe .\evaluation\R\05_simulate_market.R
```

Stage 1 uses the common feature-only SQLite database and frozen incumbent in the existing student-data template staging area. It scores all 344,260 prospective vehicles, creates the common key reference, and writes an optional blank submission template at `data/submission_template.csv`. No hidden loss information is read.

Stage 2 writes 15 placeholder group CSVs under `submissions/mock/`. These include deliberate $1 and $1 million annual vehicle quotes, aggressive/conservative rate levels, and differently perturbed incumbent risk factors. They are not actual trained models and do not use hidden outcomes; the number of viable mock competitors is not predetermined.

Stage 3 validates every submission and writes the validation report. No missing, mismatched, duplicate, nonnumeric, nonfinite or nonpositive predictions are permitted. Extreme or constant quotes are warnings, not automatic rejection. Valid prices are rounded to the nearest cent, and submissions are aligned by ID regardless of row order. Evaluation fails closed if any file is invalid, if the group roster is wrong, or if a validated submission has changed.

Stages 4–5 alone access `student_data/data/private/year5_evaluation_truth.rds`. Every outcome must match an evaluation vehicle exactly once.

## Genuine student competition

Set `submission_mode <- "live"` in `R/00_config.R`, and drop one CSV per group into `evaluation/submissions/live/`. Optionally set `expected_live_groups` to the list of required group names without the CSV extension to detect missing entire submissions.

The mandatory three columns are:

```csv
policy_id,vehicle_id,prediction
P_EXAMPLE,V_EXAMPLE,750.25
```

Prediction is the **final annual vehicle premium in dollars**, after actuarial and model calibration. One file must cover all vehicles in the common Year 5 evaluation database. The CSV filename becomes the competitor's name. The example values above are illustrative; use actual evaluation keys.

Run stages 3–5 again. Rerun stage 1 if the common evaluation reference or incumbent changes. Do not run the mock generator for live submissions. Mock and live output directories are separate.

## Gini leaderboards

- **Mini-max:** pairwise ordered Gini matrix with row = challenger, column = reference plan. For each column, take the maximum Gini over other rows; minimize that maximum. Self comparisons are excluded.
- **Absolute:** maximize exposure-weighted standalone Gini.
- **Improvement over incumbent:** maximize ordered Gini with the incumbent as the reference plan. This is not the difference between standalone Ginis.
- All three competitions include the frozen incumbent. All eligible submissions retain their Gini ranks regardless of market performance.

Ordered Gini uses cumulative reference earned premium and cumulative actual ultimate loss, sorted by ascending challenger/reference quote. Ties are consolidated; multiplicative overall rate level does not change this metric. Numerically tied metrics share ranks (at 10 decimal places for Gini ranking).

## Market rules

The sum of all annual vehicle quotes determines each policy's price. The cheapest competitor wins the entire policy, all its vehicles and all ultimate claims. Exact cent ties use seeded, persistent policy-specific random priorities.

Market share uses policy counts over the entire common market. Gross written premium is the annual quote at inception. Earned premium is the sum of vehicle quote × actual earned exposure. All actual ultimate loss is allocated to the policy winner. Combined ratio = (ultimate loss + expenses) / earned premium, with expenses equal to the common expense ratio times earned premium.

Defaults in `R/00_config.R`:

| Parameter | Default |
|---|---:|
| Include incumbent in market | No |
| Expense ratio | 25% |
| Maximum combined ratio | 110% |
| Minimum policy market share | 1% |
| Optional minimum combined ratio | Disabled (set to 0.85 to enable) |
| Incumbent base rate (if participating) | $700 |

One competitor is eliminated per round, then every policy is requoted by the surviving competitors:

1. Among books with at least the minimum share and positive business, remove the competitor with the highest combined ratio above the ceiling.
2. If the optional floor is enabled and no such ceiling violation remains, remove the credible competitor with the lowest combined ratio below the floor.
3. Otherwise remove the least-competitive book below the minimum share, including any book with zero policies. Equal market shares are resolved by the highest average offered policy price, then competitor name.
4. Stop when all continuing groups meet the rules, or none remain. No group is reinstated after elimination.

This order prevents an extreme lowballer from immediately eliminating the other groups for temporary zero share. Small books are not judged by highly volatile combined ratios before their share is considered. The optional lower bound is a fictional contest rule, not a real-world premium-refund requirement.

Survivors are ranked independently by policy market share, lowest combined ratio, and written premium. Eliminated groups are listed under **Prices Too Low** (above the ceiling) or **Prices Too High** (insufficient share or optional floor breach), ranked within each category by first removal. Their results are from their elimination round, not the final round. The global removal order and exact reason are retained.

Changing market thresholds or incumbent participation only requires rerunning stage 5, provided the validated price submissions have not changed. Gini results remain unchanged. If every group is eliminated, the output explicitly reports no viable competitor rather than awarding a fictional winner.

## Exhibits

Under `output/mock/` or `output/live/`:

- `submission_validation.csv` and validation status
- `gini_report.html` (printable), `gini_pairwise_matrix.csv`, `gini_top_models.csv`, three Gini leaderboards
- `market_report.html` (printable), survivor and elimination leaderboards, complete round history, final policy assignments and separate share/combined ratio/premium ranks

Open the HTML exhibits in a browser; print to PDF if desired. All underlying CSVs can be opened in Excel.

A small independent regression fixture is included:

```powershell
Rscript.exe .\evaluation\tests\test_evaluation.R
```

Keep this module out of the student packages. Generated data, submissions, and private results are ignored by Git. Do not distribute private outcomes, policy assignments, or other groups' individual quotes.
