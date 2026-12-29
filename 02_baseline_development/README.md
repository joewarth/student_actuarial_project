# Baseline Development

Create and freeze one inherited report and incumbent model from a finalized
population version. This module is instructor-only.

## Execution order

From the repository root, set config.R and run the following scripts in order:

| Script | Output |
|---|---|
| 00_initialize.R | Version folder and frozen run settings |
| 01_prepare_baseline_data.R | Common baseline, full history pool, prospective features, private evaluation truth |
| 02_build_baseline_databases.R | Three validated SQLite databases |
| 03_prepare_baseline_work.R | Copies inherited reference scripts/workbooks; generates the three loss CSVs |
| 04_fit_and_score_incumbent.R | Fit incumbent, produce fixed risk factors and on-level premium CSV |
| 05_finalize_baseline.R | Reconcile saved workbook, freeze baseline, record summary and remove reproducible large staging files |

Do not initialize again between steps. Resume the same active run even if work
continues on a later day. Restart only if deliberately discarding the whole
unfinalized version. Steps 03–04 can be run as a single batch when the
population matches the original baseline.

## Completing the workbook

Open output/<version>/old_work/indications/workbooks/indication_baseline.xlsx.
The inherited workbook has the previous loss triangle and selections; premium
values from the earlier development were rounded and paid/outstanding values
were not populated. Paste the actual outputs from old_work/indications/output/
as values:

| CSV | Source | Destination on Data tab |
|---|---|---|
| incurred_loss_triangle.csv | A1:N13, including headers | A5:N17 |
| claim_count_triangle.csv | A1:O13, including headers | A23:O35 |
| loss_valuation_summary.csv | A1:D13, including headers | A40:D52 |
| incumbent_premium_experience.csv | A2:E13, data only | A59:E70 |

Clear the destination contents before each paste. Date cells must remain real
Excel dates. Review the development and trend selections, the weighted
indication and selected rate. Press Ctrl+Alt+F9, save, close Excel, then run
step 05. If loss selections changed, rerun step 04, paste the new premium CSV
and repeat. Do not run step 05 on an unsaved workbook.

## Version output

    output/YYYYMMDD_vN/
        data/
            baseline.sqlite
            year5_features.sqlite
        private/
            history_pool.sqlite
            year5_evaluation_truth.rds
        old_work/
            indications/
                R/
                sql/
                workbooks/
                    indication_baseline.xlsx
                    indication_template.xlsx
                output/                Instructor's reproducible CSV extracts
            model/
                R/
                sql/
                incumbent/
                    incumbent_ols_model.rds
                    incumbent_pricing_exhibit.csv
        baseline_summary.csv
        run_config.R
        run_manifest.csv
        validation.csv
        FINALIZED

Step 05 deletes only reproducible large RDS staging objects after validation;
it retains the source databases, instructor truth, selected workbook and
frozen model. A finalized version cannot be overwritten by the workflow.
The compact baseline summary records the key rates, loss amounts and data
sizes. The Excel workbook is the authoritative assumption and exhibit file.

## Student handoff (Module 03)

Each group receives precisely data/history.sqlite (the fixed baseline and
their distinct 70% Year 4 account sample, with updated claim development)
and data/evaluation.sqlite (all Year 5 prospective vehicle features, without
targets or shortened exposure). Do not distribute the private pool, truth,
instructor validation, intermediate objects, or the instructor's source CSVs.

Provide reference code, the completed workbook, blank workbook template, and
compact incumbent artifacts under old_work/. Use a whitelist when assembling
each group. Students copy old_work to new_work, preserve the incumbent artifacts,
and update the period/date parameters in their own new scripts. All reference
scripts point to ../data/history.sqlite by default. The instructor supplies a
local override to run those same scripts against baseline.sqlite.

The original OLS is deliberately unweighted, with the original main effects,
imputation, 100 score bands, and exposure-normalized smoothed factors. Its
target is the ultimate, prospectively trended incurred loss per earned car-year.
It does not need final premium/expense selections to fit. The rate indication
is used separately for selecting the new annual base rate. The student
challenge may use other model forms and exposure weights.
