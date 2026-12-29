# Class Evaluation

Instructor-only workflow for the final Year 5 pricing competition. This module
does not fit student models, alter the class data or create any genuine
submissions. Leave the class version blank until a finalized class is ready.

## Set up a real competition

Edit `config.R`:

- Set mode to `"new"` and version to `""`.
- Set all three upstream versions, including the finalized class version.
  They must agree with the selected class's source versions.
- Set submission_mode to `"live"` for a live class. A test class is accepted
  only in `"mock"` mode.
- Review viability thresholds, tie seed and incumbent participation. The
  expense ratio comes from the finalized baseline's rate indication.

The original incumbent's current base rate is used by default. Its rate level
does not affect the theoretical Gini rankings, but it does affect the market
competition if incumbent participation is enabled. Switch
`incumbent_rate_basis` to `"selected"` to use the inherited indication's
selected base rate instead.

From the repository root, when submissions are available:

```powershell
Rscript.exe .\04_class_evaluation\R\00_initialize.R
Rscript.exe .\04_class_evaluation\R\01_prepare_reference.R
```

Initialization creates the version's submissions folder. Copy the students'
unchanged CSV files into that folder. Use exactly the group names configured
in the finalized class, such as group_01.csv and group_02.csv. Each file must
contain exactly these three columns (in any order):

```csv
policy_id,vehicle_id,prediction
```

Predictions are **annual vehicle premiums in dollars**, not pure premiums,
policy totals or relative factors. Each file must quote every evaluation
vehicle-policy term exactly once. Keys must match both vehicle and policy;
positive finite numeric quotes must round to at least one cent. Extreme or
constant prices are warnings, not rejection grounds.

After receiving every submission:

```powershell
Rscript.exe .\04_class_evaluation\R\02_validate_submissions.R
if ($LASTEXITCODE -eq 0) {
    Rscript.exe .\04_class_evaluation\R\03_evaluate_class.R
}
```

Read submission_validation.csv for detailed per-file errors and warnings.
Correct missing or invalid files and rerun step 02. The private Year 5
outcomes are never read before all group submissions pass. Changed submission
files invalidate the saved validation. Stage 03 rechecks their file hashes
before opening the private outcomes.

Dependencies: DBI, RSQLite, dplyr and openxlsx. If openxlsx is not already in
the project's renv, install it once using
`Rscript.exe -e "renv::install('openxlsx'); renv::snapshot()"`.

## Optional test competition

Do not run this now unless you want to test the complete workflow. First
prepare a finalized **test** class in Module 03. Use its explicit version
in this module and set submission_mode to "mock". After steps 00 and 01,
run the optional generator (only when the version's submissions folder is empty):

```powershell
Rscript.exe .\04_class_evaluation\R\generate_mock_submissions.R
```

It creates the configured number of quote files, using the actual class roster.
The first two are intentionally extreme ($1 and $1 million per vehicle); later
groups have varied rating factors and prices. No hidden outcomes are accessed
by the generator. These are placeholders, not trained models. Then run 02
and 03. Test and live runs are separate immutable versions and cannot be mixed.

An independent eight-vehicle regression fixture exercises key validation,
ordered Gini, policy-level competition, lowball and high-price eliminations,
an optional combined-ratio floor, and stable ties. It does not access the
actual population or a finalized class:

```powershell
Rscript.exe .\04_class_evaluation\tests\test_evaluation.R
```

## Competition definitions

**Discrimination.** The incumbent is always included. The pairwise matrix
has challengers as rows and reference plans as columns. Ordered Gini sorts
by increasing challenger/reference quote, integrates cumulative ultimate losses
against cumulative reference earned premium, and consolidates tied scores.
Absolute Gini uses earned exposure as the reference axis. The mini-max winner
has the lowest maximum off-diagonal column Gini; the absolute and incumbent-
relative winners have the highest corresponding Gini. Ties share ranks.

**Market.** Lowest total annual policy quote wins every vehicle and all
claims on that policy. Exact cent ties use fixed seeded random priorities.
Realized earned premium applies each vehicle's actual exposure; written
premium uses the full annual quote. The common expense ratio is multiplied
by earned premium; combined ratio is (ultimate loss + expenses) / earned premium.

Default market rules:

- Maximum combined ratio 110%.
- Minimum policy-count share 1% (prevents zero-business competitors from
  remaining ranked).
- Optional minimum combined ratio disabled; set min_combined_ratio to a
  value such as 0.85 if desired.
- Incumbent excluded from the market by default, while included in Gini.

Eliminate one competitor per round, then requote every policy:

1. Among competitors with meaningful share, remove the worst combined ratio
   exceeding the maximum as Prices Too Low.
2. If enabled, remove the lowest combined ratio below the optional floor as
   Prices Too High.
3. Otherwise remove the smallest share below the minimum, including zero
   business, as Prices Too High. Equal shares use the highest average offered
   policy price, then model name.

This priority prevents a lowballer from eliminating every other group for
temporary zero share. A lower combined-ratio floor is a fictional contest
rule rather than a real-world refund obligation. Surviving competitors are
ranked by share, lowest combined ratio, and written premium. Eliminations
retain global and within-category rank in removal order. If nobody survives,
the report explicitly shows no viable competitors. Gini results still apply
to all submissions, including eliminated competitors.

## Single report and audit files

    output/YYYYMMDD_vN/
        run_config.R
        run_manifest.csv
        submissions/
            group_01.csv
            ...
        submission_validation.csv
        validation.csv
        evaluation_results.xlsx
        FINALIZED

The workbook contains six report tabs: Winners, Gini rankings, Gini matrix,
Market results, Eliminations and Market rounds. Tables use defined units and
calculation footnotes. The round table records every active model's results
in each round. No duplicate HTML or leaderboard CSVs are written, and no
individual policy loss or winner assignment is released. Temporary reference
and validated-price RDS files are removed after successful evaluation.

Only distribute approved aggregate exhibits; the run directory contains
private submissions. Retain the original submissions, baseline truth,
version configuration, manifest and final report in private storage.
Everything under output is excluded from Git.

For a changed market threshold or corrected submission after finalization,
start a new version using the same finalized class and copy the original
submission files into it. Finalized versions are immutable. For an unfinished
draft, step 02 can be rerun without initialization; restart is blocked if
submissions are still in the draft folder, to prevent accidentally deleting
received files.
