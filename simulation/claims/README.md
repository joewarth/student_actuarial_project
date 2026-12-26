# Claims Simulation

## Overview

This module generates five policy years (2022–2026) of synthetic personal auto
liability claim experience for the previously simulated Ohio market population.
It produces claim counts, ultimate indemnity losses, vehicle-level earned
exposure, driver accident histories, and dated claim transactions.

The objective is to create a realistic actuarial pricing exercise with
heterogeneous risk, substantial process variance, large losses, changing
reserving practices, and incomplete loss development. All experience is
synthetic; the dataset does not represent actual Ohio insurance claims or
market statistics.

**Instructor only:** This module contains the true data-generating process,
ultimate claim amounts, and future claim transactions. Do not distribute its
scripts, full RDS outputs, or diagnostics to students. If the portfolio
repository is public, keep these materials in a separate private instructor
repository.

## Folder structure

```text
simulation/claims/
├── README.md
├── R/
│   ├── 01_simulate_claim_frequency.R
│   ├── 02_simulate_claim_severity.R
│   ├── 03_adjust_total_loss_exposure.R
│   ├── 04_generate_driver_accident_history.R
│   ├── 05_simulate_claim_transactions.R
│   └── 06_validate_claims.R
├── data/
│   └── output/                 # Generated instructor-only RDS tables
└── diagnostics/
    └── tables/                 # Validation and analytical CSV exhibits
```

## Execution

Run all scripts from the project root using the project's R/renv environment.
Scripts use fixed random seeds (1201–1205 for claims generation). Restore the
project dependencies if required. The claims simulation requires the completed
population outputs under `simulation/population/data/output/` and
`simulation/population/data/processed/ohio_geography.rds`.

The driver violation history must also be generated before claims script 04.

```powershell
Rscript.exe .\simulation\population\R\12_generate_driver_violations.R

Rscript.exe .\simulation\claims\R\01_simulate_claim_frequency.R
Rscript.exe .\simulation\claims\R\02_simulate_claim_severity.R
Rscript.exe .\simulation\claims\R\03_adjust_total_loss_exposure.R
Rscript.exe .\simulation\claims\R\04_generate_driver_accident_history.R
Rscript.exe .\simulation\claims\R\05_simulate_claim_transactions.R
Rscript.exe .\simulation\claims\R\06_validate_claims.R
```

Population scripts 01–11 must already have completed successfully. If population
script 12 is rerun, rerun claims script 04 to restore the combined accident and
violation history. Revalidate after changing any upstream simulation inputs.

## Simulation methodology and outputs

Unless otherwise specified, RDS outputs are written to
`simulation/claims/data/output/`.

| Script | Purpose | Primary outputs |
|---|---|---|
| `01_simulate_claim_frequency.R` | Generate vehicle-term claim counts and dates. | `vehicle_frequency.rds`, `claim_events.rds` |
| `02_simulate_claim_severity.R` | Generate ground-up and policy-limited ultimate liability losses. | `policy_split_limits.rds`, `claims_ultimate.rds` |
| `03_adjust_total_loss_exposure.R` | Identify rare total-loss events and shorten the affected vehicles' coverage periods. | `vehicles_with_exposure.rds`, `total_loss_events.rds` |
| `04_generate_driver_accident_history.R` | Attribute claims to drivers, generate additional accident events, and rebuild the three-year driving history. | `driver_accident_events.rds`, `driver_accidents_violations_history.rds` (population output directory) |
| `05_simulate_claim_transactions.R` | Generate reporting delays, initial reserves, payments, reserve revisions, and settlements. | `claims_reported.rds`, `claim_transactions.rds`, `claim_development_truth.rds` |
| `06_validate_claims.R` | Independently reconcile the population, claims, exposure, driver histories, and transactions. | Final validation and summary CSVs; no generated RDS files are modified. |

### 01 — Frequency

- Approximately 97% of vehicle-policy terms are claim-free, with a maximum of
  three claims per term.
- Counts are simulated using a mixture of Poisson and negative binomial
  distributions, with varying rates and dispersion across risks.
- Risk depends on observable and latent driver, household, vehicle, policy,
  and census-tract characteristics, including nonlinearities, interactions,
  unobserved account and vehicle effects, spatial variation, and temporal trends.
- Driver characteristics are aggregated at the policy level for simulation;
  there is no permanent driver-to-vehicle assignment.
- Accident dates occur during the insured vehicle term.

### 02 — Severity

- Each claim has a single ultimate indemnity amount, potentially comprising
  property damage and bodily injury to multiple third parties.
- Claim types comprise approximately 70% property-damage-only, 29% ordinary
  bodily injury, and 1% severe bodily injury.
- Gamma, lognormal, and Pareto severity draws, heterogeneous parameters, and
  accident-specific random shocks produce substantial unexplained variability.
  Annual severity trend inputs vary by year (7%, 6%, 8%, and 5.5% after Year 1).
- Liability coverage is represented by fictional split-limit packages:
  25/50/25, 50/100/50, 100/300/100, 250/500/100, and 500/500/250
  (thousands of dollars; BI per person / BI per accident / property damage).
- Ordinary indemnity respects the applicable contractual limits. Four rare
  extra-contractual excess-of-limit claims simulate bad-faith situations.
- Large losses of at least $100,000 are retained, including claims reaching
  high-limit thresholds. No collision or comprehensive loss amounts are included.

### 03 — Total losses and exposure

Earned exposure is measured in car-years. A complete annual vehicle term earns
1.0 exposure. Fifty selected total-loss events (ten per policy year) shorten
coverage to the accident date, inclusive.

Selection favors severe accidents, particularly those involving both bodily
injury and property damage. Third-party damage is used only as a proxy for
collision intensity; no own-vehicle physical damage claim is created. Only the
last claim in a vehicle's final recorded term is eligible, ensuring no later
claim falls outside coverage and no totaled vehicle reappears.

### 04 — Driver accident and violation history

Each liability claim is attributed to exactly one eligible driver using the
underlying driver risk characteristics. Pre-entry accident history and a low-rate
nonclaim accident process (approximately 0.5% per driver-year) supplement
claim-backed accidents. Nonclaim events do not generate liability losses or
duplicate a known claim date for the same driver.

The combined driver history includes only events occurring within the three
years strictly before each policy inception. Existing minor and major
violations are preserved. All event sources remain private; students receive
event dates and types rather than the hidden accident-generating process.

### 05 — Claims reporting and development

- Reporting delays create genuine incurred-but-not-reported (IBNR) claims at
  historical valuation dates.
- First notice reserves are based on broad historical severity estimates for
  property damage and bodily injury, with noisy claim-level adjustments rather
  than direct knowledge of the claim's ultimate amount. The simulator uses
  prior-year aggregate ultimate severities as a proxy for these historical
  benchmarks, with pre-period benchmarks for the first year.
- A change in reserving practice on January 1, 2023 increases the reserve
  benchmark multiplier from 85% to 120%. Subsequent reserve reviews reflect
  that calendar-year change.
- Settlement durations are random and depend on claim type and size. Large
  bodily injury claims typically remain open much longer than property damage
  claims.
- Intermediate payments and reserve revisions are irregular, allowing both
  favorable and adverse incurred development. Reopened claims and recoveries
  are excluded for simplicity.

The transaction table stores **signed movements**, not cumulative balances.
At any valuation date, use transactions dated on or before that date:

```text
Cumulative paid loss  = SUM(paid_loss_change)
Outstanding case reserve = SUM(case_reserve_change)
Reported incurred loss = Cumulative paid loss + Outstanding case reserve
```

All claims ultimately reconcile exactly to their original simulated ultimate.
The private runoff extends through December 5, 2037, so eventual settlement
information must never be exposed in a historical student extract.

## Output table grains and keys

| Table | Record grain | Primary key |
|---|---|---|
| `vehicle_frequency` | Vehicle-policy term | `vehicle_id, policy_id` |
| `claim_events` | Claim occurrence | `claim_id` |
| `policy_split_limits` | Policy term | `policy_id` |
| `claims_ultimate` | Claim with ultimate loss | `claim_id` |
| `vehicles_with_exposure` | Vehicle-policy term with final earned exposure | `vehicle_id, policy_id` |
| `total_loss_events` | Selected total-loss occurrence | `claim_id` |
| `driver_accident_events` | Unique driver accident | `event_id` |
| `driver_accidents_violations_history` | Historical event on a driver-policy term | `driver_id, policy_id, event_id` |
| `claims_reported` | Claim header with report-time dates and identifiers | `claim_id` |
| `claim_transactions` | Claim transaction | `transaction_id` |
| `claim_development_truth` | Claim with full-runoff truth | `claim_id` |

## Final validation results

All **43 validation checks passed**. Cross-table identifiers, claim counts,
coverage periods, liability limits, driver history windows, and full-runoff
payments reconcile. Independent year-end valuations also reconcile to the
original incurred development exhibit.

| Metric | Final result |
|---|---:|
| Vehicle-policy terms | 1,693,649 |
| Earned car-years (rounded) | 1,693,626 |
| Driver-policy terms | 1,741,203 |
| Claims | 53,147 |
| Total ultimate losses (rounded) | $890,541,245 |
| Claims at least $100,000 | 1,439 |
| Total-loss events | 50 |
| Excess-of-limit claims | 4 |
| Unique driver accident events | 95,902 |
| Unique driver violation events | 349,730 |
| Driver history snapshot rows | 824,474 |
| Claim transactions | 229,766 |

### Annual ultimate experience

| Policy year | Calendar year | Earned car-years | Claims | Frequency | Average severity | Pure premium |
|---|---:|---:|---:|---:|---:|---:|
| 1 | 2022 | 332,516 | 10,010 | 3.01% | $15,245 | $459 |
| 2 | 2023 | 335,981 | 10,455 | 3.11% | $15,497 | $482 |
| 3 | 2024 | 338,991 | 10,551 | 3.11% | $16,494 | $513 |
| 4 | 2025 | 341,883 | 10,873 | 3.18% | $17,896 | $569 |
| 5 | 2026 | 344,255 | 11,258 | 3.27% | $18,414 | $602 |

### Development characteristics

Initial reserves equaled 86.7% of eventual ultimate losses for claims reported
in 2022, increasing to 121% in 2023 following the reserving practice change.
Twelve-month incurred-to-ultimate ratios were 77.0% in Policy Year 1 and
98.2% in Policy Year 2. At the end of Policy Year 5, only 57.3% of that year's
claims and 5.6% of its large losses had closed.

Diagnostic CSVs in `diagnostics/tables/` include frequency and severity
exhibits, driver history summaries, initial reserve adequacy, settlement
timing, closure statistics, and the cumulative incurred loss development
triangle. The final reconciliation files are:

- `final_claims_validation.csv`
- `final_claims_annual_summary.csv`
- `final_claims_valuation_summary.csv`

## Downstream student datasets

The completed simulation is input to the SQLite database construction and
account-level sampling process. The historical baseline workbook uses Policy
Years 1–3 valued at December 31, 2024; the refreshed indication uses Policy
Years 2–4 valued at December 31, 2025. Each extract must independently restrict
claim headers and transactions to its valuation date.

Policy Year 5 is the secret evaluation year. Students receive only eligible
prospective features, not ultimate loss, realized claim counts, realized
shortened exposure, later driver events, or future transactions. The full
policy-year loss experience and evaluation targets remain instructor-only.

Final claims validation confirms the generated source tables and reconstructed
valuations; the actual student-facing database and scoring extracts require
separate validation before distribution.
