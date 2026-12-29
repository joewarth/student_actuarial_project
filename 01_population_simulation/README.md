# Population Simulation

Generate and validate the full synthetic market across five policy years.
Only one frozen population will be used for repeated course offerings.

Run the scripts from the project root in numerical order:

| Script | Responsibility | Main output |
|---|---|---|
| 00_initialize.R | Create, restart or resume the selected run. | Saved run configuration |
| 01_build_geography.R | Preserve ACS and TIGER sources and build the Ohio tract geography. | intermediate/ohio_geography.rds |
| 02_generate_accounts.R | Generate Year 1 households and evolve the population across all five years. | intermediate/accounts.rds |
| 03_generate_policy_terms.R | Create annual terms for active accounts. | intermediate/policy_terms.rds |
| 04_generate_households.R | Sample persistent household type and size from the ACS. | intermediate/households.rds |
| 05_generate_household_members.R | Generate persistent people, relationships and ages. | intermediate/household_members.rds |
| 06_generate_drivers.R | Determine licensed driver eligibility and latent risk characteristics. | intermediate/drivers.rds |
| 07_generate_driver_violations.R | Simulate traffic violations and three-year history snapshots. | intermediate/driver_violation_events.rds and driver_accidents_violations_history.rds |
| 08_generate_vehicles.R | Generate vehicle ownership, characteristics and annual turnover. | intermediate/vehicles.rds |
| 09_generate_household_characteristics.R | Generate private household income, employment and homeownership. | intermediate/household_characteristics.rds |
| 10_generate_policy_characteristics.R | Generate policy rating characteristics and vehicle coverage. | intermediate/policy_characteristics.rds and vehicle_coverage.rds |
| 11_simulate_claim_frequency.R | Simulate liability occurrence counts and accident dates. | intermediate/vehicle_frequency.rds and claim_events.rds |
| 12_simulate_claim_severity.R | Simulate ultimate liability severity and apply split limits. | intermediate/policy_split_limits.rds and claims_ultimate.rds |
| 13_adjust_total_loss_exposure.R | Shorten vehicle coverage for rare total-loss events. | intermediate/vehicles_with_exposure.rds and total_loss_events.rds |
| 14_generate_driver_accident_history.R | Attribute liability accidents and complete the three-year driving history. | intermediate/driver_accident_events.rds and driver_accidents_violations_history.rds |
| 15_simulate_claim_transactions.R | Simulate claim reporting, reserve changes, payments and settlement. | intermediate/claims_reported.rds, claim_transactions.rds and claim_development_truth.rds |
| 16_validate_population.R | Independently reconcile all tables and freeze the version. | data/, validation.csv, FINALIZED |

Run Step 16 only after all earlier scripts have succeeded and any warnings
have been reviewed. Step 16 finalizes the version automatically after validation.
Paths listed as intermediate/ refer to an unfinished version; on finalization
this directory is promoted to data/ without duplicating the RDS files.

All generated files reside within the active output version.
The shared population assumptions and original seeds are specified in config.R
and preserved when initializing the run.

## Step 1: Geography

The first run requires Census access. A later version can point
geography_source_snapshot at an archived geography_inputs.rds instead of
downloading again. An existing snapshot in the active run is reused.

Source: source_data/geography_inputs.rds.
Output: intermediate/ohio_geography.rds, one record per eligible tract.

## Step 2: Accounts

The Year 1 population is sampled from ACS household weights. Each county's
Year 1 represented households are compounded annually at its 2020–2025 Census
population growth rate. Shrinking counties randomly remove households;
growing counties add households using their own tract sampling weights.
Accounts retain their assigned geographic location throughout their active life.

The two original random seeds are retained. No separate Year 1 account file
is written. The final persistent table stores inclusive entry and exit policy
years for every account.

Source: source_data/county_population_inputs.rds (Census county population
estimates, 2025 vintage). An existing snapshot is reused; the script's optional
county_source_snapshot parameter can point to an archived snapshot for a fresh run.

Output: intermediate/accounts.rds, one record per persistent account.

## Step 3: Policy terms

Expand each persistent account into one term for every active policy year,
including entry and exit years. Terms are January 1–December 31 of the
configured calendar year. Preserve the original policy-ID sequence by sorting
by policy year and account ID before assigning IDs.

Input: intermediate/accounts.rds.
Output: intermediate/policy_terms.rds, one record per account-policy-year.
This step is deterministic and creates no additional source archive.

## Step 4: Households

Sample household type and size from ACS Table B11016, conditional on the
account's tract. Use statewide proportions if a tract distribution is
unusable; represent 7+ person households as size 7. Preserve the account order
and original sampling seed. A fresh version can use an explicitly archived
snapshot via the script's archived_snapshot parameter.

Source: source_data/household_size_inputs.rds.
Input: intermediate/accounts.rds.
Output: intermediate/households.rds, one record per account.

## Step 5: Household members

Use ACS Table B11001 and the tract's age profile to determine household subtype
and householder age. Expand each household to its sampled size, assign family
relationships, then sample ages conditional on the householder's age.
The original demographic parameters and sequence of random draws are preserved.

Source: source_data/family_structure_inputs.rds.
Inputs: intermediate/accounts.rds, intermediate/households.rds,
intermediate/ohio_geography.rds.
Output: intermediate/household_members.rds, one record per persistent person.

## Step 6: Drivers

Use a persistent person-level licensing draw and the age-dependent licensing
schedule to determine the driver roster each year. A subset of children leave
the roster at age 22. Assign the original fixed latent Beta-distributed driver
characteristics, preserving the random draw order and seed.

The shared, non-executable helper R/driver_licensing.R contains the licensing
schedule. Both this step and the violation-history step use it,
avoiding duplicated licensing assumptions.

Inputs: intermediate/household_members.rds, intermediate/policy_terms.rds.
Output: intermediate/drivers.rds, one record per driver-policy-term.

Next, generate the driver violation histories before moving to vehicles and
claims. No claim data is required for violation generation.

## Step 7: Driver violations

Use the shared licensing schedule to infer historical licensing ages. Generate
minor and major violations independently of claims, conditional on persistent
driver traits, calibrating the annual Year 1 conditional frequencies to 0.12
and 0.008. Keep dated raw events and build rolling three-year snapshots at
policy inception. No event on or after inception enters a snapshot.

Inputs: intermediate/drivers.rds, intermediate/accounts.rds,
intermediate/policy_terms.rds.
Outputs:
- intermediate/driver_history_profiles.rds (private licensing and risk profiles).
- intermediate/driver_violation_events.rds (one row per unique dated violation).
- intermediate/driver_accidents_violations_history.rds (violation-only snapshots;
  the accident-history step will complete this table).

All event diagnostics and independent date-window checks are recorded in
validation.csv. This step does not require vehicles or claims.

## Step 8: Vehicles

Sample initial household vehicle counts from ACS tract-level availability,
adjusted toward the number of licensed drivers. No vehicles are assigned
to driverless households. At renewal, older vehicles are more likely to be
replaced; retained vehicles age and depreciate. Household driver additions
and departures can change vehicle counts. Generate observable vehicle
characteristics and private latent risk characteristics.

Inputs: intermediate/accounts.rds, intermediate/policy_terms.rds,
intermediate/drivers.rds, intermediate/ohio_geography.rds.
Output: intermediate/vehicles.rds, one row per vehicle-policy-term.

The original random draw order and simulation assumptions are retained.
There are no individual driver-to-vehicle assignments. Claim-caused midterm
exposure reductions will be applied later.

## Step 9: Household characteristics

Generate income, employment and homeownership conditional on tract-level
ACS attributes, household size and householder age. Evolve these features
annually, including job losses, new employment, retirement, income growth
and home purchases. Retirement and homeownership are absorbing states in
this simplified simulation. Preserve the original random draw order,
distributions and parameter values.

Inputs: intermediate/accounts.rds, intermediate/households.rds,
intermediate/household_members.rds, intermediate/policy_terms.rds,
intermediate/ohio_geography.rds.
Output: intermediate/household_characteristics.rds, one row per active
account-policy-year. These socioeconomic variables are private simulation
features, not direct student predictors.

## Step 10: Policy characteristics and coverage

Simulate credit score, payment plan, autopay, multi-policy indicator and
liability limit conditional on private household characteristics. A persistent
credit effect and annual mean reversion produce longitudinal credit scores.
Most renewal selections are carried forward; new policies or reviews
receive updated selections. Separately simulate full-coverage indicators
from vehicle age, vehicle value and household income.

Inputs: intermediate/policy_terms.rds, intermediate/household_characteristics.rds,
intermediate/vehicles.rds.
Outputs:
- intermediate/policy_characteristics.rds (one row per policy term).
- intermediate/vehicle_coverage.rds (one row per vehicle-policy-term).

The combined liability limit is retained for compatibility with the subsequent
split-limit claims severity simulation. Full coverage is an observable rating
feature; physical damage claims are not simulated. The original random draw
sequence and assumptions are preserved.

## Step 11: Claim frequency

Generate conditional vehicle-term claim counts from a mixture of Poisson and
negative binomial distributions. Frequency reflects nonlinear risk effects,
driver and vehicle characteristics, latent household and geographic risk,
interactions, persistent frailty and differential annual trends. Calibrate the
annual probability of at least one claim to the configured targets, assign a
distribution per risk, and cap realized counts at three. Expand the counts
into dated claim events ordered within policy term.

Inputs: intermediate/accounts.rds, intermediate/policy_terms.rds,
intermediate/drivers.rds, intermediate/vehicles.rds,
intermediate/policy_characteristics.rds, intermediate/household_characteristics.rds
and intermediate/ohio_geography.rds.
Outputs:
- intermediate/vehicle_frequency.rds (one row per vehicle-policy-term, including
  private conditional frequency and count-distribution information).
- intermediate/claim_events.rds (one row per dated claim event, before severity).

The original random draw order, risk functions and distribution calibration are
preserved. Annual frequency and first- and final-year segment comparisons are
recorded in validation.csv instead of separate frequency diagnostic exhibits.
Claim-free-rate deviations above 0.5 percentage points or capping of more than
0.1% of vehicle terms are review warnings, not automatic simulation failures.

## Step 12: Claim severity

Translate the existing combined-limit selection to the fictional split-limit
packages. For each existing occurrence, simulate property damage, ordinary
bodily injury or severe bodily injury using heterogeneous Gamma, lognormal and
Pareto mixtures, linked to private risk characteristics and a shared accident
shock. Calibrate Year 1 limited severity using independent pilot draws; apply
nominal and segment-specific trend to the ground-up losses.

Apply per-person and per-accident bodily injury limits and the separate
property damage limit. Include one designated extra-contractual payment in
each of Years 2–5, and ensure a small number of ordinary high-limit outcomes.
No occurrence counts or accident dates are changed.

Inputs: intermediate/claim_events.rds, intermediate/vehicles.rds,
intermediate/policy_characteristics.rds, intermediate/accounts.rds,
intermediate/household_characteristics.rds, intermediate/drivers.rds and
intermediate/ohio_geography.rds.
Outputs:
- intermediate/policy_split_limits.rds (one row per policy term).
- intermediate/claims_ultimate.rds (one row per claim event, including private
  ground-up, limited and ultimate amounts).

The original random draws and severity methodology are retained. Annual loss
diagnostics, claim types, liability packages, excess cases and first/final-year
segment summaries are recorded in validation.csv, rather than separate CSVs.
A realized Year 1 mean more than 15% from the calibrated target is a review
warning. The definitive incurred-loss development and total-loss exposure
adjustments occur in subsequent steps.

## Step 13: Total-loss exposure

Select at most ten existing accidents per policy year, with higher selection
weights for accidents involving both PD and BI and higher ground-up damage.
Only the final chronological claim in a vehicle's final recorded term can
trigger removal, and the accident date must precede scheduled expiration.
No claim counts, liability amounts or original vehicle attributes are changed.

Shorten vehicle (not policy) coverage to the inclusive loss date and calculate
earned car-years as covered days divided by scheduled term days. Full-year
terms earn one car-year even in a leap year. Verify that no claim occurs
outside adjusted coverage, that no totaled vehicle renews, and that each
shortened term corresponds to a selected event.

Inputs: intermediate/vehicles.rds, intermediate/policy_terms.rds,
intermediate/claims_ultimate.rds and intermediate/vehicle_frequency.rds.
Outputs:
- intermediate/vehicles_with_exposure.rds (original vehicle records plus dates
  and historical earned exposure).
- intermediate/total_loss_events.rds (private selected-accident audit table).

Annual exposure, claim frequency, pure premium and the highest short-term
pure premiums are recorded in validation.csv. The original sampling order and
eligibility rules are preserved. For prospective Year 5 predictions, never
expose actual shortened coverage or realized earned exposure.

## Step 14: Driver accident history

Attribute each existing liability claim to exactly one eligible driver on
the policy using individual age and latent-risk relativities. Generate
external accident experience before each driver's first observed term and
rare nonclaim accidents during observed driver terms (approximately 0.005
per driver-year). These additional events do not generate insured claims or
losses. No permanent driver-to-vehicle assignment is created.

Inputs: intermediate/drivers.rds, intermediate/policy_terms.rds,
intermediate/driver_history_profiles.rds, intermediate/driver_violation_events.rds,
intermediate/driver_accidents_violations_history.rds (the existing snapshot),
and intermediate/claims_ultimate.rds.
Outputs:
- intermediate/driver_accident_events.rds (private raw accident events with
  source and claim links where applicable).
- intermediate/driver_accidents_violations_history.rds (replaces the prior
  violation-only snapshot with the combined three-year history).

Every snapshot contains only dated accidents and violations preceding policy
inception. Raw event source labels and liability claim identifiers stay
private. Annual counts, event reconciliation and a sampled independent history
recount are recorded in validation.csv. The original random draw sequence is
preserved. Re-running this step rebuilds the combined snapshot instead of
appending to it.

## Step 15: Claim reporting and development

Generate reporting delays, first-notice case reserves, intermediate review and
payment transactions, and final settlements for all existing ultimate claims.
Initial reserve estimates use prior-year aggregate severity benchmarks (with
selected pre-period benchmarks for Year 1), broad property damage/bodily injury
groups and independent noise, not each claim's eventual ultimate. A reserving
practice change on January 1 of Year 2 raises the benchmark adjustment from
0.85 to 1.20. Larger and more complex claims tend to settle more slowly. Claims
are not reopened; payment movements are nonnegative, but outstanding case
reserves and incurred losses may rise or fall.

Input: intermediate/claims_ultimate.rds.
Outputs:
- intermediate/claims_reported.rds (one report-time claim header).
- intermediate/claim_transactions.rds (one signed paid/reserve movement
  per transaction).
- intermediate/claim_development_truth.rds (private settlement dates,
  benchmark information and ultimate truth per claim).

At any valuation date, include only headers reported by that date and
transactions posted on or before that date. Cumulative paid loss is the sum of
paid_loss_change; outstanding case is the sum of case_reserve_change; reported
incurred is the sum of these two balances. The private full runoff reconciles
to the original ultimate to the cent and releases all reserves at closure.
Neither the full header set, full runoff, eventual settlement dates, nor the
private diagnostics may be supplied directly to students.

The original simulation sequence is preserved. Initial reserve adequacy,
settlement timing and valuation diagnostics are recorded in validation.csv.
Exact paid, outstanding case, incurred and reported claim count by policy year
and valuation year are retained there for independent comparison in Step 16.
An unsuccessful reserve regime crossover or a latest-year closure percentage
above 85% is a review warning rather than a cause to resimulate claims.

## Step 16: Final population validation and release

Confirm every prior step has completed successfully in numerical order, all
required RDS files and source snapshots exist, and prior validation has no
unresolved failures. Independently reconcile account and household histories,
policy, driver and vehicle relationships, coverage and liability limits,
accident and violation snapshots, and the complete claim development history.
Reconstruct all paid, outstanding case, incurred and reported-count
development cells at each year-end and compare them to Step 15 at cent/count
precision. Verify the large-claim closure percentages independently.

The final checks and annual summary statistics are recorded in validation.csv.
If a check fails, the version remains unfinished and the failed assertion is
recorded. On success, the script moves the existing intermediate/ directory
to data/ and writes the FINALIZED marker through the shared workflow helper.
No simulation RDS files are regenerated or duplicated by this step.

Finalized version layout:

```text
output/YYYYMMDD_vN/
    data/              All 23 generated private population and claim RDS tables
    source_data/       Four archived Census input snapshots
    validation.csv     Persistent step-level and final integrity checks
    run_config.R       Saved simulation assumptions and seeds
    run_manifest.csv   Execution history and Git metadata
    FINALIZED          Validated release marker
```

Keep the entire finalized version in a private, durable archive. Git ignores
generated outputs and does not back them up. Downstream workflows must
reference the explicitly selected finalized version and read from its data/
directory. Do not distribute this archive to students: it contains hidden
simulation features, complete claim runoff and prospective outcome truth.

The finalization marker prevents further processing or restart through the
workflow utilities, but does not make files operating-system read-only. Use
a new version if the population needs to change. Student extracts require
their own separate leakage and integrity checks before distribution.

## Validation

validation.csv is the single persistent technical check table for the run.
A FAIL requires correction before proceeding; WARN indicates a metric requiring
review; INFO rows describe the data and
should be reviewed against the previously validated population. The manifest
records execution status. Do not rerun initialization with restart mode unless
intentionally clearing the unfinished version.
