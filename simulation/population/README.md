# Population Simulation

This directory contains the scripts used to generate the synthetic Ohio personal auto population that supports the student actuarial pricing project.

The population is generated before any claims or loss experience is simulated.

## Run Order

Run the scripts in the following order:

1. `01_build_geography.R`
   - Builds the Ohio geographic foundation using Census tract geometry and ACS data.
   - Census tract is the underlying simulation geography.
   - ZCTA is retained as the student-facing geographic variable.
   - Tracts are weighted using occupied household counts.

2. `02_generate_accounts.R`
   - Generates the initial Year 1 population of 200,000 synthetic household accounts.
   - Accounts are assigned to Ohio census tracts using household-based sampling weights.

3. `03_evolve_accounts.R`
   - Evolves the household population across five policy years.
   - County-level Census population trends determine modest geographic growth or shrinkage.
   - Existing accounts retain the same geography throughout their lifetime.
   - New accounts are added in growing areas and accounts are removed in shrinking areas.

4. `04_generate_policy_terms.R`
   - Creates one annual policy term for each active account in each policy year.
   - Policy terms are linked to persistent household accounts through `account_id`.

## Current Population Assumptions

- The simulation represents the broader Ohio household market rather than a single insurance carrier's book of business.
- Year 1 begins with exactly 200,000 active accounts.
- The simulation contains five policy years.
- Accounts represent households.
- Household geography is fixed throughout an account's lifetime; household moves are not modeled.
- Census tract is used internally for geographic simulation.
- ZCTA is the coarser geography ultimately available to students.
- Population growth and shrinkage are driven by recent county-level Census population trends.
- Generated `.rds` files are reproducible outputs and are not committed to Git.

## Outputs

Generated population data are written under:

`simulation/population/data/`

The primary outputs currently include:

- `processed/ohio_geography.rds`
- `output/accounts_year1.rds`
- `output/accounts.rds`
- `output/policy_terms.rds`

Future scripts will extend the population with household members, drivers, and vehicles.