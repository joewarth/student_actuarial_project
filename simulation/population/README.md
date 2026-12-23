# Ohio Personal Auto — Population Simulation

## Overview

This module generates a synthetic Ohio household and personal auto insurance market over five annual policy years (2022–2026). It provides the claim-free population underlying the actuarial pricing student project. The population represents a scaled synthetic market, not an individual insurer's book of business.

The modeling grain is one vehicle per policy term. Drivers and vehicles are maintained as separate relational tables linked through `policy_id`; no individual driver-to-vehicle assignments are imposed. Claims, claim transactions, prior accident and violation histories, and earned exposure are developed in the subsequent simulation phase.

## Directory structure

```text
simulation/population/
├── README.md
├── R/
├── data/
│   ├── raw/
│   ├── processed/
│   └── output/
└── diagnostics/
    ├── population_validation.csv
    └── population_summary.csv
```

## Reproducing the population

Run the scripts in numerical order from the repository root using R. Restore the repository's `renv` environment if necessary (`renv::restore()`). The scripts use packages including `tidyverse`, `here`, `tidycensus`, `tigris`, `sf`, and `lubridate`. Census data retrieval requires internet access and appropriate Census API configuration where applicable. Generated RDS files are intermediate artifacts rather than source-controlled inputs. Fixed random seeds support reproducibility conditional on the input data and software environment.

```powershell
Get-ChildItem .\simulation\population\R\*.R | Sort-Object Name | ForEach-Object {
    Rscript $_.FullName
    if ($LASTEXITCODE -ne 0) { throw "Failed: $($_.Name)" }
}
```

## Simulation scripts

| Script | Purpose | Principal output |
|---|---|---|
| `01_build_geography.R` | Construct Ohio census tract geography, ACS characteristics, and dominant ZCTA mappings. | `data/processed/ohio_geography.rds` |
| `02_generate_accounts.R` | Sample 200,000 initial households using tract household counts as sampling weights. | `accounts_year1.rds` |
| `03_evolve_accounts.R` | Evolve the account population using county-level population growth rates. | `accounts.rds` |
| `04_generate_policy_terms.R` | Generate one annual policy term per active account. | `policy_terms.rds` |
| `05_generate_households.R` | Generate household type and size using ACS distributions. | `households.rds` |
| `06_generate_household_members.R` | Generate household members, relationships, and ages at entry. | `household_members.rds` |
| `07_generate_drivers.R` | Generate longitudinal driver rosters, ages, marital status, and latent driving characteristics. | `drivers.rds` |
| `08_generate_vehicles.R` | Generate and evolve vehicle fleets, observable vehicle characteristics, and latent vehicle characteristics. | `vehicles.rds` |
| `09_generate_household_characteristics.R` | Generate longitudinal income, householder employment status, and homeownership. | `household_characteristics.rds` |
| `10_generate_policy_characteristics.R` | Generate longitudinal policy characteristics and vehicle coverage selections. | `policy_characteristics.rds`, `vehicle_coverage.rds` |
| `11_validate_population.R` | Validate relational integrity, longitudinal consistency, completeness, and vehicle-level join readiness. | `diagnostics/population_validation.csv`, `diagnostics/population_summary.csv` |

Unless otherwise specified, RDS outputs are stored in `data/output/`.

## Data sources and geographic design

- [American Community Survey (ACS)](https://www.census.gov/programs-surveys/acs): 2020–2024 five-year estimates for household demographics, income, employment, housing, vehicle availability, and commuting characteristics.
- [TIGER/Line geography](https://www.census.gov/geographies/mapping-files/time-series/geo/tiger-line-file.html): Ohio census tract boundaries.
- [Census geographic relationship files](https://www.census.gov/geographies/reference-files/time-series/geo/relationship-files.html): tract-to-ZCTA mapping based on dominant land-area overlap.
- [Population Estimates Program](https://www.census.gov/programs-surveys/popest.html): 2020–2025 county population estimates used to approximate annual household population growth.

Census tracts are the underlying geographic unit for simulation. Student-facing geographic information is limited to ZCTA-based `zip_code`. ZCTAs approximate postal ZIP codes but are not identical to them. Accounts are sampled using household counts rather than population counts. Geographic characteristics are held fixed across policy years; missing selected ACS characteristics are imputed hierarchically using ZCTA, county, and statewide information.

## Population design and assumptions

### Accounts and policy terms

- The initial population contains 200,000 accounts, each representing a household.
- County growth rates determine account additions and removals. These changes represent market population evolution, not carrier acquisition or retention.
- Accounts retain their original geographic location throughout the simulation.
- Each active account receives one annual policy term, effective January 1 through December 31 (inclusive).
- Households without vehicles remain in the master population but do not contribute insured vehicle exposure.

### Households and drivers

Household type and size are sampled from tract-level ACS distributions. Household size is capped at seven. Members are assigned relationships and ages using heuristic demographic distributions. All household members are retained, including children who are not yet eligible to drive.

Drivers enter the roster according to age-dependent licensing probabilities beginning at age 16. A persistent licensing draw supports longitudinal consistency. Some children leave the driver roster at age 22; household composition itself is otherwise fixed during an account's active lifetime. Births, deaths, marriage changes, and geographic moves are not explicitly simulated.

Observable driver characteristics include age and marital status. Persistent latent characteristics include driving skill, risk taking, attention level, and night-driving propensity. Accident and violation histories and related risk propensities are deferred to the claims/risk simulation.

### Vehicles

Vehicle counts depend on local ACS vehicle availability and household driver counts. Households without active drivers receive no vehicles. Vehicle fleets evolve through acquisitions, age-dependent replacements, and changes in driver counts.

Vehicle characteristics include age, value, body type, annual mileage, use, performance class, safety class, and ZCTA. Latent characteristics include repair complexity, parts cost level, occupant protection, and vehicle condition. Retained vehicles age and depreciate annually; condition deteriorates over time. The acquisition year records first appearance in the simulated population, not necessarily the actual original purchase year.

Drivers are not assigned to individual vehicles. Students determine how to summarize or otherwise incorporate policy-level driver information into vehicle-level models. The incumbent model will use simple averaging of numerical driver characteristics.

### Household socioeconomic characteristics

Household income is generated using tract median income, household size, householder age, employment status, and lognormal variation. Employment status describes the householder, while income describes the entire household.

Income evolves using nominal growth and employment-related adjustments. Employment transitions include job loss, reemployment, and retirement. Homeownership depends on geographic ownership rates, age, and income. Renters may become homeowners without changing tract; ownership is retained thereafter. These characteristics are simulation-only inputs.

### Policy and coverage characteristics

Policy-level observable characteristics include credit score, payment plan, autopay indicator, multi-policy indicator, and liability limit. They depend probabilistically on latent socioeconomic characteristics. Credit scores range from 300 to 850 and evolve gradually. Other selections generally persist across renewals.

Full coverage is selected at the vehicle-policy-term level based on vehicle age, value, and household income. It represents comprehensive and collision coverage selection but is used only as an observable characteristic: physical damage claims are not modeled. Liability limits are synthetic single combined limits of $65,000, $100,000, $300,000, $500,000, or $1,000,000, rather than statutory split limits. Paid-in-full policies are classified as not using autopay.

## Relational data structure

| Dataset | Grain / primary key | Records |
|---|---|---:|
| Geography | Census tract (`tract_geoid`) | 3,150 |
| Accounts | Account (`account_id`) | 202,264 |
| Households | Account (`account_id`) | 202,264 |
| Household members | Member (`member_id`) | 471,763 |
| Policy terms | Policy term (`policy_id`) | 1,003,064 |
| Drivers | Driver and policy year (`driver_id`, `policy_year`) | 1,741,203 |
| Vehicles | Vehicle and policy year (`vehicle_id`, `policy_year`) | 1,693,649 |
| Household characteristics | Account and policy year (`account_id`, `policy_year`) | 1,003,064 |
| Policy characteristics | Policy term (`policy_id`) | 1,003,064 |
| Vehicle coverage | Vehicle and policy term (`vehicle_id`, `policy_id`) | 1,693,649 |

Accounts link to geography through `tract_geoid`. Household members link to accounts through `account_id`; drivers also link to members through `member_id`. Drivers, vehicles, and policy characteristics link to policy terms through `policy_id`. Household characteristics link through `account_id` and `policy_year`. Vehicle coverage links through `vehicle_id` and `policy_id`.

A direct join between driver and vehicle tables can multiply vehicle rows when a policy contains multiple drivers. Aggregate driver information to the desired grain before joining to a vehicle-level modeling dataset.

## Final population statistics

Validated run: December 23, 2026.

| Policy year | Calendar year | Households / terms | Terms with vehicles | Drivers | Vehicles | Project use |
|---:|---:|---:|---:|---:|---:|---|
| 1 | 2022 | 200,000 | 180,444 | 340,608 | 332,521 | Historical |
| 2 | 2023 | 200,301 | 181,251 | 344,834 | 335,985 | Historical |
| 3 | 2024 | 200,607 | 181,868 | 348,571 | 338,996 | Historical |
| 4 | 2025 | 200,921 | 182,307 | 352,072 | 341,887 | Newly available experience |
| 5 | 2026 | 201,235 | 182,626 | 355,118 | 344,260 | Hidden evaluation |
| **Total** | | **1,003,064** | **908,496** | **1,741,203** | **1,693,649** | |

Annual totals count repeated entities across policy years. Across all five years, the population contains 202,264 unique accounts, 361,272 unique drivers, 496,767 unique vehicles, and 795 represented ZCTAs.

| Characteristic | Year 1 | Year 5 |
|---|---:|---:|
| Drivers per household | 1.70 | 1.76 |
| Vehicles per household | 1.66 | 1.71 |
| Vehicles per insured policy | 1.84 | 1.89 |
| Mean driver age | 47.5 | 50.0 |
| Mean vehicle age | 11.7 | 10.2 |
| Mean vehicle value | $16,332 | $18,435 |
| Mean annual mileage | 10,701 | 10,697 |
| Median household income | $67,872 | $75,172 |
| Homeownership rate | 64.4% | 66.5% |
| Mean credit score (rounded) | 700 | 702 |
| Paid-in-full rate | 24.5% | 24.8% |
| Autopay rate | 53.2% | 53.0% |
| Multi-policy rate | 43.2% | 43.4% |
| Mean liability limit | $345,617 | $349,763 |
| Full coverage rate | 48.7% | 61.4% |

## Validation

The final validation run passed **111 of 111 checks**, with zero violations.

| Category | Checks passed |
|---|---:|
| Primary keys | 21 |
| Referential integrity | 10 |
| Temporal consistency | 9 |
| Household composition | 6 |
| Drivers | 13 |
| Vehicles | 22 |
| Characteristic completeness | 6 |
| Characteristic validity | 10 |
| Missing values | 10 |
| Modeling readiness | 4 |
| **Total** | **111** |

All ten datasets contain no missing values. A temporary join of the vehicle population to the required policy, household, geography, coverage, and driver-count inputs preserved all 1,693,649 vehicle-policy-term records without duplicate keys or missing values. This joined dataset is not saved. Validation diagnostics are retained as CSV files in `diagnostics/`.

## Known limitations

- The population is synthetic and scaled; ACS-informed distributions and insurance characteristics are not fully calibrated to observed market microdata.
- A single ACS vintage is used across all years, and county population growth is a proxy for household growth.
- Fixed household composition and simplified demographic transitions cause the driver population to age over time.
- The vehicle acquisition and replacement process produces a progressively younger and more valuable fleet.
- Homeownership and full coverage rates increase over time; these trends are accepted artifacts of the simulation rather than independently estimated market trends.
- Employment transitions are simplified; individuals outside the labor force do not explicitly reenter employment.
- Latent driver traits are fixed and initially sampled independently. Socioeconomic and policy relationships are heuristic.
- Calendar-year policy terms simplify actual insurance effective-date and renewal patterns.
- Structural validation establishes internal consistency, not empirical realism or predictive validity.

## Next phase: risk and claims simulation

The validated population is the starting point for generating driver risk histories, vehicle-level claim frequency, ultimate claim severity, and claim development transactions. The project models liability losses only. Earned car-year exposure will generally equal one, with fractional exposure where a simulated total-loss event removes a vehicle midterm. Any such removal must be reconciled with subsequent vehicle records and claim eligibility.

Latent variables and tract-level inputs will remain available to the simulation but will not be included directly in the student-facing insurance data. The final claims simulation will require its own calibration and validation before student datasets and hidden evaluation portfolios are assembled.
