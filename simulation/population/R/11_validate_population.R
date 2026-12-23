# =============================================================================
# 11_validate_population.R
#
# Perform comprehensive validation of the claim-free synthetic
# Ohio personal auto insurance population.
#
# This script does not modify the population datasets.
#
# Output:
#   population_validation.csv
#   population_summary.csv
#
# Outputs are saved in the population diagnostics directory.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

N_YEARS <- 5L

BASE_CALENDAR_YEAR <- 2022L

MIN_DRIVER_AGE <- 16L


output_dir <- here(
  "simulation", "population", "data", "output"
)

processed_dir <- here(
  "simulation", "population", "data", "processed"
)

diagnostics_dir <- here(
  "simulation", "population", "diagnostics"
)


dir.create(
  diagnostics_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# =============================================================================
# 1. Read population datasets
# =============================================================================

cat("\nReading population datasets...\n")


geography <- readRDS(
  file.path(processed_dir, "ohio_geography.rds")
) |>
  sf::st_drop_geometry()


accounts <- readRDS(
  file.path(output_dir, "accounts.rds")
)

policy_terms <- readRDS(
  file.path(output_dir, "policy_terms.rds")
)

households <- readRDS(
  file.path(output_dir, "households.rds")
)

members <- readRDS(
  file.path(output_dir, "household_members.rds")
)

drivers <- readRDS(
  file.path(output_dir, "drivers.rds")
)

vehicles <- readRDS(
  file.path(output_dir, "vehicles.rds")
)

household_characteristics <- readRDS(
  file.path(output_dir, "household_characteristics.rds")
)

policy_characteristics <- readRDS(
  file.path(output_dir, "policy_characteristics.rds")
)

vehicle_coverage <- readRDS(
  file.path(output_dir, "vehicle_coverage.rds")
)


# =============================================================================
# 2. Define validation functions
# =============================================================================

validation_results <- list()


# -----------------------------------------------------------------------------
# Record validation results
# -----------------------------------------------------------------------------

record_check <- function(
    category,
    check,
    violations
) {

  result <- tibble(

    category = category,

    check = check,

    violations = as.numeric(violations),

    status = if_else(
      violations == 0,
      "PASS",
      "FAIL"
    )
  )

  validation_results[[
    length(validation_results) + 1L
  ]] <<- result


  cat(

    sprintf(
      "[%s] %s | Violations: %s\n",

      result$status,

      check,

      format(violations, big.mark = ",")
    )
  )
}


# -----------------------------------------------------------------------------
# Count duplicate keys
# -----------------------------------------------------------------------------

count_duplicate_keys <- function(
    data,
    keys
) {

  data |>

    count(
      across(all_of(keys))
    ) |>

    summarise(
      violations = sum(pmax(n - 1L, 0L))
    ) |>

    pull(violations)
}


# -----------------------------------------------------------------------------
# Count unmatched foreign keys
# -----------------------------------------------------------------------------

count_unmatched_keys <- function(
    child,
    parent,
    keys
) {

  child |>

    anti_join(
      parent,
      by = keys
    ) |>

    nrow()
}


# =============================================================================
# 3. Dataset inventory
# =============================================================================

datasets <- list(

  geography = geography,

  accounts = accounts,

  policy_terms = policy_terms,

  households = households,

  household_members = members,

  drivers = drivers,

  vehicles = vehicles,

  household_characteristics = household_characteristics,

  policy_characteristics = policy_characteristics,

  vehicle_coverage = vehicle_coverage
)


dataset_inventory <- imap_dfr(

  datasets,

  function(data, name) {

    tibble(

      dataset = name,

      rows = nrow(data),

      columns = ncol(data),

      missing_values = sum(is.na(data))
    )
  }
)


cat("\n============================================================\n")
cat("DATASET INVENTORY\n")
cat("============================================================\n")

print(dataset_inventory, n = Inf)


# =============================================================================
# 4. Primary key validation
# =============================================================================

cat("\n============================================================\n")
cat("PRIMARY KEY VALIDATION\n")
cat("============================================================\n")


primary_keys <- list(

  geography = "tract_geoid",

  accounts = "account_id",

  policy_terms = "policy_id",

  households = "account_id",

  household_members = "member_id",

  drivers = c(
    "driver_id",
    "policy_year"
  ),

  vehicles = c(
    "vehicle_id",
    "policy_year"
  ),

  household_characteristics = c(
    "account_id",
    "policy_year"
  ),

  policy_characteristics = "policy_id",

  vehicle_coverage = c(
    "vehicle_id",
    "policy_id"
  )
)


for (name in names(primary_keys)) {

  record_check(

    category = "Primary keys",

    check = paste(
      name,
      "duplicate primary keys"
    ),

    violations = count_duplicate_keys(

      datasets[[name]],

      primary_keys[[name]]
    )
  )


  record_check(

    category = "Primary keys",

    check = paste(
      name,
      "missing primary keys"
    ),

    violations = sum(

      !complete.cases(

        datasets[[name]][
          primary_keys[[name]]
        ]
      )
    )
  )
}


record_check(

  "Primary keys",

  "Duplicate account-policy-year combinations",

  count_duplicate_keys(

    policy_terms,

    c("account_id", "policy_year")
  )
)


# =============================================================================
# 5. Referential integrity
# =============================================================================

cat("\n============================================================\n")
cat("REFERENTIAL INTEGRITY\n")
cat("============================================================\n")


record_check(

  "Referential integrity",

  "Accounts without valid census tracts",

  count_unmatched_keys(
    accounts,
    geography,
    "tract_geoid"
  )
)


record_check(

  "Referential integrity",

  "Account geography inconsistencies",

  count_unmatched_keys(

    accounts,

    geography,

    c(
      "tract_geoid",
      "zcta",
      "county_fips"
    )
  )
)


record_check(

  "Referential integrity",

  "Policies without valid accounts",

  count_unmatched_keys(
    policy_terms,
    accounts,
    "account_id"
  )
)


record_check(

  "Referential integrity",

  "Households without valid accounts",

  count_unmatched_keys(
    households,
    accounts,
    "account_id"
  )
)


record_check(

  "Referential integrity",

  "Accounts without households",

  count_unmatched_keys(
    accounts,
    households,
    "account_id"
  )
)


record_check(

  "Referential integrity",

  "Members without valid households",

  count_unmatched_keys(
    members,
    households,
    "account_id"
  )
)


record_check(

  "Referential integrity",

  "Drivers without valid household members",

  count_unmatched_keys(

    drivers,

    members,

    c(
      "member_id",
      "account_id"
    )
  )
)


policy_keys <- c(

  "policy_id",

  "account_id",

  "policy_year"
)


record_check(

  "Referential integrity",

  "Drivers without valid policy terms",

  count_unmatched_keys(
    drivers,
    policy_terms,
    policy_keys
  )
)


record_check(

  "Referential integrity",

  "Vehicles without valid policy terms",

  count_unmatched_keys(
    vehicles,
    policy_terms,
    policy_keys
  )
)


record_check(

  "Referential integrity",

  "Vehicles with incorrect ZIP codes",

  count_unmatched_keys(

    vehicles,

    accounts |>

      transmute(

        account_id,

        zip_code = zcta
      ),

    c(
      "account_id",
      "zip_code"
    )
  )
)


# =============================================================================
# 6. Account and policy temporal consistency
# =============================================================================

cat("\n============================================================\n")
cat("ACCOUNT AND POLICY TEMPORAL CONSISTENCY\n")
cat("============================================================\n")


record_check(

  "Temporal consistency",

  "Invalid account entry or exit years",

  sum(

    accounts$entry_year < 1L |

      accounts$exit_year > N_YEARS |

      accounts$entry_year > accounts$exit_year
  )
)


expected_policy_years <- accounts |>

  select(
    account_id,
    entry_year,
    exit_year
  ) |>

  uncount(

    exit_year - entry_year + 1L,

    .id = "year_number"
  ) |>

  transmute(

    account_id,

    policy_year =
      entry_year + year_number - 1L
  )


record_check(

  "Temporal consistency",

  "Missing expected account-policy years",

  count_unmatched_keys(

    expected_policy_years,

    policy_terms,

    c("account_id", "policy_year")
  )
)


record_check(

  "Temporal consistency",

  "Policies outside account active years",

  count_unmatched_keys(

    policy_terms,

    expected_policy_years,

    c("account_id", "policy_year")
  )
)


record_check(

  "Temporal consistency",

  "Invalid policy calendar years",

  sum(

    policy_terms$calendar_year !=

      BASE_CALENDAR_YEAR +
      policy_terms$policy_year - 1L
  )
)


record_check(

  "Temporal consistency",

  "Incorrect policy effective dates",

  sum(

    policy_terms$effective_date !=

      as.Date(

        paste0(
          policy_terms$calendar_year,
          "-01-01"
        )
      )
  )
)


record_check(

  "Temporal consistency",

  "Incorrect policy expiration dates",

  sum(

    policy_terms$expiration_date !=

      as.Date(

        paste0(
          policy_terms$calendar_year,
          "-12-31"
        )
      )
  )
)


record_check(

  "Temporal consistency",

  "Invalid policy term durations",

  sum(

    !as.integer(

      policy_terms$expiration_date -
        policy_terms$effective_date + 1L

    ) %in% c(365L, 366L)
  )
)


record_check(

  "Temporal consistency",

  "Household active years inconsistent with accounts",

  count_unmatched_keys(

    households,

    accounts,

    c(
      "account_id",
      "entry_year",
      "exit_year"
    )
  )
)


record_check(

  "Temporal consistency",

  "Member active years inconsistent with households",

  count_unmatched_keys(

    members,

    households,

    c(
      "account_id",
      "entry_year",
      "exit_year"
    )
  )
)


# =============================================================================
# 7. Household composition validation
# =============================================================================

cat("\n============================================================\n")
cat("HOUSEHOLD COMPOSITION VALIDATION\n")
cat("============================================================\n")


household_composition <- members |>

  group_by(account_id) |>

  summarise(

    actual_household_size = n(),

    householder_count =
      sum(relationship == "householder"),

    spouse_count =
      sum(relationship == "spouse"),

    .groups = "drop"
  )


household_check <- households |>

  left_join(

    household_composition,

    by = "account_id"
  ) |>

  mutate(

    across(

      c(
        actual_household_size,
        householder_count,
        spouse_count
      ),

      ~ replace_na(.x, 0L)
    )
  )


record_check(

  "Household composition",

  "Households with incorrect member counts",

  sum(

    household_check$household_size !=

      household_check$actual_household_size
  )
)


record_check(

  "Household composition",

  "Households without exactly one householder",

  sum(
    household_check$householder_count != 1L
  )
)


record_check(

  "Household composition",

  "Households with multiple spouses",

  sum(
    household_check$spouse_count > 1L
  )
)


record_check(

  "Household composition",

  "Nonfamily households containing spouses",

  sum(

    household_check$household_type == "nonfamily" &

      household_check$spouse_count > 0L
  )
)


record_check(

  "Household composition",

  "Invalid member ages at entry",

  sum(

    members$age_at_entry < 0L |

      members$age_at_entry > 95L
  )
)


record_check(

  "Household composition",

  "Underage householders",

  sum(

    members$relationship == "householder" &

      members$age_at_entry < 18L
  )
)


# =============================================================================
# 8. Driver validation
# =============================================================================

cat("\n============================================================\n")
cat("DRIVER VALIDATION\n")
cat("============================================================\n")


record_check(

  "Drivers",

  "Drivers below minimum driving age",

  sum(
    drivers$driver_age < MIN_DRIVER_AGE
  )
)


driver_age_check <- drivers |>

  left_join(

    members |>

      select(

        member_id,

        age_at_entry,

        entry_year,

        exit_year
      ),

    by = "member_id"
  ) |>

  mutate(

    expected_age =

      age_at_entry +

      policy_year -

      entry_year
  )


record_check(

  "Drivers",

  "Driver ages inconsistent with household members",

  sum(

    is.na(driver_age_check$expected_age) |

      driver_age_check$driver_age !=
        driver_age_check$expected_age
  )
)


record_check(

  "Drivers",

  "Drivers outside household member active years",

  sum(

    is.na(driver_age_check$entry_year) |

      driver_age_check$policy_year <
        driver_age_check$entry_year |

      driver_age_check$policy_year >
        driver_age_check$exit_year
  )
)


driver_identity_check <- drivers |>

  group_by(driver_id) |>

  summarise(

    members = n_distinct(member_id),

    accounts = n_distinct(account_id),

    .groups = "drop"
  )


record_check(

  "Drivers",

  "Driver IDs associated with multiple members",

  sum(
    driver_identity_check$members != 1L
  )
)


record_check(

  "Drivers",

  "Driver IDs associated with multiple accounts",

  sum(
    driver_identity_check$accounts != 1L
  )
)


driver_latent_variables <- c(

  "driving_skill",

  "risk_taking",

  "attention_level",

  "night_driving_propensity"
)


for (variable in driver_latent_variables) {

  record_check(

    "Drivers",

    paste(variable, "outside valid range"),

    sum(

      is.na(drivers[[variable]]) |

        drivers[[variable]] < 0 |

        drivers[[variable]] > 1
    )
  )


  persistent_check <- drivers |>

    group_by(driver_id) |>

    summarise(

      values = n_distinct(
        .data[[variable]]
      ),

      .groups = "drop"
    )


  record_check(

    "Drivers",

    paste(variable, "changes across policy years"),

    sum(
      persistent_check$values != 1L
    )
  )
}


# =============================================================================
# 9. Vehicle validation
# =============================================================================

cat("\n============================================================\n")
cat("VEHICLE VALIDATION\n")
cat("============================================================\n")


record_check(

  "Vehicles",

  "Vehicle policies without active drivers",

  count_unmatched_keys(

    vehicles,

    drivers,

    policy_keys
  )
)


record_check(

  "Vehicles",

  "Vehicles with negative ages",

  sum(
    vehicles$vehicle_age < 0L
  )
)


record_check(

  "Vehicles",

  "Vehicles with nonpositive values",

  sum(
    vehicles$vehicle_value <= 0
  )
)


record_check(

  "Vehicles",

  "Vehicles with nonpositive annual mileage",

  sum(
    vehicles$annual_mileage <= 0
  )
)


vehicle_identity_check <- vehicles |>

  group_by(vehicle_id) |>

  summarise(

    accounts = n_distinct(account_id),

    acquisition_years =
      n_distinct(acquisition_year),

    first_observed_year =
      min(policy_year),

    acquisition_year =
      first(acquisition_year),

    .groups = "drop"
  )


record_check(

  "Vehicles",

  "Vehicle IDs associated with multiple accounts",

  sum(
    vehicle_identity_check$accounts != 1L
  )
)


record_check(

  "Vehicles",

  "Vehicles with inconsistent acquisition years",

  sum(
    vehicle_identity_check$acquisition_years != 1L
  )
)


record_check(

  "Vehicles",

  "Vehicle acquisition years inconsistent with first observation",

  sum(

    vehicle_identity_check$acquisition_year !=

      vehicle_identity_check$first_observed_year
  )
)


vehicle_transitions <- vehicles |>

  arrange(
    vehicle_id,
    policy_year
  ) |>

  group_by(vehicle_id) |>

  mutate(

    year_change =
      policy_year - lag(policy_year),

    age_change =
      vehicle_age - lag(vehicle_age),

    value_change =
      vehicle_value - lag(vehicle_value),

    condition_change =
      vehicle_condition - lag(vehicle_condition)
  ) |>

  ungroup() |>

  filter(
    !is.na(year_change)
  )


record_check(

  "Vehicles",

  "Vehicles reappearing after a policy-year gap",

  sum(
    vehicle_transitions$year_change != 1L
  )
)


record_check(

  "Vehicles",

  "Incorrect longitudinal vehicle aging",

  sum(

    vehicle_transitions$age_change !=

      vehicle_transitions$year_change
  )
)


record_check(

  "Vehicles",

  "Retained vehicles increasing in value",

  sum(
    vehicle_transitions$value_change > 0
  )
)


record_check(

  "Vehicles",

  "Retained vehicles improving in condition",

  sum(
    vehicle_transitions$condition_change > 0
  )
)


vehicle_latent_variables <- c(

  "repair_complexity",

  "parts_cost_level",

  "occupant_protection",

  "vehicle_condition"
)


for (variable in vehicle_latent_variables) {

  record_check(

    "Vehicles",

    paste(variable, "outside valid range"),

    sum(

      is.na(vehicles[[variable]]) |

        vehicles[[variable]] < 0 |

        vehicles[[variable]] > 1
    )
  )
}


persistent_vehicle_variables <- c(

  "body_type",

  "vehicle_use",

  "performance_class",

  "safety_class",

  "repair_complexity",

  "parts_cost_level",

  "occupant_protection"
)


for (variable in persistent_vehicle_variables) {

  persistent_check <- vehicles |>

    group_by(vehicle_id) |>

    summarise(

      values = n_distinct(
        .data[[variable]]
      ),

      .groups = "drop"
    )


  record_check(

    "Vehicles",

    paste(variable, "changes across policy years"),

    sum(
      persistent_check$values != 1L
    )
  )
}


# =============================================================================
# 10. Characteristic completeness
# =============================================================================

cat("\n============================================================\n")
cat("CHARACTERISTIC COMPLETENESS\n")
cat("============================================================\n")


household_year_keys <- c(

  "account_id",

  "policy_year"
)


vehicle_keys <- c(

  "vehicle_id",

  "policy_id",

  "account_id",

  "policy_year"
)


record_check(

  "Characteristic completeness",

  "Missing household characteristics",

  count_unmatched_keys(

    policy_terms,

    household_characteristics,

    household_year_keys
  )
)


record_check(

  "Characteristic completeness",

  "Extra household characteristic records",

  count_unmatched_keys(

    household_characteristics,

    policy_terms,

    household_year_keys
  )
)


record_check(

  "Characteristic completeness",

  "Missing policy characteristics",

  count_unmatched_keys(

    policy_terms,

    policy_characteristics,

    policy_keys
  )
)


record_check(

  "Characteristic completeness",

  "Extra policy characteristic records",

  count_unmatched_keys(

    policy_characteristics,

    policy_terms,

    policy_keys
  )
)


record_check(

  "Characteristic completeness",

  "Missing vehicle coverage records",

  count_unmatched_keys(

    vehicles,

    vehicle_coverage,

    vehicle_keys
  )
)


record_check(

  "Characteristic completeness",

  "Extra vehicle coverage records",

  count_unmatched_keys(

    vehicle_coverage,

    vehicles,

    vehicle_keys
  )
)


# =============================================================================
# 11. Characteristic validity
# =============================================================================

cat("\n============================================================\n")
cat("CHARACTERISTIC VALIDITY\n")
cat("============================================================\n")


record_check(

  "Characteristic validity",

  "Nonpositive household incomes",

  sum(
    household_characteristics$household_income <= 0
  )
)


record_check(

  "Characteristic validity",

  "Invalid employment statuses",

  sum(

    !household_characteristics$employment_status %in%

      c(
        "employed",
        "unemployed",
        "retired",
        "not_in_labor_force"
      )
  )
)


record_check(

  "Characteristic validity",

  "Invalid homeownership indicators",

  sum(

    !household_characteristics$home_ownership %in%

      c(0L, 1L)
  )
)


record_check(

  "Characteristic validity",

  "Credit scores outside valid range",

  sum(

    policy_characteristics$credit_score < 300L |

      policy_characteristics$credit_score > 850L
  )
)


record_check(

  "Characteristic validity",

  "Invalid payment plans",

  sum(

    !policy_characteristics$payment_plan %in%

      c(
        "monthly",
        "semiannual",
        "paid_in_full"
      )
  )
)


record_check(

  "Characteristic validity",

  "Invalid autopay indicators",

  sum(

    !policy_characteristics$autopay_ind %in%

      c(0L, 1L)
  )
)


record_check(

  "Characteristic validity",

  "Invalid multi-policy indicators",

  sum(

    !policy_characteristics$multi_policy_ind %in%

      c(0L, 1L)
  )
)


record_check(

  "Characteristic validity",

  "Invalid full coverage indicators",

  sum(

    !vehicle_coverage$full_coverage_ind %in%

      c(0L, 1L)
  )
)


record_check(

  "Characteristic validity",

  "Invalid liability limits",

  sum(

    !policy_characteristics$liability_limit %in%

      c(
        65000L,
        100000L,
        300000L,
        500000L,
        1000000L
      )
  )
)


record_check(

  "Characteristic validity",

  "Paid-in-full policies with autopay",

  sum(

    policy_characteristics$payment_plan ==
      "paid_in_full" &

      policy_characteristics$autopay_ind == 1L
  )
)


# =============================================================================
# 12. Missing value validation
# =============================================================================

cat("\n============================================================\n")
cat("MISSING VALUE VALIDATION\n")
cat("============================================================\n")


for (name in names(datasets)) {

  record_check(

    "Missing values",

    paste(name, "missing values"),

    sum(
      is.na(datasets[[name]])
    )
  )
}


# =============================================================================
# 13. Modeling population join validation
#
# Confirm that vehicle-level observations can be linked to all
# required population inputs without changing the modeling grain.
#
# Drivers are temporarily summarized using counts only.
# No driver-vehicle assignments are created.
# =============================================================================

cat("\n============================================================\n")
cat("MODELING POPULATION JOIN VALIDATION\n")
cat("============================================================\n")


driver_counts <- drivers |>

  count(

    policy_id,

    account_id,

    policy_year,

    name = "driver_count"
  )


# -----------------------------------------------------------------------------
# Join vehicle-level observations to simulation inputs
# -----------------------------------------------------------------------------

modeling_population <- vehicles |>

  left_join(

    vehicle_coverage,

    by = vehicle_keys
  ) |>

  left_join(

    policy_characteristics,

    by = policy_keys
  ) |>

  left_join(

    household_characteristics,

    by = household_year_keys
  ) |>

  left_join(

    policy_terms |>

      select(

        policy_id,

        account_id,

        policy_year,

        calendar_year,

        effective_date,

        expiration_date
      ),

    by = policy_keys
  ) |>

  left_join(

    accounts |>

      select(

        account_id,

        tract_geoid,

        county_fips
      ),

    by = "account_id"
  ) |>

  left_join(

    geography |>

      select(

        -zcta,

        -county_fips
      ),

    by = "tract_geoid"
  ) |>

  left_join(

    driver_counts,

    by = policy_keys
  )


record_check(

  "Modeling readiness",

  "Change in vehicle row count after joins",

  abs(

    nrow(modeling_population) -

      nrow(vehicles)
  )
)


record_check(

  "Modeling readiness",

  "Duplicate modeling observation keys",

  count_duplicate_keys(

    modeling_population,

    c(
      "vehicle_id",
      "policy_id"
    )
  )
)


record_check(

  "Modeling readiness",

  "Missing modeling population values",

  sum(
    is.na(modeling_population)
  )
)


record_check(

  "Modeling readiness",

  "Modeling observations without drivers",

  sum(

    is.na(modeling_population$driver_count) |

      modeling_population$driver_count < 1L
  )
)


cat(

  "\nValidated modeling population:",

  format(
    nrow(modeling_population),
    big.mark = ","
  ),

  "vehicle-policy-term records\n"
)


# The temporary modeling population is not saved.

rm(modeling_population)

invisible(gc())


# =============================================================================
# 14. Annual population summary
# =============================================================================

cat("\n============================================================\n")
cat("ANNUAL POPULATION SUMMARY\n")
cat("============================================================\n")


annual_policy_summary <- policy_terms |>

  count(

    policy_year,

    name = "policy_terms"
  )


annual_driver_summary <- drivers |>

  group_by(policy_year) |>

  summarise(

    drivers = n(),

    policies_with_drivers =
      n_distinct(policy_id),

    mean_driver_age =
      mean(driver_age),

    .groups = "drop"
  )


annual_vehicle_summary <- vehicles |>

  group_by(policy_year) |>

  summarise(

    vehicles = n(),

    policies_with_vehicles =
      n_distinct(policy_id),

    mean_vehicle_age =
      mean(vehicle_age),

    mean_vehicle_value =
      mean(vehicle_value),

    mean_annual_mileage =
      mean(annual_mileage),

    .groups = "drop"
  )


annual_household_summary <- household_characteristics |>

  group_by(policy_year) |>

  summarise(

    households = n(),

    median_household_income =
      median(household_income),

    homeownership_rate =
      mean(home_ownership),

    .groups = "drop"
  )


annual_characteristic_summary <- policy_characteristics |>

  group_by(policy_year) |>

  summarise(

    mean_credit_score =
      mean(credit_score),

    paid_in_full_rate =
      mean(payment_plan == "paid_in_full"),

    autopay_rate =
      mean(autopay_ind),

    multi_policy_rate =
      mean(multi_policy_ind),

    mean_liability_limit =
      mean(liability_limit),

    .groups = "drop"
  )


annual_coverage_summary <- vehicle_coverage |>

  group_by(policy_year) |>

  summarise(

    full_coverage_rate =
      mean(full_coverage_ind),

    .groups = "drop"
  )


population_summary <- annual_policy_summary |>

  left_join(

    annual_household_summary,

    by = "policy_year"
  ) |>

  left_join(

    annual_driver_summary,

    by = "policy_year"
  ) |>

  left_join(

    annual_vehicle_summary,

    by = "policy_year"
  ) |>

  left_join(

    annual_characteristic_summary,

    by = "policy_year"
  ) |>

  left_join(

    annual_coverage_summary,

    by = "policy_year"
  ) |>

  mutate(

    calendar_year =
      BASE_CALENDAR_YEAR + policy_year - 1L,

    policies_without_drivers =

      policy_terms -
        policies_with_drivers,

    policies_without_vehicles =

      policy_terms -
        policies_with_vehicles,

    drivers_per_household =

      drivers / households,

    vehicles_per_household =

      vehicles / households,

    vehicles_per_insured_policy =

      vehicles / policies_with_vehicles
  ) |>

  relocate(

    calendar_year,

    .after = policy_year
  )


# -----------------------------------------------------------------------------
# Annual population counts
# -----------------------------------------------------------------------------

cat("\nAnnual population counts:\n")

print(

  population_summary |>

    select(

      policy_year,

      calendar_year,

      households,

      policy_terms,

      drivers,

      vehicles
    ),

  width = Inf
)


# -----------------------------------------------------------------------------
# Insurance participation
# -----------------------------------------------------------------------------

cat("\nAnnual insurance participation:\n")

print(

  population_summary |>

    select(

      policy_year,

      policies_with_vehicles,

      policies_without_vehicles,

      policies_without_drivers,

      drivers_per_household,

      vehicles_per_household,

      vehicles_per_insured_policy
    ),

  width = Inf
)


# -----------------------------------------------------------------------------
# Driver and vehicle characteristics
# -----------------------------------------------------------------------------

cat("\nAnnual driver and vehicle characteristics:\n")

print(

  population_summary |>

    select(

      policy_year,

      mean_driver_age,

      mean_vehicle_age,

      mean_vehicle_value,

      mean_annual_mileage
    ),

  width = Inf
)


# -----------------------------------------------------------------------------
# Household and policy characteristics
# -----------------------------------------------------------------------------

cat("\nAnnual household and policy characteristics:\n")

print(

  population_summary |>

    select(

      policy_year,

      median_household_income,

      homeownership_rate,

      mean_credit_score,

      paid_in_full_rate,

      autopay_rate,

      multi_policy_rate,

      mean_liability_limit,

      full_coverage_rate
    ),

  width = Inf
)


# =============================================================================
# 15. Overall population totals
# =============================================================================

cat("\n============================================================\n")
cat("OVERALL POPULATION TOTALS\n")
cat("============================================================\n")


population_totals <- tibble(

  metric = c(

    "Census tracts",

    "ZIP Code Tabulation Areas",

    "Unique accounts",

    "Unique household members",

    "Policy terms",

    "Policy terms with vehicles",

    "Unique drivers",

    "Driver-policy-term records",

    "Unique vehicles",

    "Vehicle-policy-term records"
  ),

  count = c(

    n_distinct(geography$tract_geoid),

    n_distinct(accounts$zcta),

    n_distinct(accounts$account_id),

    n_distinct(members$member_id),

    nrow(policy_terms),

    n_distinct(vehicles$policy_id),

    n_distinct(drivers$driver_id),

    nrow(drivers),

    n_distinct(vehicles$vehicle_id),

    nrow(vehicles)
  )
)


print(

  population_totals,

  n = Inf,

  width = Inf
)


# =============================================================================
# 16. Compile validation results
# =============================================================================

validation_results <- bind_rows(
  validation_results
)


validation_summary <- validation_results |>

  group_by(category) |>

  summarise(

    checks = n(),

    passed = sum(status == "PASS"),

    failed = sum(status == "FAIL"),

    violations = sum(violations),

    .groups = "drop"
  )


cat("\n============================================================\n")
cat("FINAL VALIDATION SUMMARY\n")
cat("============================================================\n")


print(

  validation_summary,

  n = Inf,

  width = Inf
)


total_checks <- nrow(
  validation_results
)


passed_checks <- sum(
  validation_results$status == "PASS"
)


failed_checks <- sum(
  validation_results$status == "FAIL"
)


cat(

  "\nTotal validation checks:",

  total_checks,

  "\n"
)


cat(

  "Passed checks:",

  passed_checks,

  "\n"
)


cat(

  "Failed checks:",

  failed_checks,

  "\n"
)


if (failed_checks > 0L) {

  cat("\nFAILED VALIDATION CHECKS:\n")

  print(

    validation_results |>

      filter(status == "FAIL"),

    n = Inf,

    width = Inf
  )
}


# =============================================================================
# 17. Save validation diagnostics
# =============================================================================

write_csv(

  validation_results,

  file.path(

    diagnostics_dir,

    "population_validation.csv"
  )
)


write_csv(

  population_summary,

  file.path(

    diagnostics_dir,

    "population_summary.csv"
  )
)


cat("\nDiagnostics saved:\n")


cat(

  file.path(

    diagnostics_dir,

    "population_validation.csv"
  ),

  "\n"
)


cat(

  file.path(

    diagnostics_dir,

    "population_summary.csv"
  ),

  "\n"
)


# =============================================================================
# 18. Final validation status
# =============================================================================

cat("\n============================================================\n")


if (failed_checks == 0L) {

  cat("POPULATION VALIDATION PASSED\n")

  cat("Population is ready for claims simulation.\n")

} else {

  cat("POPULATION VALIDATION FAILED\n")

  cat("Review failed checks before claims simulation.\n")
}


cat("============================================================\n\n")


if (failed_checks > 0L) {

  stop(
    "Population validation failed.",
    call. = FALSE
  )
}