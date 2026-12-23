# =============================================================================
# 07_generate_drivers.R
#
# Generate the longitudinal driver population from synthetic household members.
#
# Input:
#   simulation/population/data/output/household_members.rds
#   simulation/population/data/output/policy_terms.rds
#
# Output:
#   simulation/population/data/output/drivers.rds
#
# Grain:
#   One row per driver per policy term.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

set.seed(20261224)

MIN_DRIVER_AGE <- 16L
CHILD_DEPARTURE_AGE <- 22L
CHILD_DEPARTURE_PROB <- 0.25


members_file <- here(
  "simulation", "population", "data", "output",
  "household_members.rds"
)

policy_terms_file <- here(
  "simulation", "population", "data", "output",
  "policy_terms.rds"
)

output_file <- here(
  "simulation", "population", "data", "output",
  "drivers.rds"
)


# =============================================================================
# 1. Read data
# =============================================================================

members <- readRDS(members_file)

policy_terms <- readRDS(policy_terms_file)


# =============================================================================
# 2. Define age-dependent licensing probabilities
#
# Approximate probabilities informed by FHWA licensed driver statistics.
#
# Reference:
# https://www.fhwa.dot.gov/policyinformation/statistics/2024/dl20.cfm
# =============================================================================

licensing_probability <- function(age) {

  case_when(
    age < MIN_DRIVER_AGE ~ 0.00,
    age == 16           ~ 0.25,
    age == 17           ~ 0.44,
    age == 18           ~ 0.60,
    age == 19           ~ 0.69,
    age == 20           ~ 0.75,
    age == 21           ~ 0.79,
    age == 22           ~ 0.81,
    age == 23           ~ 0.84,
    age == 24           ~ 0.87,
    age <= 74           ~ 0.92,
    age <= 79           ~ 0.91,
    age <= 84           ~ 0.88,
    TRUE                ~ 0.71
  )
}


# =============================================================================
# 3. Determine marital status
#
# A householder with a spouse is considered married.
# Spouses are also considered married.
#
# All other household members are classified as not married.
# =============================================================================

married_households <- members |>

  filter(
    relationship == "spouse"
  ) |>

  distinct(
    account_id
  ) |>

  pull(
    account_id
  )


members <- members |>

  mutate(

    marital_status = case_when(

      relationship == "spouse" ~
        "married",

      relationship == "householder" &
        account_id %in% married_households ~
        "married",

      TRUE ~
        "not_married"
    )
  )


# =============================================================================
# 4. Generate persistent driver characteristics
#
# Each individual receives one licensing propensity and one set of latent
# driving characteristics.
#
# These characteristics remain fixed throughout the simulation.
# =============================================================================

members <- members |>

  mutate(

    driver_id = str_replace(
      member_id,
      "^M",
      "D"
    ),

    # Persistent random draw used to determine licensing status
    licensing_draw = runif(n()),

    # Determines whether a child leaves the driver roster at age 22
    departure_draw = runif(n()),

    # Higher values indicate greater driving ability
    driving_skill = rbeta(
      n(),
      shape1 = 5,
      shape2 = 2
    ),

    # Higher values indicate greater willingness to take risks
    risk_taking = rbeta(
      n(),
      shape1 = 2,
      shape2 = 5
    ),

    # Higher values indicate greater attentiveness
    attention_level = rbeta(
      n(),
      shape1 = 5,
      shape2 = 2
    ),

    # Higher values indicate a greater tendency to drive at night
    night_driving_propensity = rbeta(
      n(),
      shape1 = 2,
      shape2 = 5
    )
  )


# =============================================================================
# 5. Expand members across active policy years
# =============================================================================

member_years <- members |>

  mutate(
    active_years =
      exit_year - entry_year + 1L
  ) |>

  uncount(
    active_years,
    .id = "year_number"
  ) |>

  mutate(

    policy_year =
      entry_year + year_number - 1L,

    driver_age =
      age_at_entry + policy_year - entry_year
  )


# =============================================================================
# 6. Determine annual driver eligibility
#
# Licensing probability changes with age, but the underlying random
# draw remains fixed for each person.
#
# A subset of children reaching age 22 leave the insured driver roster
# and do not return in subsequent years.
# =============================================================================

member_years <- member_years |>

  mutate(

    p_licensed = licensing_probability(
      driver_age
    ),

    licensed_ind =
      licensing_draw < p_licensed,

    departed_ind =

      relationship == "child" &

      age_at_entry < CHILD_DEPARTURE_AGE &

      driver_age >= CHILD_DEPARTURE_AGE &

      departure_draw < CHILD_DEPARTURE_PROB,

    active_driver_ind =
      licensed_ind & !departed_ind
  )


# =============================================================================
# 7. Create driver-policy-term records
# =============================================================================

drivers <- member_years |>

  filter(
    active_driver_ind
  ) |>

  left_join(
    policy_terms |>
      select(
        policy_id,
        account_id,
        policy_year
      ),
    by = c(
      "account_id",
      "policy_year"
    ),
    relationship = "many-to-one"
  ) |>

  select(

    # Identifiers
    driver_id,
    member_id,
    account_id,
    policy_id,
    policy_year,

    # Observable driver characteristics
    driver_age,
    marital_status,

    # Simulation-only driver characteristics
    driving_skill,
    risk_taking,
    attention_level,
    night_driving_propensity
  ) |>

  arrange(
    policy_year,
    account_id,
    driver_id
  )


# =============================================================================
# 8. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("DRIVER VALIDATION\n")
cat("============================================================\n")


cat(
  "Total driver-policy-term records:",
  format(nrow(drivers), big.mark = ","),
  "\n"
)

cat(
  "Unique drivers:",
  format(n_distinct(drivers$driver_id), big.mark = ","),
  "\n"
)

cat(
  "Missing policy IDs:",
  sum(is.na(drivers$policy_id)),
  "\n"
)

cat(
  "Drivers under minimum driving age:",
  sum(drivers$driver_age < MIN_DRIVER_AGE),
  "\n"
)


# -----------------------------------------------------------------------------
# Driver population by policy year
# -----------------------------------------------------------------------------

cat("\nDrivers by policy year:\n")

print(

  drivers |>

    group_by(policy_year) |>

    summarise(
      drivers = n_distinct(driver_id),
      mean_age = mean(driver_age),
      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# Drivers per policy term
#
# Include policy terms with zero drivers.
# -----------------------------------------------------------------------------

drivers_per_policy <- policy_terms |>

  select(
    policy_id,
    policy_year
  ) |>

  left_join(

    drivers |>

      count(
        policy_id,
        name = "driver_count"
      ),

    by = "policy_id"
  ) |>

  mutate(
    driver_count = replace_na(driver_count, 0L)
  )


cat("\nAverage drivers per policy term:\n")

print(

  drivers_per_policy |>

    group_by(policy_year) |>

    summarise(

      mean_drivers = mean(driver_count),

      zero_driver_pct =
        mean(driver_count == 0),

      .groups = "drop"
    )
)


cat("\nYear 1 driver count distribution:\n")

print(

  drivers_per_policy |>

    filter(policy_year == 1) |>

    count(driver_count) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# Driver age distribution
# -----------------------------------------------------------------------------

cat("\nYear 1 driver age distribution:\n")

print(

  drivers |>

    filter(policy_year == 1) |>

    mutate(

      age_band = case_when(
        driver_age < 21 ~ "16-20",
        driver_age < 25 ~ "21-24",
        driver_age < 30 ~ "25-29",
        driver_age < 40 ~ "30-39",
        driver_age < 50 ~ "40-49",
        driver_age < 65 ~ "50-64",
        driver_age < 75 ~ "65-74",
        driver_age < 85 ~ "75-84",
        TRUE            ~ "85+"
      )
    ) |>

    count(age_band) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# Licensing rate by age group
# -----------------------------------------------------------------------------

cat("\nYear 1 licensing rates by age:\n")

print(

  member_years |>

    filter(
      policy_year == 1,
      driver_age >= MIN_DRIVER_AGE
    ) |>

    mutate(

      age_band = case_when(
        driver_age < 21 ~ "16-20",
        driver_age < 25 ~ "21-24",
        driver_age < 65 ~ "25-64",
        driver_age < 75 ~ "65-74",
        driver_age < 85 ~ "75-84",
        TRUE            ~ "85+"
      )
    ) |>

    group_by(age_band) |>

    summarise(
      members = n(),
      expected_rate = mean(p_licensed),
      licensing_rate = mean(licensed_ind),
      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# Driver entry and exit between consecutive years
# -----------------------------------------------------------------------------

cat("\nDriver population changes:\n")

for (year in sort(unique(policy_terms$policy_year))[-1]) {

  previous_drivers <- drivers |>

    filter(policy_year == year - 1L) |>

    pull(driver_id)

  current_drivers <- drivers |>

    filter(policy_year == year) |>

    pull(driver_id)

  cat(

    "Year", year,

    "| Added:",
    length(setdiff(current_drivers, previous_drivers)),

    "| Removed:",
    length(setdiff(previous_drivers, current_drivers)),

    "\n"
  )
}


# -----------------------------------------------------------------------------
# Latent driver characteristics
# -----------------------------------------------------------------------------

cat("\nLatent driver characteristic summary:\n")

print(

  drivers |>

    distinct(driver_id, .keep_all = TRUE) |>

    select(
      driving_skill,
      risk_taking,
      attention_level,
      night_driving_propensity
    ) |>

    summary()
)


# -----------------------------------------------------------------------------
# Structural integrity
# -----------------------------------------------------------------------------

duplicate_check <- drivers |>

  count(
    driver_id,
    policy_year
  ) |>

  filter(n > 1)


cat(
  "\nDuplicate driver-policy-year combinations:",
  nrow(duplicate_check),
  "\n"
)


stopifnot(
  !anyNA(drivers$policy_id),
  all(drivers$driver_age >= MIN_DRIVER_AGE),
  nrow(duplicate_check) == 0
)


cat("============================================================\n\n")


# =============================================================================
# 9. Save
# =============================================================================

saveRDS(
  drivers,
  output_file
)

cat(
  "Saved:\n",
  output_file,
  "\n"
)