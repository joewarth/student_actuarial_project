# =============================================================================
# 09_generate_household_characteristics.R
#
# Generate longitudinal household socioeconomic characteristics.
#
# Inputs:
#   accounts.rds
#   households.rds
#   household_members.rds
#   policy_terms.rds
#   ohio_geography.rds
#
# Output:
#   household_characteristics.rds
#
# Grain:
#   One row per account per policy year.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

set.seed(20261223)

N_YEARS <- 5L

ANNUAL_INCOME_GROWTH <- 0.03
ANNUAL_INCOME_SD <- 0.05

P_JOB_LOSS <- 0.025
P_JOB_FINDING <- 0.45
P_HOME_PURCHASE <- 0.025

MIN_INCOME <- 5000
MAX_INCOME <- 1500000


output_dir <- here(
  "simulation", "population", "data", "output"
)

processed_dir <- here(
  "simulation", "population", "data", "processed"
)


# =============================================================================
# 1. Read data
# =============================================================================

accounts <- readRDS(
  file.path(output_dir, "accounts.rds")
)

households <- readRDS(
  file.path(output_dir, "households.rds")
)

members <- readRDS(
  file.path(output_dir, "household_members.rds")
)

policy_terms <- readRDS(
  file.path(output_dir, "policy_terms.rds")
)

geography <- readRDS(
  file.path(processed_dir, "ohio_geography.rds")
) |>
  sf::st_drop_geometry()


# =============================================================================
# 2. Construct household-level simulation data
# =============================================================================

householders <- members |>

  filter(relationship == "householder") |>

  select(
    account_id,
    householder_age_at_entry = age_at_entry
  )


household_data <- households |>

  left_join(
    householders,
    by = "account_id"
  ) |>

  left_join(

    accounts |>

      select(
        account_id,
        tract_geoid
      ),

    by = "account_id"
  ) |>

  left_join(

    geography |>

      select(
        tract_geoid,
        median_household_income,
        unemployment_rate,
        owner_occupancy_rate
      ),

    by = "tract_geoid"
  )


# =============================================================================
# 3. Generate initial employment status
#
# Employment status refers to the householder, rather than every
# working-age member of the household.
# =============================================================================

household_data <- household_data |>

  mutate(

    p_retired = case_when(
      householder_age_at_entry < 55 ~ 0.00,
      householder_age_at_entry < 60 ~ 0.05,
      householder_age_at_entry < 65 ~ 0.20,
      householder_age_at_entry < 70 ~ 0.60,
      householder_age_at_entry < 75 ~ 0.85,
      TRUE ~ 0.95
    ),

    p_outside_labor_force = case_when(
      householder_age_at_entry < 25 ~ 0.20,
      householder_age_at_entry < 55 ~ 0.08,
      householder_age_at_entry < 65 ~ 0.12,
      TRUE ~ 0.10
    ),

    retired_ind =
      runif(n()) < p_retired,

    outside_labor_force_ind =
      runif(n()) < p_outside_labor_force,

    unemployed_ind =
      runif(n()) < unemployment_rate,

    employment_status = case_when(

      retired_ind ~
        "retired",

      outside_labor_force_ind ~
        "not_in_labor_force",

      unemployed_ind ~
        "unemployed",

      TRUE ~
        "employed"
    )
  )


# =============================================================================
# 4. Generate initial household income
#
# Income is centered on tract-level median household income, with
# adjustments for household size, employment status, and age.
# =============================================================================

household_data <- household_data |>

  mutate(

    household_size_multiplier = case_when(
      household_size == 1 ~ 0.65,
      household_size == 2 ~ 1.05,
      household_size == 3 ~ 1.15,
      household_size == 4 ~ 1.25,
      TRUE ~ 1.30
    ),

    employment_multiplier = case_when(
      employment_status == "employed" ~ 1.15,
      employment_status == "retired" ~ 0.80,
      employment_status == "unemployed" ~ 0.55,
      TRUE ~ 0.65
    ),

    age_multiplier = case_when(
      householder_age_at_entry < 25 ~ 0.65,
      householder_age_at_entry < 35 ~ 0.85,
      householder_age_at_entry < 45 ~ 1.00,
      householder_age_at_entry < 65 ~ 1.15,
      TRUE ~ 1.00
    ),

    household_income = round(

      pmin(
        MAX_INCOME,

        pmax(
          MIN_INCOME,

          median_household_income *
            household_size_multiplier *
            employment_multiplier *
            age_multiplier *
            rlnorm(n(), meanlog = 0, sdlog = 0.55)
        )
      )
    )
  )


# =============================================================================
# 5. Generate initial homeownership status
#
# Begin with the tract-level homeownership rate and adjust the odds
# based on household income and householder age.
# =============================================================================

household_data <- household_data |>

  mutate(

    base_owner_probability = pmin(
      pmax(owner_occupancy_rate, 0.01),
      0.99
    ),

    relative_income = log(
      household_income / median_household_income
    ),

    ownership_age_adjustment = case_when(
      householder_age_at_entry < 25 ~ -1.50,
      householder_age_at_entry < 35 ~ -0.75,
      householder_age_at_entry < 45 ~ -0.25,
      householder_age_at_entry < 65 ~ 0.25,
      TRUE ~ 0.50
    ),

    ownership_log_odds =
      qlogis(base_owner_probability) +
      0.80 * relative_income +
      ownership_age_adjustment,

    p_homeowner = plogis(
      ownership_log_odds
    ),

    home_ownership = as.integer(
      runif(n()) < p_homeowner
    )
  )


# =============================================================================
# 6. Establish initial household characteristics
# =============================================================================

initial_characteristics <- household_data |>

  select(
    account_id,
    entry_year,
    exit_year,
    householder_age_at_entry,
    median_household_income,
    household_income,
    employment_status,
    home_ownership
  )


# =============================================================================
# 7. Generate longitudinal household characteristics
# =============================================================================

household_history <- vector(
  mode = "list",
  length = N_YEARS
)

active_households <- tibble()


for (year in seq_len(N_YEARS)) {

  cat(
    "\nGenerating household characteristics for Policy Year",
    year,
    "\n"
  )


  # ---------------------------------------------------------------------------
  # 7a. Remove inactive households
  # ---------------------------------------------------------------------------

  if (year > 1L) {

    active_households <- active_households |>

      filter(exit_year >= year)


    # -------------------------------------------------------------------------
    # 7b. Update employment status
    # -------------------------------------------------------------------------

    active_households <- active_households |>

      mutate(

        householder_age =
          householder_age_at_entry +
          year - entry_year,

        previous_employment_status =
          employment_status,

        p_retirement = case_when(
          householder_age < 60 ~ 0.00,
          householder_age < 65 ~ 0.03,
          householder_age < 70 ~ 0.15,
          householder_age < 75 ~ 0.25,
          TRUE ~ 0.40
        ),

        retirement_draw = runif(n()),

        employment_draw = runif(n()),

        employment_status = case_when(

          previous_employment_status == "retired" ~
            "retired",

          retirement_draw < p_retirement ~
            "retired",

          previous_employment_status == "employed" &
            employment_draw < P_JOB_LOSS ~
            "unemployed",

          previous_employment_status == "unemployed" &
            employment_draw < P_JOB_FINDING ~
            "employed",

          TRUE ~
            previous_employment_status
        )
      )


    # -------------------------------------------------------------------------
    # 7c. Update household income
    # -------------------------------------------------------------------------

    active_households <- active_households |>

      mutate(

        employment_income_adjustment = case_when(

          previous_employment_status == "employed" &
            employment_status == "unemployed" ~
            0.65,

          previous_employment_status == "unemployed" &
            employment_status == "employed" ~
            1.50,

          previous_employment_status == "employed" &
            employment_status == "retired" ~
            0.75,

          TRUE ~
            1.00
        ),

        income_growth = rnorm(
          n(),
          mean = ANNUAL_INCOME_GROWTH,
          sd = ANNUAL_INCOME_SD
        ),

        household_income = round(

          pmin(
            MAX_INCOME,

            pmax(
              MIN_INCOME,

              household_income *
                (1 + income_growth) *
                employment_income_adjustment
            )
          )
        )
      )


    # -------------------------------------------------------------------------
    # 7d. Update homeownership
    # -------------------------------------------------------------------------

    active_households <- active_households |>

      mutate(

        p_purchase_home = pmin(

          0.10,

          P_HOME_PURCHASE *
            sqrt(
              household_income /
                median_household_income
            )
        ),

        home_ownership = as.integer(

          home_ownership == 1L |

            (
              home_ownership == 0L &
              employment_status == "employed" &
              householder_age >= 25L &
              runif(n()) < p_purchase_home
            )
        )
      ) |>

      select(
        all_of(names(initial_characteristics))
      )
  }


  # ---------------------------------------------------------------------------
  # 7e. Add newly entering households
  # ---------------------------------------------------------------------------

  new_households <- initial_characteristics |>

    filter(entry_year == year)


  active_households <- bind_rows(
    active_households,
    new_households
  )


  # ---------------------------------------------------------------------------
  # 7f. Create annual household records
  # ---------------------------------------------------------------------------

  household_history[[year]] <- active_households |>

    mutate(
      policy_year = year
    ) |>

    select(
      account_id,
      policy_year,
      household_income,
      employment_status,
      home_ownership
    )


  cat(
    "Active households:",
    format(nrow(active_households), big.mark = ","),
    "\n"
  )
}


# =============================================================================
# 8. Combine policy years
# =============================================================================

household_characteristics <- bind_rows(
  household_history
) |>

  arrange(
    policy_year,
    account_id
  )


# =============================================================================
# 9. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("HOUSEHOLD CHARACTERISTICS VALIDATION\n")
cat("============================================================\n")


cat(
  "Total household-year records:",
  format(
    nrow(household_characteristics),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Unique households:",
  format(
    n_distinct(household_characteristics$account_id),
    big.mark = ","
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Income and homeownership by year
# -----------------------------------------------------------------------------

cat("\nHousehold characteristics by policy year:\n")

print(

  household_characteristics |>

    group_by(policy_year) |>

    summarise(

      households = n(),

      mean_income = mean(household_income),

      median_income = median(household_income),

      homeownership_rate = mean(home_ownership),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# Year 1 income distribution
# -----------------------------------------------------------------------------

cat("\nYear 1 household income summary:\n")

print(

  household_characteristics |>

    filter(policy_year == 1L) |>

    pull(household_income) |>

    summary()
)


cat("\nYear 1 household income distribution:\n")

print(

  household_characteristics |>

    filter(policy_year == 1L) |>

    mutate(

      income_band = cut(

        household_income,

        breaks = c(
          0,
          25000,
          50000,
          75000,
          100000,
          150000,
          200000,
          Inf
        ),

        labels = c(
          "Under $25k",
          "$25k-$50k",
          "$50k-$75k",
          "$75k-$100k",
          "$100k-$150k",
          "$150k-$200k",
          "$200k+"
        ),

        right = FALSE
      )
    ) |>

    count(income_band) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# Employment status distribution
# -----------------------------------------------------------------------------

cat("\nEmployment status by policy year:\n")

print(

  household_characteristics |>

    count(
      policy_year,
      employment_status
    ) |>

    group_by(policy_year) |>

    mutate(pct = n / sum(n)) |>

    ungroup(),

  n = Inf
)


# -----------------------------------------------------------------------------
# Income and homeownership by employment status
# -----------------------------------------------------------------------------

cat("\nYear 1 characteristics by employment status:\n")

print(

  household_characteristics |>

    filter(policy_year == 1L) |>

    group_by(employment_status) |>

    summarise(

      households = n(),

      mean_income = mean(household_income),

      median_income = median(household_income),

      homeownership_rate = mean(home_ownership),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# Geographic income validation
# -----------------------------------------------------------------------------

geographic_income_check <- household_characteristics |>

  filter(policy_year == 1L) |>

  left_join(

    accounts |>

      select(
        account_id,
        tract_geoid
      ),

    by = "account_id"
  ) |>

  group_by(tract_geoid) |>

  summarise(

    simulated_median_income =
      median(household_income),

    households = n(),

    .groups = "drop"
  ) |>

  filter(households >= 20L) |>

  left_join(

    geography |>

      select(
        tract_geoid,
        median_household_income
      ),

    by = "tract_geoid"
  )


cat(
  "\nCorrelation between simulated and ACS tract median income:",
  round(

    cor(
      geographic_income_check$simulated_median_income,
      geographic_income_check$median_household_income
    ),

    4
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Structural validation
# -----------------------------------------------------------------------------

duplicate_check <- household_characteristics |>

  count(
    account_id,
    policy_year
  ) |>

  filter(n > 1L)


missing_household_years <- policy_terms |>

  select(
    account_id,
    policy_year
  ) |>

  anti_join(

    household_characteristics,

    by = c(
      "account_id",
      "policy_year"
    )
  )


extra_household_years <- household_characteristics |>

  anti_join(

    policy_terms,

    by = c(
      "account_id",
      "policy_year"
    )
  )


cat(
  "\nDuplicate household-year records:",
  nrow(duplicate_check),
  "\n"
)

cat(
  "Missing household-year records:",
  nrow(missing_household_years),
  "\n"
)

cat(
  "Extra household-year records:",
  nrow(extra_household_years),
  "\n"
)

cat(
  "Nonpositive household incomes:",
  sum(household_characteristics$household_income <= 0),
  "\n"
)

cat(
  "Invalid homeownership indicators:",
  sum(
    !household_characteristics$home_ownership %in% c(0L, 1L)
  ),
  "\n"
)

cat(
  "Total missing values:",
  sum(is.na(household_characteristics)),
  "\n"
)


stopifnot(

  nrow(duplicate_check) == 0L,

  nrow(missing_household_years) == 0L,

  nrow(extra_household_years) == 0L,

  nrow(household_characteristics) == nrow(policy_terms),

  !anyNA(household_characteristics),

  all(household_characteristics$household_income > 0),

  all(
    household_characteristics$home_ownership %in% c(0L, 1L)
  )
)


cat("============================================================\n\n")


# =============================================================================
# 10. Save
# =============================================================================

saveRDS(

  household_characteristics,

  file.path(
    output_dir,
    "household_characteristics.rds"
  )
)


cat(
  "Saved:\n",

  file.path(
    output_dir,
    "household_characteristics.rds"
  ),

  "\n"
)