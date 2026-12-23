# =============================================================================
# 10_generate_policy_characteristics.R
#
# Generate longitudinal policy characteristics and vehicle coverage selections.
#
# Inputs:
#   policy_terms.rds
#   household_characteristics.rds
#   vehicles.rds
#
# Outputs:
#   policy_characteristics.rds
#   vehicle_coverage.rds
#
# Grain:
#   policy_characteristics: One row per policy term.
#   vehicle_coverage: One row per vehicle per policy term.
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

MIN_CREDIT_SCORE <- 300L
MAX_CREDIT_SCORE <- 850L

CREDIT_MEAN_REVERSION <- 0.20
CREDIT_ANNUAL_SD <- 15

P_REVIEW_PAYMENT_PLAN <- 0.10
P_REVIEW_AUTOPAY <- 0.10
P_REVIEW_MULTI_POLICY <- 0.10
P_REVIEW_LIABILITY_LIMIT <- 0.10
P_REVIEW_FULL_COVERAGE <- 0.20


output_dir <- here(
  "simulation", "population", "data", "output"
)


# =============================================================================
# 1. Read data
# =============================================================================

policy_terms <- readRDS(
  file.path(output_dir, "policy_terms.rds")
)

household_characteristics <- readRDS(
  file.path(output_dir, "household_characteristics.rds")
)

vehicles <- readRDS(
  file.path(output_dir, "vehicles.rds")
)


# =============================================================================
# 2. Construct policy-level simulation data
# =============================================================================

policy_data <- policy_terms |>

  select(
    policy_id,
    account_id,
    policy_year
  ) |>

  left_join(

    household_characteristics,

    by = c(
      "account_id",
      "policy_year"
    ),

    relationship = "one-to-one"
  )


# =============================================================================
# 3. Generate persistent household characteristics
#
# Credit score variation is not completely explained by income,
# employment status, or homeownership.
#
# Each account receives a persistent credit score adjustment.
# =============================================================================

account_effects <- policy_data |>

  distinct(account_id) |>

  mutate(

    credit_random_effect = rnorm(
      n(),
      mean = 0,
      sd = 55
    )
  )


policy_data <- policy_data |>

  left_join(
    account_effects,
    by = "account_id"
  )


# =============================================================================
# 4. Define policy characteristic functions
# =============================================================================


# -----------------------------------------------------------------------------
# 4a. Expected credit score
# -----------------------------------------------------------------------------

expected_credit_score <- function(
    household_income,
    employment_status,
    home_ownership,
    credit_random_effect
) {

  employment_adjustment <- case_when(
    employment_status == "employed" ~ 0,
    employment_status == "retired" ~ 10,
    employment_status == "unemployed" ~ -40,
    TRUE ~ -15
  )

  690 +
    25 * log(household_income / 75000) +
    20 * home_ownership +
    employment_adjustment +
    credit_random_effect
}


# -----------------------------------------------------------------------------
# 4b. Payment plan
#
# Higher-income households are more likely to pay in full.
# -----------------------------------------------------------------------------

sample_payment_plan <- function(
    household_income,
    credit_score
) {

  n <- length(household_income)

  p_paid_in_full <- plogis(

    -1.20 +

      0.70 * log(household_income / 75000) +

      0.006 * (credit_score - 700)
  )

  p_semiannual <- plogis(

    -1.60 +

      0.25 * log(household_income / 75000)
  )

  paid_in_full_draw <- runif(n)

  semiannual_draw <- runif(n)

  case_when(

    paid_in_full_draw < p_paid_in_full ~
      "paid_in_full",

    semiannual_draw < p_semiannual ~
      "semiannual",

    TRUE ~
      "monthly"
  )
}


# -----------------------------------------------------------------------------
# 4c. Autopay
#
# Autopay is available for installment payment plans.
# =============================================================================

sample_autopay <- function(
    payment_plan,
    credit_score
) {

  p_autopay <- plogis(

    0.60 +

      0.005 * (credit_score - 700) +

      0.40 * (payment_plan == "monthly")
  )

  as.integer(

    payment_plan != "paid_in_full" &

      runif(length(payment_plan)) < p_autopay
  )
}


# -----------------------------------------------------------------------------
# 4d. Multi-policy indicator
#
# Homeowners are more likely to bundle home and auto insurance.
# Renters may still bundle renters and auto insurance.
# -----------------------------------------------------------------------------

sample_multi_policy <- function(
    household_income,
    home_ownership
) {

  p_multi_policy <- plogis(

    -1.50 +

      1.80 * home_ownership +

      0.35 * log(household_income / 75000)
  )

  as.integer(

    runif(length(household_income)) <
      p_multi_policy
  )
}


# -----------------------------------------------------------------------------
# 4e. Liability limit
#
# Liability limits are represented as a single combined limit
# for simplicity.
#
# A latent preference score determines the selected limit.
# -----------------------------------------------------------------------------

sample_liability_limit <- function(
    household_income,
    credit_score,
    home_ownership
) {

  n <- length(household_income)

  limit_preference <-

    0.65 * log(household_income / 75000) +

    0.005 * (credit_score - 700) +

    0.35 * home_ownership +

    rnorm(n, mean = 0, sd = 1)

  case_when(

    limit_preference < -1.25 ~ 65000L,

    limit_preference < -0.40 ~ 100000L,

    limit_preference < 0.75 ~ 300000L,

    limit_preference < 1.75 ~ 500000L,

    TRUE ~ 1000000L
  )
}


# =============================================================================
# 5. Generate longitudinal policy characteristics
# =============================================================================

policy_history <- vector(
  mode = "list",
  length = N_YEARS
)

previous_policies <- tibble()


for (year in seq_len(N_YEARS)) {

  cat(
    "\nGenerating policy characteristics for Policy Year",
    year,
    "\n"
  )


  current_policies <- policy_data |>

    filter(policy_year == year) |>

    mutate(

      target_credit_score = expected_credit_score(
        household_income,
        employment_status,
        home_ownership,
        credit_random_effect
      )
    )


  # ---------------------------------------------------------------------------
  # 5a. Join previous policy characteristics
  # ---------------------------------------------------------------------------

  if (year == 1L) {

    current_policies <- current_policies |>

      mutate(

        previous_credit_score = NA_integer_,
        previous_payment_plan = NA_character_,
        previous_autopay_ind = NA_integer_,
        previous_multi_policy_ind = NA_integer_,
        previous_liability_limit = NA_integer_
      )

  } else {

    current_policies <- current_policies |>

      left_join(

        previous_policies |>

          select(

            account_id,

            previous_credit_score =
              credit_score,

            previous_payment_plan =
              payment_plan,

            previous_autopay_ind =
              autopay_ind,

            previous_multi_policy_ind =
              multi_policy_ind,

            previous_liability_limit =
              liability_limit
          ),

        by = "account_id",

        relationship = "one-to-one"
      )
  }


  # ---------------------------------------------------------------------------
  # 5b. Generate or update credit score
  #
  # Existing credit scores gradually move toward their current
  # socioeconomic target, with annual random variation.
  # ---------------------------------------------------------------------------

  current_policies <- current_policies |>

    mutate(

      new_account_ind =
        is.na(previous_credit_score),

      credit_score = if_else(

        new_account_ind,

        target_credit_score +
          rnorm(n(), 0, 20),

        previous_credit_score +

          CREDIT_MEAN_REVERSION *
            (
              target_credit_score -
                previous_credit_score
            ) +

          rnorm(n(), 0, CREDIT_ANNUAL_SD)
      ),

      credit_score = as.integer(

        round(

          pmin(
            MAX_CREDIT_SCORE,

            pmax(
              MIN_CREDIT_SCORE,
              credit_score
            )
          )
        )
      )
    )


  # ---------------------------------------------------------------------------
  # 5c. Generate or update payment plan
  # ---------------------------------------------------------------------------

  current_policies <- current_policies |>

    mutate(

      proposed_payment_plan = sample_payment_plan(
        household_income,
        credit_score
      ),

      payment_plan = if_else(

        new_account_ind |

          runif(n()) < P_REVIEW_PAYMENT_PLAN,

        proposed_payment_plan,

        previous_payment_plan
      )
    )


  # ---------------------------------------------------------------------------
  # 5d. Generate or update autopay
  #
  # Reevaluate autopay when the payment plan changes.
  # ---------------------------------------------------------------------------

  current_policies <- current_policies |>

    mutate(

      proposed_autopay_ind = sample_autopay(
        payment_plan,
        credit_score
      ),

      autopay_ind = case_when(

        payment_plan == "paid_in_full" ~ 0L,

        new_account_ind ~ proposed_autopay_ind,

        payment_plan != previous_payment_plan ~
          proposed_autopay_ind,

        runif(n()) < P_REVIEW_AUTOPAY ~
          proposed_autopay_ind,

        TRUE ~ previous_autopay_ind
      )
    )


  # ---------------------------------------------------------------------------
  # 5e. Generate or update multi-policy indicator
  # ---------------------------------------------------------------------------

  current_policies <- current_policies |>

    mutate(

      proposed_multi_policy_ind = sample_multi_policy(
        household_income,
        home_ownership
      ),

      multi_policy_ind = if_else(

        new_account_ind |

          runif(n()) < P_REVIEW_MULTI_POLICY,

        proposed_multi_policy_ind,

        previous_multi_policy_ind
      )
    )


  # ---------------------------------------------------------------------------
  # 5f. Generate or update liability limit
  # ---------------------------------------------------------------------------

  current_policies <- current_policies |>

    mutate(

      proposed_liability_limit = sample_liability_limit(
        household_income,
        credit_score,
        home_ownership
      ),

      liability_limit = if_else(

        new_account_ind |

          runif(n()) < P_REVIEW_LIABILITY_LIMIT,

        proposed_liability_limit,

        previous_liability_limit
      )
    )


  # ---------------------------------------------------------------------------
  # 5g. Retain policy characteristics
  # ---------------------------------------------------------------------------

  current_policies <- current_policies |>

    select(

      policy_id,
      account_id,
      policy_year,

      credit_score,
      payment_plan,
      autopay_ind,
      multi_policy_ind,
      liability_limit
    )


  policy_history[[year]] <- current_policies

  previous_policies <- current_policies


  cat(
    "Policy terms:",
    format(nrow(current_policies), big.mark = ","),
    "\n"
  )
}


# =============================================================================
# 6. Combine policy years
# =============================================================================

policy_characteristics <- bind_rows(
  policy_history
) |>

  arrange(
    policy_year,
    account_id
  )


# =============================================================================
# 7. Construct vehicle coverage simulation data
#
# Full coverage indicates that comprehensive and collision
# coverage are carried on the vehicle.
#
# Physical damage claims will not be simulated.
# =============================================================================

vehicle_data <- vehicles |>

  select(

    vehicle_id,
    account_id,
    policy_id,
    policy_year,
    vehicle_age,
    vehicle_value
  ) |>

  left_join(

    household_characteristics |>

      select(
        account_id,
        policy_year,
        household_income
      ),

    by = c(
      "account_id",
      "policy_year"
    ),

    relationship = "many-to-one"
  )


# =============================================================================
# 8. Define full coverage probability
#
# Newer and more valuable vehicles are more likely to carry
# comprehensive and collision coverage.
# =============================================================================

full_coverage_probability <- function(
    vehicle_age,
    vehicle_value,
    household_income
) {

  plogis(

    1.20 -

      0.10 * vehicle_age +

      1.10 * log(vehicle_value / 15000) +

      0.25 * log(household_income / 75000)
  )
}


# =============================================================================
# 9. Generate longitudinal vehicle coverage
# =============================================================================

coverage_history <- vector(
  mode = "list",
  length = N_YEARS
)

previous_coverage <- tibble()


for (year in seq_len(N_YEARS)) {

  cat(
    "\nGenerating vehicle coverage for Policy Year",
    year,
    "\n"
  )


  current_coverage <- vehicle_data |>

    filter(policy_year == year) |>

    mutate(

      p_full_coverage = full_coverage_probability(
        vehicle_age,
        vehicle_value,
        household_income
      ),

      proposed_full_coverage_ind = as.integer(

        runif(n()) < p_full_coverage
      )
    )


  # ---------------------------------------------------------------------------
  # 9a. Join previous vehicle coverage
  # ---------------------------------------------------------------------------

  if (year == 1L) {

    current_coverage <- current_coverage |>

      mutate(
        previous_full_coverage_ind = NA_integer_
      )

  } else {

    current_coverage <- current_coverage |>

      left_join(

        previous_coverage |>

          select(

            vehicle_id,

            previous_full_coverage_ind =
              full_coverage_ind
          ),

        by = "vehicle_id",

        relationship = "one-to-one"
      )
  }


  # ---------------------------------------------------------------------------
  # 9b. Determine full coverage selection
  #
  # Newly acquired vehicles receive a new coverage selection.
  # Existing vehicles generally retain their previous coverage.
  # ---------------------------------------------------------------------------

  current_coverage <- current_coverage |>

    mutate(

      new_vehicle_ind =
        is.na(previous_full_coverage_ind),

      full_coverage_ind = if_else(

        new_vehicle_ind |

          runif(n()) < P_REVIEW_FULL_COVERAGE,

        proposed_full_coverage_ind,

        previous_full_coverage_ind
      )
    ) |>

    select(

      vehicle_id,
      account_id,
      policy_id,
      policy_year,
      full_coverage_ind
    )


  coverage_history[[year]] <- current_coverage

  previous_coverage <- current_coverage


  cat(
    "Vehicle coverage records:",
    format(nrow(current_coverage), big.mark = ","),
    "\n"
  )
}


# =============================================================================
# 10. Combine vehicle coverage years
# =============================================================================

vehicle_coverage <- bind_rows(
  coverage_history
) |>

  arrange(
    policy_year,
    account_id,
    vehicle_id
  )


# =============================================================================
# 11. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("POLICY CHARACTERISTICS VALIDATION\n")
cat("============================================================\n")


cat(
  "Total policy characteristic records:",
  format(nrow(policy_characteristics), big.mark = ","),
  "\n"
)

cat(
  "Total vehicle coverage records:",
  format(nrow(vehicle_coverage), big.mark = ","),
  "\n"
)


# -----------------------------------------------------------------------------
# 11a. Policy characteristics by year
# -----------------------------------------------------------------------------

cat("\nPolicy characteristics by year:\n")

print(

  policy_characteristics |>

    group_by(policy_year) |>

    summarise(

      policies = n(),

      mean_credit_score =
        mean(credit_score),

      sd_credit_score =
        sd(credit_score),

      paid_in_full_pct =
        mean(payment_plan == "paid_in_full"),

      autopay_pct =
        mean(autopay_ind),

      multi_policy_pct =
        mean(multi_policy_ind),

      mean_liability_limit =
        mean(liability_limit),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# 11b. Credit score distribution
# -----------------------------------------------------------------------------

cat("\nYear 1 credit score summary:\n")

print(

  policy_characteristics |>

    filter(policy_year == 1L) |>

    pull(credit_score) |>

    summary()
)


cat("\nYear 1 credit score distribution:\n")

print(

  policy_characteristics |>

    filter(policy_year == 1L) |>

    mutate(

      credit_band = cut(

        credit_score,

        breaks = c(
          299,
          579,
          669,
          739,
          799,
          850
        ),

        labels = c(
          "300-579",
          "580-669",
          "670-739",
          "740-799",
          "800-850"
        )
      )
    ) |>

    count(credit_band) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# 11c. Payment plan distribution
# -----------------------------------------------------------------------------

cat("\nYear 1 payment plan distribution:\n")

print(

  policy_characteristics |>

    filter(policy_year == 1L) |>

    group_by(payment_plan) |>

    summarise(

      policies = n(),

      autopay_pct = mean(autopay_ind),

      .groups = "drop"
    ) |>

    mutate(pct = policies / sum(policies))
)


# -----------------------------------------------------------------------------
# 11d. Liability limit distribution
# -----------------------------------------------------------------------------

cat("\nYear 1 liability limit distribution:\n")

print(

  policy_characteristics |>

    filter(policy_year == 1L) |>

    count(liability_limit) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# 11e. Policy characteristics by household income
# -----------------------------------------------------------------------------

cat("\nYear 1 policy characteristics by household income:\n")

print(

  policy_characteristics |>

    filter(policy_year == 1L) |>

    left_join(

      household_characteristics,

      by = c(
        "account_id",
        "policy_year"
      )
    ) |>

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

    group_by(income_band) |>

    summarise(

      mean_credit_score =
        mean(credit_score),

      paid_in_full_pct =
        mean(payment_plan == "paid_in_full"),

      multi_policy_pct =
        mean(multi_policy_ind),

      mean_liability_limit =
        mean(liability_limit),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# 11f. Full coverage by year
# -----------------------------------------------------------------------------

cat("\nFull coverage by policy year:\n")

print(

  vehicle_coverage |>

    group_by(policy_year) |>

    summarise(

      vehicles = n(),

      full_coverage_pct =
        mean(full_coverage_ind),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# 11g. Full coverage by vehicle age
# -----------------------------------------------------------------------------

cat("\nYear 1 full coverage by vehicle age:\n")

print(

  vehicle_coverage |>

    filter(policy_year == 1L) |>

    left_join(

      vehicles |>

        select(
          vehicle_id,
          policy_year,
          vehicle_age,
          vehicle_value
        ),

      by = c(
        "vehicle_id",
        "policy_year"
      )
    ) |>

    mutate(

      age_band = cut(

        vehicle_age,

        breaks = c(
          -1,
          2,
          5,
          10,
          15,
          20,
          Inf
        ),

        labels = c(
          "0-2",
          "3-5",
          "6-10",
          "11-15",
          "16-20",
          "21+"
        )
      )
    ) |>

    group_by(age_band) |>

    summarise(

      vehicles = n(),

      mean_value = mean(vehicle_value),

      full_coverage_pct =
        mean(full_coverage_ind),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# 11h. Annual policy characteristic persistence
# -----------------------------------------------------------------------------

policy_transitions <- policy_characteristics |>

  arrange(
    account_id,
    policy_year
  ) |>

  group_by(account_id) |>

  mutate(

    credit_change =
      credit_score - lag(credit_score),

    payment_plan_changed =
      payment_plan != lag(payment_plan),

    autopay_changed =
      autopay_ind != lag(autopay_ind),

    multi_policy_changed =
      multi_policy_ind != lag(multi_policy_ind),

    liability_limit_changed =
      liability_limit != lag(liability_limit)
  ) |>

  ungroup() |>

  filter(!is.na(credit_change))


cat("\nAnnual policy characteristic changes:\n")

print(

  policy_transitions |>

    group_by(policy_year) |>

    summarise(

      mean_credit_change =
        mean(credit_change),

      mean_absolute_credit_change =
        mean(abs(credit_change)),

      payment_plan_change_pct =
        mean(payment_plan_changed),

      autopay_change_pct =
        mean(autopay_changed),

      multi_policy_change_pct =
        mean(multi_policy_changed),

      liability_limit_change_pct =
        mean(liability_limit_changed),

      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# 11i. Structural validation
# -----------------------------------------------------------------------------

duplicate_policies <- policy_characteristics |>

  count(policy_id) |>

  filter(n > 1L)


duplicate_vehicle_coverage <- vehicle_coverage |>

  count(
    vehicle_id,
    policy_id
  ) |>

  filter(n > 1L)


missing_policies <- policy_terms |>

  anti_join(

    policy_characteristics,

    by = c(
      "policy_id",
      "account_id",
      "policy_year"
    )
  )


extra_policies <- policy_characteristics |>

  anti_join(

    policy_terms,

    by = c(
      "policy_id",
      "account_id",
      "policy_year"
    )
  )


missing_vehicle_coverage <- vehicles |>

  anti_join(

    vehicle_coverage,

    by = c(
      "vehicle_id",
      "policy_id",
      "account_id",
      "policy_year"
    )
  )


extra_vehicle_coverage <- vehicle_coverage |>

  anti_join(

    vehicles,

    by = c(
      "vehicle_id",
      "policy_id",
      "account_id",
      "policy_year"
    )
  )


invalid_credit_scores <- sum(

  policy_characteristics$credit_score <
    MIN_CREDIT_SCORE |

    policy_characteristics$credit_score >
      MAX_CREDIT_SCORE
)


invalid_autopay <- sum(

  policy_characteristics$payment_plan ==
    "paid_in_full" &

    policy_characteristics$autopay_ind == 1L
)


cat(
  "\nDuplicate policy records:",
  nrow(duplicate_policies),
  "\n"
)

cat(
  "Duplicate vehicle coverage records:",
  nrow(duplicate_vehicle_coverage),
  "\n"
)

cat(
  "Missing policy records:",
  nrow(missing_policies),
  "\n"
)

cat(
  "Extra policy records:",
  nrow(extra_policies),
  "\n"
)

cat(
  "Missing vehicle coverage records:",
  nrow(missing_vehicle_coverage),
  "\n"
)

cat(
  "Extra vehicle coverage records:",
  nrow(extra_vehicle_coverage),
  "\n"
)

cat(
  "Invalid credit scores:",
  invalid_credit_scores,
  "\n"
)

cat(
  "Invalid autopay selections:",
  invalid_autopay,
  "\n"
)

cat(
  "Missing policy characteristic values:",
  sum(is.na(policy_characteristics)),
  "\n"
)

cat(
  "Missing vehicle coverage values:",
  sum(is.na(vehicle_coverage)),
  "\n"
)


stopifnot(

  nrow(duplicate_policies) == 0L,

  nrow(duplicate_vehicle_coverage) == 0L,

  nrow(missing_policies) == 0L,

  nrow(extra_policies) == 0L,

  nrow(missing_vehicle_coverage) == 0L,

  nrow(extra_vehicle_coverage) == 0L,

  nrow(policy_characteristics) == nrow(policy_terms),

  nrow(vehicle_coverage) == nrow(vehicles),

  invalid_credit_scores == 0L,

  invalid_autopay == 0L,

  !anyNA(policy_characteristics),

  !anyNA(vehicle_coverage),

  all(
    policy_characteristics$autopay_ind %in% c(0L, 1L)
  ),

  all(
    policy_characteristics$multi_policy_ind %in% c(0L, 1L)
  ),

  all(
    vehicle_coverage$full_coverage_ind %in% c(0L, 1L)
  ),

  all(
    policy_characteristics$liability_limit %in%
      c(65000L, 100000L, 300000L, 500000L, 1000000L)
  )
)


cat("============================================================\n\n")


# =============================================================================
# 12. Save
# =============================================================================

saveRDS(

  policy_characteristics,

  file.path(
    output_dir,
    "policy_characteristics.rds"
  )
)


saveRDS(

  vehicle_coverage,

  file.path(
    output_dir,
    "vehicle_coverage.rds"
  )
)


cat(
  "Saved:\n",

  file.path(
    output_dir,
    "policy_characteristics.rds"
  ),

  "\n",

  file.path(
    output_dir,
    "vehicle_coverage.rds"
  ),

  "\n"
)