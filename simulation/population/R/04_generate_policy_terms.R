# =============================================================================
# 04_generate_policy_terms.R
#
# Generate annual policy terms for every active synthetic account.
#
# Input:
#   simulation/population/data/output/accounts.rds
#
# Output:
#   simulation/population/data/output/policy_terms.rds
#
# Grain:
#   One row per account per active policy year.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(lubridate)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

set.seed(20261222)

N_YEARS <- 5

# Calendar years are used internally for dates.
# Students can continue to see Policy Years 1-5.
BASE_CALENDAR_YEAR <- 2022


accounts_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "accounts.rds"
)

output_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "policy_terms.rds"
)

dir.create(
  dirname(output_file),
  recursive = TRUE,
  showWarnings = FALSE
)


# =============================================================================
# 1. Read accounts
# =============================================================================

accounts <- readRDS(
  accounts_file
)


# =============================================================================
# 2. Validate account population
# =============================================================================

stopifnot(
  nrow(accounts) > 0,
  n_distinct(accounts$account_id) == nrow(accounts),
  all(accounts$entry_year >= 1),
  all(accounts$exit_year <= N_YEARS),
  all(accounts$entry_year <= accounts$exit_year)
)


# =============================================================================
# 3. Expand accounts into annual policy terms
#
# Each active account receives exactly one policy term for each policy year
# between entry_year and exit_year, inclusive.
# =============================================================================

policy_terms <- accounts |>

  rowwise() |>

  mutate(
    policy_year = list(
      seq(
        from = entry_year,
        to = exit_year
      )
    )
  ) |>

  unnest(
    policy_year
  ) |>

  ungroup()


# =============================================================================
# 4. Create policy identifiers and dates
# =============================================================================

policy_terms <- policy_terms |>

  arrange(
    policy_year,
    account_id
  ) |>

  mutate(

    calendar_year =
      BASE_CALENDAR_YEAR +
      policy_year - 1L,

    effective_date =
      make_date(
        year = calendar_year,
        month = 1,
        day = 1
      ),

    expiration_date =
      make_date(
        year = calendar_year,
        month = 12,
        day = 31
      ),

    policy_id = sprintf(
      "P%07d",
      row_number()
    )
  ) |>

  select(
    policy_id,
    account_id,
    policy_year,
    calendar_year,
    effective_date,
    expiration_date
  )


# =============================================================================
# 5. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("POLICY TERM VALIDATION\n")
cat("============================================================\n")


cat(
  "Total policy terms:",
  format(
    nrow(policy_terms),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Unique policy IDs:",
  format(
    n_distinct(policy_terms$policy_id),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Unique accounts:",
  format(
    n_distinct(policy_terms$account_id),
    big.mark = ","
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Policy terms by year
# -----------------------------------------------------------------------------

terms_by_year <- policy_terms |>
  count(
    policy_year,
    name = "policy_terms"
  )

print(
  terms_by_year
)


# -----------------------------------------------------------------------------
# Check that each account has exactly the expected number of terms
# -----------------------------------------------------------------------------

account_term_validation <- policy_terms |>

  count(
    account_id,
    name = "actual_terms"
  ) |>

  left_join(
    accounts |>
      transmute(
        account_id,
        expected_terms =
          exit_year -
          entry_year +
          1L
      ),
    by = "account_id"
  ) |>

  mutate(
    difference =
      actual_terms -
      expected_terms
  )


cat(
  "\nAccounts with incorrect number of policy terms:",
  sum(
    account_term_validation$difference != 0
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Check uniqueness at account-policy-year level
# -----------------------------------------------------------------------------

duplicate_check <- policy_terms |>
  count(
    account_id,
    policy_year
  ) |>
  filter(
    n > 1
  )


cat(
  "Duplicate account-policy-year combinations:",
  nrow(duplicate_check),
  "\n"
)


# -----------------------------------------------------------------------------
# Check for missing IDs or dates
# -----------------------------------------------------------------------------

cat(
  "Missing policy IDs:",
  sum(is.na(policy_terms$policy_id)),
  "\n"
)

cat(
  "Missing account IDs:",
  sum(is.na(policy_terms$account_id)),
  "\n"
)

cat(
  "Missing effective dates:",
  sum(is.na(policy_terms$effective_date)),
  "\n"
)

cat(
  "Missing expiration dates:",
  sum(is.na(policy_terms$expiration_date)),
  "\n"
)


cat("============================================================\n\n")


# =============================================================================
# 6. Save
# =============================================================================

saveRDS(
  policy_terms,
  output_file
)


cat(
  "Saved:\n",
  output_file,
  "\n"
)