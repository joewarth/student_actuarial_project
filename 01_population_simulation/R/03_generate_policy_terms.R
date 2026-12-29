# Generate one annual policy term for each active account-year.

library(dplyr)
library(tidyr)
library(lubridate)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
first_calendar_year <- run$parameters$first_calendar_year
n_years <- run$parameters$policy_years
accounts_file <- file.path(run$directory, "intermediate", "accounts.rds")
output_file <- file.path(run$directory, "intermediate", "policy_terms.rds")
validation_file <- file.path(run$directory, "validation.csv")

# 1. Read the validated persistent account population.
accounts <- readRDS(accounts_file)
stopifnot(nrow(accounts) > 0L, !anyDuplicated(accounts$account_id),
          !anyNA(accounts[c("account_id", "entry_year", "exit_year")]),
          all(accounts$entry_year >= 1L & accounts$exit_year <= n_years &
                accounts$entry_year <= accounts$exit_year))

# 2. Expand each account into its active, inclusive policy years.
# This operation is deterministic; no random draws are required.
policy_terms <- accounts |>
  select(account_id, entry_year, exit_year) |>
  mutate(term_count = as.integer(exit_year - entry_year + 1L)) |>
  uncount(term_count, .id = "term_number") |>
  mutate(policy_year = entry_year + term_number - 1L) |>
  arrange(policy_year, account_id) |>
  mutate(
    calendar_year = first_calendar_year + policy_year - 1L,
    effective_date = make_date(calendar_year, 1L, 1L),
    expiration_date = make_date(calendar_year, 12L, 31L),
    policy_id = sprintf("P%07d", row_number())
  ) |>
  select(policy_id, account_id, policy_year, calendar_year,
         effective_date, expiration_date)

# 3. Reconcile policy terms to the original account coverage periods.
account_checks <- accounts |>
  transmute(account_id, entry_year, exit_year,
            expected_terms = exit_year - entry_year + 1L) |>
  full_join(
    policy_terms |>
      group_by(account_id) |>
      summarise(actual_terms = n(), first_year = min(policy_year),
                last_year = max(policy_year), .groups = "drop"),
    by = "account_id"
  )

incorrect_terms <- sum(is.na(account_checks$actual_terms) |
                         is.na(account_checks$expected_terms) |
                         account_checks$actual_terms != account_checks$expected_terms |
                         account_checks$first_year != account_checks$entry_year |
                         account_checks$last_year != account_checks$exit_year,
                       na.rm = TRUE)

expected_total <- sum(accounts$exit_year - accounts$entry_year + 1L)
duplicate_policy_ids <- sum(duplicated(policy_terms$policy_id))
duplicate_account_years <- sum(duplicated(policy_terms[c("account_id", "policy_year")]))
missing_fields <- sum(is.na(policy_terms))
incorrect_dates <- sum(
  policy_terms$calendar_year != first_calendar_year + policy_terms$policy_year - 1L |
    policy_terms$effective_date != make_date(policy_terms$calendar_year, 1L, 1L) |
    policy_terms$expiration_date != make_date(policy_terms$calendar_year, 12L, 31L),
  na.rm = TRUE
)

checks <- tibble(
  step = "03_generate_policy_terms",
  check = c("Total policy terms", "Distinct accounts", "Duplicate policy IDs",
            "Duplicate account-policy-year keys", "Accounts with incorrect term history",
            "Missing policy attributes", "Terms with incorrect calendar dates"),
  expected = sprintf("%.0f", c(expected_total, nrow(accounts), rep(0, 5))),
  actual = sprintf("%.0f", c(nrow(policy_terms), n_distinct(policy_terms$account_id),
                            duplicate_policy_ids, duplicate_account_years,
                            incorrect_terms, missing_fields, incorrect_dates)),
  status = if_else(c(nrow(policy_terms) == expected_total,
                     n_distinct(policy_terms$account_id) == nrow(accounts),
                     duplicate_policy_ids == 0, duplicate_account_years == 0,
                     incorrect_terms == 0, missing_fields == 0,
                     incorrect_dates == 0), "PASS", "FAIL"),
  purpose = c("Each active account-year receives exactly one term",
              "All persistent accounts are represented",
              "One identifier per policy term",
              "One policy term per account-year",
              "Every account begins and ends in the correct years",
              "Complete policy identifiers and dates",
              "Terms run from January 1 through December 31")
)

# Compare numerical counts before formatting them for display.
year_checks <- tibble(
  policy_year = seq_len(n_years),
  expected = vapply(seq_len(n_years), function(year) {
    sum(accounts$entry_year <= year & accounts$exit_year >= year)
  }, numeric(1)),
  actual = tabulate(policy_terms$policy_year, nbins = n_years)
) |>
  mutate(status = if_else(expected == actual, "PASS", "FAIL")) |>
  transmute(
    step = "03_generate_policy_terms",
    check = paste("Policy terms, Year", policy_year),
    expected = sprintf("%.0f", expected),
    actual = sprintf("%.0f", actual),
    status = status,
    purpose = "One policy term for every active account in the year"
  )

checks <- bind_rows(checks, year_checks)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "03_generate_policy_terms"), checks),
            validation_file)
} else {
  write_csv(checks, validation_file)
}

if (any(checks$status == "FAIL")) {
  record_step(run, "03_generate_policy_terms.R", "FAIL", "Review validation.csv.")
  stop("Policy term validation failed. Review ", validation_file)
}

# 4. Save the policy term table for subsequent population scripts.
saveRDS(policy_terms, output_file)
record_step(run, "03_generate_policy_terms.R", "PASS")
message("Policy terms saved: ", output_file)
message("Validation: ", validation_file)
