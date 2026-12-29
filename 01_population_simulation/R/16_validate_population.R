# Instructor only: independently reconcile the complete population and claim data.
# Freeze the run only after required data, earlier validations and final checks pass.

library(dplyr)
library(tidyr)
library(readr)
library(sf)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
intermediate_dir <- file.path(run$directory, "intermediate")
release_dir <- file.path(run$directory, "data")
validation_file <- file.path(run$directory, "validation.csv")
required_data <- paste0(c(
  "ohio_geography", "accounts", "policy_terms", "households", "household_members",
  "drivers", "driver_history_profiles", "driver_violation_events",
  "driver_accidents_violations_history", "vehicles", "household_characteristics",
  "policy_characteristics", "vehicle_coverage", "vehicle_frequency", "claim_events",
  "policy_split_limits", "claims_ultimate", "vehicles_with_exposure", "total_loss_events",
  "driver_accident_events", "claims_reported", "claim_transactions", "claim_development_truth"
), ".rds")
required_sources <- file.path("source_data", paste0(c(
  "geography_inputs", "county_population_inputs", "household_size_inputs",
  "family_structure_inputs"), ".rds"))

policy_key <- c("policy_id", "account_id", "policy_year")
vehicle_key <- c("vehicle_id", policy_key)
driver_key <- c("driver_id", policy_key)
claim_key <- c("claim_id", vehicle_key, "calendar_year", "accident_date")
limit_fields <- c("liability_package", "bi_limit_per_person",
                  "bi_limit_per_accident", "pd_limit")
MAX_CLAIMS <- 3L
LOOKBACK_YEARS <- 3L
LARGE_LOSS_THRESHOLD <- 100000
CENT_TOLERANCE <- 0.021

# Required checks are persisted before stopping on a failed assertion.
prior_validation <- read_csv(validation_file, col_types = cols(.default = col_character())) |>
  filter(step != "16_validate_population")
validation_results <- list()

write_checks <- function(extra = NULL) {
  write_csv(bind_rows(prior_validation, bind_rows(validation_results), extra), validation_file)
}
check <- function(condition, label) {
  passed <- isTRUE(condition)
  validation_results[[length(validation_results) + 1L]] <<-
    tibble(step = "16_validate_population", check = label, expected = "TRUE",
           actual = as.character(passed), status = if (passed) "PASS" else "FAIL",
           purpose = "Required release integrity or cross-table reconciliation")
  if (!passed) {
    write_checks()
    record_step(run, "16_validate_population.R", "FAIL", label)
    stop("Final validation failed: ", label, ". Review ", validation_file, call. = FALSE)
  }
}
load_table <- function(directory, name, required_columns) {
  path <- file.path(directory, paste0(name, ".rds"))
  if (!file.exists(path)) check(FALSE, paste("Required table exists:", name))
  data <- readRDS(path)
  missing <- setdiff(required_columns, names(data))
  if (length(missing)) check(FALSE, paste(name, "has required columns:", paste(missing, collapse = ", ")))
  data
}
unique_key <- function(data, key) {
  !anyNA(data[key]) && !anyDuplicated(data[key])
}
same_rows <- function(a, b, cols) {
  nrow(a) == nrow(b) &&
    dplyr::setequal(select(a, all_of(cols)), select(b, all_of(cols)))
}
no_orphans <- function(child, parent, key) {
  nrow(anti_join(child |> select(all_of(key)) |> distinct(),
                 parent |> select(all_of(key)) |> distinct(),
                 by = key)) == 0L
}
as_cents <- function(x) round(x * 100)
valid_amounts <- function(x) {
  all(is.finite(x)) && all(abs(x * 100 - as_cents(x)) < 1e-5)
}
safe_ratio <- function(a, b) ifelse(b > 0, a / b, NA_real_)

# 1. Confirm every earlier step completed and all required files exist.
manifest <- read_csv(file.path(run$directory, "run_manifest.csv"),
                     col_types = cols(.default = col_character()))
required_steps <- c("01_build_geography", "02_generate_accounts", "03_generate_policy_terms",
                    "04_generate_households", "05_generate_household_members", "06_generate_drivers",
                    "07_generate_driver_violations", "08_generate_vehicles",
                    "09_generate_household_characteristics", "10_generate_policy_characteristics",
                    "11_simulate_claim_frequency", "12_simulate_claim_severity",
                    "13_adjust_total_loss_exposure", "14_generate_driver_accident_history",
                    "15_simulate_claim_transactions")
latest_steps <- manifest |>
  mutate(manifest_row = row_number()) |>
  filter(step %in% paste0(required_steps, ".R")) |>
  group_by(step) |>
  slice_tail(n = 1L) |>
  ungroup()
step_sequence <- match(paste0(required_steps, ".R"), latest_steps$step)
check(!anyNA(step_sequence) && all(latest_steps$status[step_sequence] == "PASS"),
      "All preceding simulation scripts have a successful latest manifest entry")
check(all(diff(latest_steps$manifest_row[step_sequence]) > 0),
      "Latest successful runs follow the required execution order")
check(all(required_steps %in% prior_validation$step[prior_validation$status == "PASS"]) &&
        !any(is.na(prior_validation$status) | prior_validation$status == "FAIL"),
      "Every earlier step has persistent validation results and no unresolved failures")
check(all(file.exists(file.path(intermediate_dir, required_data))),
      "All required private generated population tables exist")
check(all(file.exists(file.path(run$directory, required_sources))),
      "Archived Census source snapshots exist for reproducibility")
check(!dir.exists(release_dir), "Frozen data destination does not already exist")

# 2. Cross-table population and claim frequency checks.
policy_terms <- load_table(intermediate_dir, "policy_terms",
                          c(policy_key, "calendar_year", "effective_date", "expiration_date")) |>
  select(all_of(policy_key), calendar_year, effective_date, expiration_date)
vehicles <- load_table(intermediate_dir, "vehicles", vehicle_key) |>
  select(all_of(vehicle_key))
drivers <- load_table(intermediate_dir, "drivers", c(driver_key, "driver_age")) |>
  select(all_of(driver_key), driver_age)

accounts <- load_table(intermediate_dir, "accounts",
  c("account_id", "entry_year", "exit_year", "tract_geoid", "zcta", "county_fips"))
geography <- load_table(intermediate_dir, "ohio_geography",
  c("tract_geoid", "zcta", "county_fips")) |>
  st_drop_geometry() |>
  select(tract_geoid, zcta, county_fips)
households <- load_table(intermediate_dir, "households",
  c("account_id", "entry_year", "exit_year", "household_size"))
members <- load_table(intermediate_dir, "household_members",
  c("member_id", "account_id", "entry_year", "exit_year", "age_at_entry", "relationship"))
household_characteristics <- load_table(intermediate_dir, "household_characteristics",
  c("account_id", "policy_year")) |>
  select(account_id, policy_year)
policy_characteristics <- load_table(intermediate_dir, "policy_characteristics", policy_key) |>
  select(all_of(policy_key))
vehicle_coverage <- load_table(intermediate_dir, "vehicle_coverage", vehicle_key) |>
  select(all_of(vehicle_key))

check(unique_key(accounts, "account_id") && unique_key(geography, "tract_geoid") &&
        no_orphans(accounts, geography, c("tract_geoid", "zcta", "county_fips")),
      "Accounts have unique IDs and valid tract, ZCTA and county assignments")
check(unique_key(households, "account_id") &&
        same_rows(households, accounts, c("account_id", "entry_year", "exit_year")),
      "One household per account with matching entry and exit years")
member_counts <- members |>
  group_by(account_id) |>
  summarise(household_size = n(), householders = sum(relationship == "householder"),
            .groups = "drop")
check(unique_key(members, "member_id") && all(members$age_at_entry >= 0) &&
        no_orphans(members, accounts, c("account_id", "entry_year", "exit_year")) &&
        all(member_counts$householders == 1L) &&
        same_rows(member_counts, households, c("account_id", "household_size")),
      "Household members reconcile exactly to household sizes and eligibility")

account_terms <- policy_terms |>
  group_by(account_id) |>
  summarise(entry_year = min(policy_year), exit_year = max(policy_year), terms = n(), .groups = "drop")
check(unique_key(policy_terms, c("account_id", "policy_year")) &&
        same_rows(account_terms, accounts, c("account_id", "entry_year", "exit_year")) &&
        all(account_terms$terms == account_terms$exit_year - account_terms$entry_year + 1L) &&
        all(policy_terms$calendar_year == run$parameters$first_calendar_year + policy_terms$policy_year - 1L),
      "Policy terms reproduce each account lifetime and configured calendar years")
check(unique_key(household_characteristics, c("account_id", "policy_year")) &&
        same_rows(household_characteristics, policy_terms, c("account_id", "policy_year")) &&
        unique_key(policy_characteristics, "policy_id") &&
        same_rows(policy_characteristics, policy_terms, policy_key) &&
        unique_key(vehicle_coverage, c("vehicle_id", "policy_id")) &&
        same_rows(vehicle_coverage, vehicles, vehicle_key),
      "Household characteristics, policy characteristics and coverage match their respective terms")
rm(geography, households, members, member_counts, account_terms, household_characteristics,
   policy_characteristics, vehicle_coverage)

frequency <- load_table(intermediate_dir, "vehicle_frequency",
                        c(vehicle_key, "calendar_year", "claim_count", "count_distribution")) |>
  select(all_of(vehicle_key), calendar_year, claim_count, count_distribution)
events <- load_table(intermediate_dir, "claim_events", c(claim_key, "claim_sequence"))
ultimates <- load_table(intermediate_dir, "claims_ultimate",
  c(claim_key, "claim_sequence", limit_fields, "claim_type", "ground_up_loss",
    "limited_pd", "limited_bi", "max_allocated_bi_per_person", "limited_liability_loss",
    "excess_liability_loss", "excess_of_limit_ind", "ultimate_incurred_loss"))
exposure <- load_table(intermediate_dir, "vehicles_with_exposure",
   c(vehicle_key, "coverage_effective_date", "coverage_expiration_date", "earned_exposure")) |>
   select(all_of(vehicle_key), coverage_effective_date, coverage_expiration_date, earned_exposure)
total_losses <- load_table(intermediate_dir, "total_loss_events",
   c("claim_id", vehicle_key, "accident_date", "coverage_expiration_date",
     "earned_exposure", "ultimate_incurred_loss"))

check(unique_key(policy_terms, "policy_id") &&
        unique_key(vehicles, c("vehicle_id", "policy_id")) &&
        unique_key(drivers, c("driver_id", "policy_id")),
      "Unique nonmissing population primary keys")
check(no_orphans(vehicles, policy_terms, policy_key) &&
        no_orphans(drivers, policy_terms, policy_key),
      "Vehicle and driver terms reference the correct policy and account")
check(unique_key(frequency, c("vehicle_id", "policy_id")) &&
        same_rows(frequency, vehicles, vehicle_key),
      "Frequency table contains every original vehicle term exactly once")
check(all(frequency$claim_count %in% 0:MAX_CLAIMS) &&
        all(frequency$count_distribution %in% c("poisson", "negative_binomial")),
      "Claim counts and count-distribution labels are valid")
check(unique_key(events, "claim_id") && unique_key(ultimates, "claim_id") &&
        no_orphans(events, vehicles, vehicle_key) &&
        same_rows(events, ultimates, c(claim_key, "claim_sequence")),
      "Frequency events and ultimate claims match one-to-one, including dates and IDs")
check(no_orphans(frequency, policy_terms, c(policy_key, "calendar_year")) &&
        no_orphans(events, policy_terms, c(policy_key, "calendar_year")),
      "Claim and frequency calendar years agree with policy terms")

event_counts <- events |>
  group_by(across(all_of(vehicle_key))) |>
  summarise(event_count = n(),
            valid_sequence = n_distinct(claim_sequence) == n() &&
              min(claim_sequence) == 1L && max(claim_sequence) == n(),
            .groups = "drop")
frequency_check <- frequency |>
  left_join(event_counts, by = vehicle_key, relationship = "one-to-one") |>
  mutate(event_count = coalesce(event_count, 0L),
         valid_sequence = coalesce(valid_sequence, TRUE))

check(all(frequency_check$claim_count == frequency_check$event_count) &&
        all(frequency_check$valid_sequence) &&
        nrow(events) == sum(frequency$claim_count),
      "Observed claim counts and claim sequences reconcile on every vehicle term")
rm(event_counts, frequency_check)

# 3. Coverage dates, exposure and liability limits

check(unique_key(exposure, c("vehicle_id", "policy_id")) &&
        same_rows(exposure, vehicles, vehicle_key),
      "Adjusted exposure preserves all vehicle terms")
boundary <- exposure |>
  left_join(policy_terms, by = policy_key, relationship = "many-to-one") |>
  mutate(expected_exposure =
           (as.numeric(coverage_expiration_date - coverage_effective_date) + 1) /
           (as.numeric(expiration_date - effective_date) + 1))
check(!anyNA(boundary) &&
        all(boundary$coverage_effective_date == boundary$effective_date) &&
        all(boundary$coverage_expiration_date <= boundary$expiration_date) &&
        all(boundary$coverage_expiration_date >= boundary$coverage_effective_date) &&
        all(boundary$earned_exposure > 0 & boundary$earned_exposure <= 1) &&
        all(abs(boundary$earned_exposure - boundary$expected_exposure) < 1e-10),
      "Earned exposure is correct for inclusive coverage dates, including leap years")
rm(boundary)

claim_coverage <- events |>
  left_join(exposure, by = vehicle_key, relationship = "many-to-one")
check(!anyNA(claim_coverage) &&
        all(claim_coverage$accident_date >= claim_coverage$coverage_effective_date) &&
        all(claim_coverage$accident_date <= claim_coverage$coverage_expiration_date),
      "Every accident occurs within its vehicle's covered exposure period")
check(unique_key(total_losses, "claim_id") && unique_key(total_losses, "vehicle_id") &&
        same_rows(filter(exposure, earned_exposure < 1), total_losses, vehicle_key) &&
        no_orphans(total_losses, ultimates,
                   c("claim_id", vehicle_key, "accident_date", "ultimate_incurred_loss")) &&
        no_orphans(total_losses, exposure,
                   c(vehicle_key, "coverage_expiration_date", "earned_exposure")) &&
        all(total_losses$accident_date == total_losses$coverage_expiration_date),
      "Every fractional exposure is linked to its existing total-loss claim")
last_term <- vehicles |>
  group_by(vehicle_id) |>
  summarise(last_policy_year = max(policy_year), .groups = "drop")
total_loss_last <- total_losses |>
  select(vehicle_id, policy_year) |>
  left_join(last_term, by = "vehicle_id", relationship = "one-to-one")
check(all(total_loss_last$policy_year == total_loss_last$last_policy_year),
      "Totaled vehicles never appear in a later policy term")
rm(claim_coverage, last_term, total_loss_last)

limits <- load_table(intermediate_dir, "policy_split_limits", c(policy_key, limit_fields)) |>
  select(all_of(policy_key), all_of(limit_fields))
check(unique_key(limits, "policy_id") &&
        same_rows(limits, policy_terms, policy_key) &&
        no_orphans(ultimates, limits, c(policy_key, limit_fields)),
      "Every claim uses the liability limits selected on its policy term")
check(all(is.finite(ultimates$ultimate_incurred_loss)) &&
        valid_amounts(ultimates$ultimate_incurred_loss) &&
        all(ultimates$ultimate_incurred_loss > 0) &&
        all(ultimates$ultimate_incurred_loss <= ultimates$ground_up_loss + CENT_TOLERANCE),
      "All ultimate amounts are positive, cent-precise and within ground-up losses")
combined_limit <- ultimates$bi_limit_per_accident + ultimates$pd_limit
normal <- !ultimates$excess_of_limit_ind
check(!anyNA(normal) &&
        all(ultimates$limited_pd >= 0 & ultimates$limited_pd <= ultimates$pd_limit) &&
        all(ultimates$limited_bi >= 0 & ultimates$limited_bi <= ultimates$bi_limit_per_accident) &&
        all(ultimates$max_allocated_bi_per_person <= ultimates$bi_limit_per_person + CENT_TOLERANCE) &&
        all(abs(ultimates$limited_pd + ultimates$limited_bi -
                  ultimates$limited_liability_loss) < CENT_TOLERANCE) &&
        all(abs(ultimates$limited_liability_loss + ultimates$excess_liability_loss -
                  ultimates$ultimate_incurred_loss) < CENT_TOLERANCE) &&
        all(ultimates$ultimate_incurred_loss[normal] <= combined_limit[normal] + CENT_TOLERANCE) &&
        all(ultimates$excess_liability_loss[normal] == 0) &&
        all(ultimates$ultimate_incurred_loss[!normal] > combined_limit[!normal]) &&
        all(ultimates$excess_liability_loss[!normal] > 0),
      "Liability amounts reconcile, with only designated excess-of-limit exceptions")
rm(limits)

# 4. Link accidents to drivers and independently reconstruct historical windows

driver_accidents <- load_table(intermediate_dir, "driver_accident_events",
  c("event_id", "driver_id", "event_date", "event_type", "event_calendar_year",
    "driver_age_at_event", "source", "claim_id", "vehicle_id", "event_policy_id"))
violations <- load_table(intermediate_dir, "driver_violation_events",
  c("event_id", "driver_id", "event_date", "event_type", "event_calendar_year",
    "driver_age_at_event"))
profiles <- load_table(intermediate_dir, "driver_history_profiles",
  c("driver_id", "first_calendar_year", "first_licensed_calendar_year")) |>
  select(driver_id, first_calendar_year, first_licensed_calendar_year)
history_columns <- c("policy_id", "account_id", "policy_year", "driver_id",
                     "effective_date", "event_id", "event_type", "event_date")
history <- load_table(intermediate_dir, "driver_accidents_violations_history",
                      history_columns)
check(setequal(names(history), history_columns),
      "Student-facing event history has no hidden source or ultimate-loss fields")
check(unique_key(driver_accidents, "event_id") && unique_key(violations, "event_id") &&
        !any(driver_accidents$event_id %in% violations$event_id) &&
        all(driver_accidents$driver_id %in% drivers$driver_id) &&
        all(violations$driver_id %in% drivers$driver_id) &&
        all(driver_accidents$driver_age_at_event >= 16) &&
        all(violations$driver_age_at_event >= 16) &&
        all(driver_accidents$event_type == "at_fault_accident") &&
        all(violations$event_type %in% c("minor_violation", "major_violation")) &&
        all(driver_accidents$source %in% c("simulated_liability_claim",
                                           "pre_entry_history", "nonclaim_accident")),
      "Raw driving events have unique IDs, valid types and eligible drivers")

claim_accidents <- driver_accidents |>
  filter(source == "simulated_liability_claim") |>
  transmute(claim_id, driver_id, vehicle_id, policy_id = event_policy_id,
            accident_date = event_date)
check(unique_key(claim_accidents, "claim_id") &&
        same_rows(claim_accidents, events, c("claim_id", "vehicle_id", "policy_id", "accident_date")) &&
        no_orphans(claim_accidents, drivers, c("driver_id", "policy_id")),
      "Every liability claim is attributed to exactly one eligible driver")
check(all(is.na(driver_accidents$claim_id[driver_accidents$source != "simulated_liability_claim"])),
      "Nonclaim and pre-entry accidents create no liability claims")

nonclaim_accidents <- driver_accidents |>
  filter(source == "nonclaim_accident") |>
  transmute(driver_id, policy_id = event_policy_id, event_date) |>
  left_join(policy_terms |> select(policy_id, effective_date, expiration_date),
            by = "policy_id", relationship = "many-to-one")
check(!anyNA(nonclaim_accidents) &&
        unique_key(nonclaim_accidents, c("driver_id", "event_date")) &&
        no_orphans(nonclaim_accidents, drivers, c("driver_id", "policy_id")) &&
        all(nonclaim_accidents$event_date >= nonclaim_accidents$effective_date) &&
        all(nonclaim_accidents$event_date <= nonclaim_accidents$expiration_date) &&
        nrow(inner_join(nonclaim_accidents |> select(driver_id, event_date),
                       claim_accidents |> distinct(driver_id, event_date = accident_date),
                       by = c("driver_id", "event_date"))) == 0L,
      "Additional nonclaim accidents are within eligible terms and never duplicate claim accident dates")

pre_entry <- driver_accidents |>
  filter(source == "pre_entry_history") |>
  left_join(profiles, by = "driver_id", relationship = "many-to-one")
check(!anyNA(pre_entry[c("first_calendar_year", "first_licensed_calendar_year")]) &&
        all(pre_entry$event_calendar_year < pre_entry$first_calendar_year) &&
        all(pre_entry$event_calendar_year >= pre_entry$first_licensed_calendar_year),
      "Pre-entry accidents precede first observation and follow initial licensing")
rm(pre_entry, profiles)

# Independently generate expected history using actual event dates and policy
# start dates, rather than repeating the original calendar-year expansion.
all_events <- bind_rows(
  select(driver_accidents, event_id, driver_id, event_date, event_type),
  select(violations, event_id, driver_id, event_date, event_type))
roster <- drivers |>
  select(all_of(driver_key)) |>
  left_join(policy_terms |> select(all_of(policy_key), calendar_year, effective_date),
            by = policy_key, relationship = "many-to-one") |>
  mutate(lookback_start = as.Date(sprintf("%04d-01-01", calendar_year - LOOKBACK_YEARS)))
check(all(roster$effective_date == as.Date(sprintf("%04d-01-01", roster$calendar_year))),
      "Policy terms begin January 1, consistent with the three-year history design")

expected_history <- all_events |>
  inner_join(roster, by = "driver_id", relationship = "many-to-many") |>
  filter(event_date >= lookback_start, event_date < effective_date) |>
  select(all_of(history_columns))
check(unique_key(history, c("policy_id", "driver_id", "event_id")) &&
        !anyNA(history) && same_rows(expected_history, history, history_columns),
      "All historical snapshots exactly match the raw dated events in their three-year lookback")
rm(expected_history, all_events, roster, claim_accidents, nonclaim_accidents)

# 5. Claim reporting, transactions and ultimate reconciliation

report_headers <- load_table(intermediate_dir, "claims_reported", c(claim_key, "report_date"))
truth <- load_table(intermediate_dir, "claim_development_truth",
  c(claim_key, "report_date", "settlement_date", "report_year",
    "initial_case_reserve", "ultimate_incurred_loss"))
transactions <- load_table(intermediate_dir, "claim_transactions",
  c("transaction_id", "claim_id", "transaction_sequence", "transaction_date",
    "transaction_type", "paid_loss_change", "case_reserve_change", "claim_status"))

check(setequal(names(report_headers), c(claim_key, "report_date")),
      "Claim header contains report-time identifiers and dates only")
check(unique_key(report_headers, "claim_id") && unique_key(truth, "claim_id") &&
        same_rows(report_headers, truth, c(claim_key, "report_date")) &&
        same_rows(truth, ultimates, c(claim_key, "ultimate_incurred_loss")) &&
        all(truth$report_date >= truth$accident_date) &&
        all(truth$settlement_date > truth$report_date),
      "Claim headers, reporting dates, settlement dates and ultimate truth reconcile")
check(unique_key(transactions, "transaction_id") &&
        unique_key(transactions, c("claim_id", "transaction_sequence")) &&
        unique_key(transactions, c("claim_id", "transaction_date")) &&
        !anyNA(transactions) && setequal(transactions$claim_id, events$claim_id) &&
        all(transactions$transaction_type %in%
              c("first_notice", "payment_and_review", "reserve_review", "closure")) &&
        all(transactions$claim_status %in% c("open", "closed")),
      "Transaction IDs and sequences are unique and reference existing claims")
check(valid_amounts(transactions$paid_loss_change) &&
        valid_amounts(transactions$case_reserve_change) &&
        all(transactions$paid_loss_change >= 0),
      "Transaction amounts are cent-precise; paid amounts never reverse")

transactions <- transactions |>
  arrange(claim_id, transaction_sequence) |>
  group_by(claim_id) |>
  mutate(sequence_valid = transaction_sequence == row_number(),
         paid_cents = as_cents(paid_loss_change),
         reserve_cents = as_cents(case_reserve_change),
         cumulative_paid_cents = cumsum(paid_cents),
         cumulative_reserve_cents = cumsum(reserve_cents)) |>
  ungroup()
check(all(transactions$sequence_valid) &&
        all(transactions$cumulative_reserve_cents >= 0) &&
        all(transactions$cumulative_reserve_cents[transactions$claim_status == "open"] > 0) &&
        all(transactions$cumulative_reserve_cents[transactions$claim_status == "closed"] == 0),
      "All transaction sequences are continuous and outstanding reserve balances are valid")

final_balances <- transactions |>
  group_by(claim_id) |>
  summarise(
    first_date = first(transaction_date),
    last_date = last(transaction_date),
    dates_ordered = all(diff(as.numeric(transaction_date)) > 0),
    first_notice_valid = first(transaction_type) == "first_notice" &&
      sum(transaction_type == "first_notice") == 1L,
    closure_valid = last(transaction_type) == "closure" &&
      sum(transaction_type == "closure") == 1L &&
      last(claim_status) == "closed" && sum(claim_status == "closed") == 1L,
    initial_payment_cents = first(paid_cents),
    initial_reserve_cents = first(reserve_cents),
    final_paid_cents = last(cumulative_paid_cents),
    final_reserve_cents = last(cumulative_reserve_cents),
    .groups = "drop"
  ) |>
  left_join(truth |> select(claim_id, report_date, settlement_date,
                            initial_case_reserve, ultimate_incurred_loss),
            by = "claim_id", relationship = "one-to-one")
check(nrow(final_balances) == nrow(ultimates) && !anyNA(final_balances) &&
        all(final_balances$first_date == final_balances$report_date) &&
        all(final_balances$last_date == final_balances$settlement_date) &&
        all(final_balances$dates_ordered & final_balances$first_notice_valid &
              final_balances$closure_valid) &&
        all(final_balances$initial_payment_cents == 0) &&
        all(final_balances$initial_reserve_cents == as_cents(final_balances$initial_case_reserve)),
      "Each claim opens at first notice and closes once, with no subsequent transactions")
check(all(final_balances$final_paid_cents == as_cents(final_balances$ultimate_incurred_loss)) &&
        all(final_balances$final_reserve_cents == 0) &&
        sum(transactions$paid_cents) == sum(as_cents(ultimates$ultimate_incurred_loss)) &&
        sum(transactions$reserve_cents) == 0,
      "All full-runoff payments reconcile exactly to original ultimates; reserves release to zero")

# 6. Reconstruct as-of valuations independently from transaction cutoff dates

valuation_years <- sort(unique(policy_terms$calendar_year))
valuation_exhibits <- vector("list", length(valuation_years))

for (j in seq_along(valuation_years)) {
  valuation_year <- valuation_years[j]
  valuation_date <- as.Date(sprintf("%04d-12-31", valuation_year))
  # Header and transaction extracts are cut separately. Unreported claims
  # cannot appear in the as-of header OR transaction extracts.
  as_of_headers <- report_headers |> filter(report_date <= valuation_date)
  as_of_transactions <- transactions |> filter(transaction_date <= valuation_date)
  check(setequal(as_of_headers$claim_id, as_of_transactions$claim_id) &&
          all(as_of_transactions$transaction_date <= valuation_date) &&
          all(as_of_headers$accident_date <= valuation_date) &&
          all(as_of_headers$calendar_year <= valuation_year),
        paste("As-of header/transaction cutoff integrity at", valuation_date))

  as_of_balances <- as_of_transactions |>
    group_by(claim_id) |>
    summarise(
      paid_cents = sum(paid_cents),
      outstanding_cents = sum(reserve_cents),
      closed = last(claim_status) == "closed",
      .groups = "drop"
    )
  # Join private truth ONLY for instructor validation, including IBNR.
  as_of <- truth |>
    filter(accident_date <= valuation_date) |>
    select(claim_id, policy_year, calendar_year, report_date, settlement_date,
           ultimate_incurred_loss) |>
    left_join(as_of_balances, by = "claim_id", relationship = "one-to-one") |>
    mutate(reported = !is.na(paid_cents),
           paid_cents = coalesce(paid_cents, 0),
           outstanding_cents = coalesce(outstanding_cents, 0),
           closed = coalesce(closed, FALSE),
           incurred_cents = paid_cents + outstanding_cents,
           ultimate_cents = as_cents(ultimate_incurred_loss),
           open = reported & !closed,
           valuation_year = .env$valuation_year)
  check(all(as_of$reported == (as_of$report_date <= valuation_date)) &&
          all(as_of$closed == (as_of$settlement_date <= valuation_date)) &&
          all(as_of$incurred_cents[!as_of$reported] == 0) &&
          all(as_of$paid_cents <= as_of$ultimate_cents) &&
          all(as_of$incurred_cents[as_of$closed] == as_of$ultimate_cents[as_of$closed]) &&
          all(as_of$outstanding_cents[as_of$closed] == 0),
        paste("As-of paid, case, incurred, IBNR and closure reconciliation at", valuation_date))

  valuation_exhibits[[j]] <- as_of |>
    group_by(policy_year, calendar_year, valuation_year) |>
    summarise(
      claims = n(),
      reported_claims = sum(reported),
      unreported_claims = sum(!reported),
      closed_claims = sum(closed),
      open_claims = sum(open),
      paid_loss = sum(paid_cents) / 100,
      case_reserve = sum(outstanding_cents) / 100,
      incurred_loss = sum(incurred_cents) / 100,
      true_ultimate = sum(ultimate_cents) / 100,
      incurred_to_ultimate = safe_ratio(sum(incurred_cents), sum(ultimate_cents)),
      large_claims = sum(ultimate_incurred_loss >= LARGE_LOSS_THRESHOLD),
      large_closed_claims = sum(closed & ultimate_incurred_loss >= LARGE_LOSS_THRESHOLD),
      .groups = "drop"
    ) |>
    mutate(development_month = 12L * (valuation_year - calendar_year + 1L),
           closed_pct = closed_claims / claims,
           large_closed_pct = safe_ratio(large_closed_claims, large_claims))
}

valuation_summary <- bind_rows(valuation_exhibits) |>
  arrange(policy_year, valuation_year)
check(all(valuation_summary$reported_claims ==
            valuation_summary$closed_claims + valuation_summary$open_claims) &&
        all(valuation_summary$claims ==
              valuation_summary$reported_claims + valuation_summary$unreported_claims),
      "All as-of reported, unreported, open and closed claim counts reconcile")

# Independently compare all 60 stored year-end development cells with Step 15.
# All currency comparisons use integer cents; reported claim counts are exact.
reconstructed <- valuation_summary |>
  transmute(policy_year, valuation_year, reported_claims,
            paid_loss, outstanding_case_reserve = case_reserve,
            reported_incurred_loss = incurred_loss) |>
  pivot_longer(-c(policy_year, valuation_year), names_to = "metric", values_to = "amount") |>
  transmute(check = paste0(metric, ", Year ", policy_year, " at ", valuation_year),
            reconstructed_cents = round(amount * 100))

previous <- prior_validation |>
  filter(step == "15_simulate_claim_transactions",
         expected == "Independent reconstruction in Step 16") |>
  transmute(check, previous_cents = round(as.numeric(actual) * 100))

compare <- reconstructed |>
  left_join(previous, by = "check", relationship = "one-to-one")
check(unique_key(previous, "check") && unique_key(reconstructed, "check") &&
        nrow(previous) == nrow(reconstructed) &&
        !anyNA(compare) &&
        all(compare$reconstructed_cents == compare$previous_cents),
      "Independent year-end paid, reserve, incurred and reported claim totals match Step 15")

# 7. Final annual statistics, separate from the validation assertions

annual <- exposure |>
  group_by(policy_year) |>
  summarise(vehicle_terms = n(), earned_car_years = sum(earned_exposure),
            shortened_terms = sum(earned_exposure < 1), .groups = "drop") |>
  left_join(frequency |>
              group_by(policy_year) |>
              summarise(claim_free_pct = mean(claim_count == 0),
                        max_claims_per_term = max(claim_count),
                        total_claims = sum(claim_count), .groups = "drop"),
            by = "policy_year", relationship = "one-to-one") |>
  left_join(ultimates |>
              group_by(policy_year) |>
              summarise(ultimate_loss = sum(ultimate_incurred_loss),
                        large_claims = sum(ultimate_incurred_loss >= LARGE_LOSS_THRESHOLD),
                        large_loss_share = sum(ultimate_incurred_loss[
                          ultimate_incurred_loss >= LARGE_LOSS_THRESHOLD]) / sum(ultimate_incurred_loss),
                        excess_cases = sum(excess_of_limit_ind),
                        .groups = "drop"),
            by = "policy_year", relationship = "one-to-one") |>
  mutate(frequency = total_claims / earned_car_years,
         severity = ultimate_loss / total_claims,
         ultimate_pure_premium = ultimate_loss / earned_car_years) |>
  arrange(policy_year)

check(sum(annual$vehicle_terms) == nrow(vehicles) &&
        sum(annual$total_claims) == nrow(ultimates) &&
        sum(annual$shortened_terms) == nrow(total_losses) &&
        abs(sum(annual$ultimate_loss) - sum(ultimates$ultimate_incurred_loss)) < CENT_TOLERANCE,
      "Final annual exposure, claim and ultimate-loss totals reconcile to all source tables")

# Final reference counts are descriptive comparisons, not forced calibration.
summary_metrics <- tibble(
  check = c("Unique accounts", "Policy terms", "Vehicle terms", "Earned car-years",
            "Driver terms", "Claims", "Ultimate losses", "Total-loss events",
            "Excess-of-limit claims", "Unique accidents", "Unique driver violations",
            "Driver history rows", "Claim transaction rows"),
  expected = c("202264", "1003064", "1693649", "1693625.6357", "1741203", "53147",
               "890541244.84", "50", "4", "95902", "349730", "824474", "229766"),
  actual = c(sprintf("%.0f", nrow(accounts)), sprintf("%.0f", nrow(policy_terms)),
             sprintf("%.0f", nrow(vehicles)), sprintf("%.4f", sum(exposure$earned_exposure)),
             sprintf("%.0f", nrow(drivers)), sprintf("%.0f", nrow(ultimates)),
             sprintf("%.2f", sum(as_cents(ultimates$ultimate_incurred_loss)) / 100),
             sprintf("%.0f", nrow(total_losses)), sprintf("%.0f", sum(ultimates$excess_of_limit_ind)),
             sprintf("%.0f", nrow(driver_accidents)), sprintf("%.0f", nrow(violations)),
             sprintf("%.0f", nrow(history)), sprintf("%.0f", nrow(transactions)))
) |>
  mutate(expected = paste("Prior run:", expected),
         purpose = "Final comparison to the original synthetic population")

annual_summary <- annual |>
  select(policy_year, vehicle_terms, earned_car_years, total_claims, ultimate_loss,
         frequency, severity, ultimate_pure_premium) |>
  pivot_longer(-policy_year, names_to = "metric", values_to = "value") |>
  transmute(check = paste(metric, "Year", policy_year), expected = "Descriptive",
            actual = if_else(metric == "frequency", sprintf("%.5f", value), sprintf("%.2f", value)),
            purpose = "Final annual ultimate experience, with frequency per earned car-year")

closure_diagnostics <- valuation_summary |>
  filter(development_month == 12L) |>
  transmute(check = paste("12-month large-claim closure rate, Year", policy_year),
            expected = "Descriptive", actual = sprintf("%.2f%%", 100 * large_closed_pct),
            purpose = "Independently calculated proportion of large claims closed")

# Ensure the corrected Step 15 diagnostic was actually regenerated before freeze.
step15_closure <- prior_validation |>
  filter(step == "15_simulate_claim_transactions",
         check %in% closure_diagnostics$check) |>
  select(check, reported = actual)
closure_compare <- left_join(closure_diagnostics, step15_closure,
                             by = "check", relationship = "one-to-one")
check(nrow(step15_closure) == nrow(closure_diagnostics) &&
        !anyNA(closure_compare$reported) &&
        all(closure_compare$reported == closure_compare$actual),
      "Large-claim closure rates match independent reconstruction")

final_diagnostics <- bind_rows(summary_metrics, annual_summary, closure_diagnostics) |>
  mutate(step = "16_validate_population", status = "INFO") |>
  select(step, check, expected, actual, status, purpose)

write_checks(final_diagnostics)

# 8. Promote the validated tables in place and finalize the active version.
# Moving the directory avoids storing two copies of a large frozen population.
check(file.rename(intermediate_dir, release_dir),
      "Validated intermediate tables promoted to frozen data directory")
required_outputs <- c(file.path("data", required_data), required_sources,
                      "run_config.R", "run_manifest.csv", "validation.csv")
tryCatch({
  write_checks(final_diagnostics)
  record_step(run, "16_validate_population.R", "PASS")
  finalize_run(run, required_outputs, validation_passed = TRUE)
}, error = function(e) {
  if (!file.exists(file.path(run$directory, "FINALIZED"))) {
    if (!file.rename(release_dir, intermediate_dir)) {
      stop("Finalization failed and data could not be moved back to intermediate: ", conditionMessage(e))
    }
    record_step(run, "16_validate_population.R", "FAIL", conditionMessage(e))
  }
  stop(e)
})
message("Population finalized: ", run$directory)
message("Frozen population data: ", release_dir)
message("Validation: ", validation_file)
message("Archive the entire version privately before starting baseline development.")
