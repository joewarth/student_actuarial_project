# =============================================================================
# 06_validate_claims.R
# INSTRUCTOR ONLY -- final, read-only validation of the generated population,
# claims, driver history and claim transaction files. No simulation inputs or
# output RDS tables are modified. Only private diagnostic CSVs are written.
# Run after claims scripts 01-05 and population script 12.
# =============================================================================

library(dplyr)
library(here)

population_dir <- here("simulation", "population", "data", "output")
claims_dir <- here("simulation", "claims", "data", "output")
diagnostic_dir <- here("simulation", "claims", "diagnostics", "tables")
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)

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

# Each substantive check must pass, including those that reconcile different
# scripts. An assertion failure stops execution with a named error.
validation_results <- list()
check <- function(condition, label) {
  if (!isTRUE(condition)) stop(paste("FAILED:", label), call. = FALSE)
  validation_results[[length(validation_results) + 1L]] <<-
    tibble(check = label, result = "PASS")
  cat("PASS |", label, "\n")
}
load_table <- function(directory, name, required_columns) {
  path <- file.path(directory, paste0(name, ".rds"))
  if (!file.exists(path)) stop("Missing input: ", path, call. = FALSE)
  data <- readRDS(path)
  missing <- setdiff(required_columns, names(data))
  if (length(missing)) {
    stop(name, " is missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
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

cat("\n============================================================\n")
cat("FINAL CLAIMS VALIDATION\n")
cat("============================================================\n")

# =============================================================================
# 1. Cross-table population and claim frequency checks
# =============================================================================

policy_terms <- load_table(population_dir, "policy_terms",
                          c(policy_key, "calendar_year", "effective_date", "expiration_date")) |>
  select(all_of(policy_key), calendar_year, effective_date, expiration_date)
vehicles <- load_table(population_dir, "vehicles", vehicle_key) |>
  select(all_of(vehicle_key))
drivers <- load_table(population_dir, "drivers", c(driver_key, "driver_age")) |>
  select(all_of(driver_key), driver_age)

frequency <- load_table(claims_dir, "vehicle_frequency",
                        c(vehicle_key, "calendar_year", "claim_count", "count_distribution")) |>
  select(all_of(vehicle_key), calendar_year, claim_count, count_distribution)
events <- load_table(claims_dir, "claim_events", c(claim_key, "claim_sequence"))
ultimates <- load_table(claims_dir, "claims_ultimate",
  c(claim_key, "claim_sequence", limit_fields, "claim_type", "ground_up_loss",
    "limited_pd", "limited_bi", "max_allocated_bi_per_person", "limited_liability_loss",
    "excess_liability_loss", "excess_of_limit_ind", "ultimate_incurred_loss"))
exposure <- load_table(claims_dir, "vehicles_with_exposure",
   c(vehicle_key, "coverage_effective_date", "coverage_expiration_date", "earned_exposure")) |>
   select(all_of(vehicle_key), coverage_effective_date, coverage_expiration_date, earned_exposure)
total_losses <- load_table(claims_dir, "total_loss_events",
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

# =============================================================================
# 2. Coverage dates, exposure and liability limits
# =============================================================================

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

limits <- load_table(claims_dir, "policy_split_limits", c(policy_key, limit_fields)) |>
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

# =============================================================================
# 3. Link accidents to drivers and independently reconstruct historical windows
# =============================================================================

driver_accidents <- load_table(claims_dir, "driver_accident_events",
  c("event_id", "driver_id", "event_date", "event_type", "event_calendar_year",
    "driver_age_at_event", "source", "claim_id", "vehicle_id", "event_policy_id"))
violations <- load_table(population_dir, "driver_violation_events",
  c("event_id", "driver_id", "event_date", "event_type", "event_calendar_year",
    "driver_age_at_event"))
profiles <- load_table(population_dir, "driver_history_profiles",
  c("driver_id", "first_calendar_year", "first_licensed_calendar_year")) |>
  select(driver_id, first_calendar_year, first_licensed_calendar_year)
history_columns <- c("policy_id", "account_id", "policy_year", "driver_id",
                     "effective_date", "event_id", "event_type", "event_date")
history <- load_table(population_dir, "driver_accidents_violations_history",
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

# =============================================================================
# 4. Claim reporting, transactions and ultimate reconciliation
# =============================================================================

report_headers <- load_table(claims_dir, "claims_reported", c(claim_key, "report_date"))
truth <- load_table(claims_dir, "claim_development_truth",
  c(claim_key, "report_date", "settlement_date", "report_year",
    "initial_case_reserve", "ultimate_incurred_loss"))
transactions <- load_table(claims_dir, "claim_transactions",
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

# =============================================================================
# 5. Reconstruct as-of valuations independently from transaction cutoff dates
# =============================================================================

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

# Compare against script 05's original development diagnostic, if available.
# This is an independent reconstruction from the saved transaction records.
original_diagnostic <- file.path(diagnostic_dir, "claim_development_summary.csv")
if (file.exists(original_diagnostic)) {
  previous <- readr::read_csv(original_diagnostic, show_col_types = FALSE) |>
    select(policy_year, valuation_year, previous_incurred = reported_incurred_loss,
           previous_paid = paid_loss, previous_case = outstanding_case_reserve,
           previous_reported = reported_claims)
  compare <- valuation_summary |>
    left_join(previous, by = c("policy_year", "valuation_year"), relationship = "one-to-one")
  check(nrow(previous) == nrow(valuation_summary) && !anyNA(compare$previous_incurred) &&
          all(abs(compare$incurred_loss - compare$previous_incurred) < CENT_TOLERANCE) &&
          all(abs(compare$paid_loss - compare$previous_paid) < CENT_TOLERANCE) &&
          all(abs(compare$case_reserve - compare$previous_case) < CENT_TOLERANCE) &&
          all(compare$reported_claims == compare$previous_reported),
        "Independent valuation reconstruction matches the earlier incurred-development exhibit")
}

# =============================================================================
# 6. Final annual statistics, separate from the validation assertions
# =============================================================================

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

cat("\n============================================================\n")
cat("FINAL CLAIMS VALIDATION: ALL CHECKS PASSED\n")
cat("============================================================\n")
cat("Checks passed:", length(validation_results), "\n")
cat("Vehicle terms:", format(nrow(vehicles), big.mark = ","), "\n")
cat("Earned car-years:", format(round(sum(exposure$earned_exposure), 2), big.mark = ","), "\n")
cat("Claims:", format(nrow(ultimates), big.mark = ","), "\n")
cat("Ultimate losses:", format(sum(as_cents(ultimates$ultimate_incurred_loss)) / 100,
                             big.mark = ",", scientific = FALSE), "\n")
cat("Total-loss events:", nrow(total_losses), "\n")
cat("Excess-of-limit claims:", sum(ultimates$excess_of_limit_ind), "\n")
cat("Driver terms:", format(nrow(drivers), big.mark = ","), "\n")
cat("Unique driver accident events:", format(nrow(driver_accidents), big.mark = ","), "\n")
cat("Unique driver violations:", format(nrow(violations), big.mark = ","), "\n")
cat("Driver history snapshot rows:", format(nrow(history), big.mark = ","), "\n")
cat("Transaction rows:", format(nrow(transactions), big.mark = ","), "\n")

cat("\nFinal loss experience by policy year:\n")
print(annual, width = Inf)
cat("\n12-month incurred loss and closure statistics by policy year:\n")
print(valuation_summary |>
        filter(development_month == 12L) |>
        select(policy_year, claims, reported_claims, unreported_claims,
               closed_pct, large_closed_pct, incurred_loss, true_ultimate,
               incurred_to_ultimate), width = Inf)
cat("\nExperience available at the end of each policy year (instructor diagnostics):\n")
print(valuation_summary |>
        group_by(valuation_year) |>
        summarise(reported_claims = sum(reported_claims),
                  open_claims = sum(open_claims),
                  closed_claims = sum(closed_claims),
                  unreported_claims = sum(unreported_claims),
                  incurred_loss = sum(incurred_loss), .groups = "drop"), width = Inf)

readr::write_csv(bind_rows(validation_results),
                file.path(diagnostic_dir, "final_claims_validation.csv"))
readr::write_csv(annual,
                file.path(diagnostic_dir, "final_claims_annual_summary.csv"))
readr::write_csv(valuation_summary,
                file.path(diagnostic_dir, "final_claims_valuation_summary.csv"))
cat("\nSaved instructor-only validation exhibits to:\n", diagnostic_dir, "\n")
cat("No generated RDS files were changed.\n")
cat("The student database is NOT validated until its actual valuation-cutoff extracts are built.\n")
