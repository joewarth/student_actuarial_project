# Instructor only: simulate reporting, payment and case reserve movements.
# Ultimate losses remain unchanged. Complete runoff and diagnostics are private.
# Paid and case reserve transaction amounts are signed movements, not balances.

library(dplyr)
library(tidyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["claim_transactions"]]
# A new reserving practice applies by TRANSACTION calendar date, not accident
# year. These are deliberately imperfect estimates, not fixed development factors.
PRE_CHANGE_RESERVE_FACTOR <- 0.85
POST_CHANGE_RESERVE_FACTOR <- 1.20
FNOL_LOG_SD <- 0.45
INITIAL_PD_BENCHMARK <- 6500
INITIAL_BI_BENCHMARK <- 35000
BENCHMARK_ANNUAL_TREND <- 0.03
MAX_SETTLEMENT_DAYS <- 3653L
LARGE_LOSS_THRESHOLD <- 100000

intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")
header_output <- file.path(intermediate_dir, "claims_reported.rds")
transaction_output <- file.path(intermediate_dir, "claim_transactions.rds")
truth_output <- file.path(intermediate_dir, "claim_development_truth.rds")

# 1. Load the original ultimate claim events.
set.seed(seed)
claims <- readRDS(file.path(intermediate_dir, "claims_ultimate.rds")) |>
  select(claim_id, vehicle_id, policy_id, account_id, policy_year, calendar_year,
         accident_date, claim_type, ultimate_incurred_loss,
         bi_limit_per_accident, pd_limit) |>
  arrange(policy_year, claim_id)

stopifnot(nrow(claims) > 0L, !anyNA(claims),
          !anyDuplicated(claims$claim_id),
          inherits(claims$accident_date, "Date"),
          all(claims$calendar_year == as.integer(format(claims$accident_date, "%Y"))),
          all(claims$claim_type %in% c("pd_only", "ordinary_bi", "severe_bi")),
          all(is.finite(claims$ultimate_incurred_loss)),
          all(claims$ultimate_incurred_loss > 0))
FIRST_YEAR <- min(claims$calendar_year)
LAST_YEAR <- max(claims$calendar_year)
RESERVE_CHANGE_YEAR <- FIRST_YEAR + 1L
RESERVE_CHANGE_DATE <- as.Date(sprintf("%04d-01-01", RESERVE_CHANGE_YEAR))

# Only a broad PD/BI distinction is presumed known at report. Severe BI is
# deliberately pooled with ordinary BI when setting initial reserve amounts.
claims <- claims |>
  mutate(loss_group = if_else(claim_type == "pd_only", "PD", "BI"),
         contractual_ceiling = if_else(loss_group == "PD",
                                       pd_limit, pd_limit + bi_limit_per_accident),
         ultimate_cents = round(ultimate_incurred_loss * 100))

stopifnot(all(claims$ultimate_cents > 0),
          all(abs(claims$ultimate_cents / 100 - claims$ultimate_incurred_loss) < 1e-7))

# 2. Historical severity benchmarks and reserving practice

# Treat past accident-year aggregate ultimate severities as the simulator's
# proxy for historical actuarial ultimate severity estimates. They are private
# calibration inputs, NOT information supplied to students or claim adjusters.
# Do not use the current accident year's aggregate or individual ultimate in
# setting FNOL reserves. Year 1 uses selected pre-period historical benchmarks.
# A modest annual trend projects the most recent prior benchmark forward.

historical_severity <- claims |>
  group_by(calendar_year, loss_group) |>
  summarise(mean_severity = mean(ultimate_incurred_loss), .groups = "drop")

benchmark_years <- seq.int(FIRST_YEAR, LAST_YEAR + 12L)
severity_benchmarks <- expand_grid(benchmark_year = benchmark_years,
                                    loss_group = c("PD", "BI")) |>
  mutate(
    historical_year = pmin(benchmark_year - 1L, LAST_YEAR)
  ) |>
  left_join(historical_severity,
            by = c("historical_year" = "calendar_year", "loss_group"),
            relationship = "many-to-one") |>
  mutate(
    historical_severity = coalesce(mean_severity,
      if_else(loss_group == "PD", INITIAL_PD_BENCHMARK, INITIAL_BI_BENCHMARK)),
    projected_severity = historical_severity *
      (1 + BENCHMARK_ANNUAL_TREND)^(benchmark_year - historical_year)
  ) |>
  select(benchmark_year, loss_group, historical_year, projected_severity)

# A two-column lookup avoids repeatedly scanning a data frame per transaction.
benchmark_matrix <- severity_benchmarks |>
  select(benchmark_year, loss_group, projected_severity) |>
  pivot_wider(names_from = loss_group, values_from = projected_severity) |>
  arrange(benchmark_year)
stopifnot(identical(benchmark_matrix$benchmark_year, benchmark_years))
lookup_benchmark <- function(year, loss_group) {
  idx <- match(year, benchmark_matrix$benchmark_year)
  ifelse(loss_group == "PD", benchmark_matrix$PD[idx], benchmark_matrix$BI[idx])
}
reserve_factor <- function(year) {
  ifelse(year < RESERVE_CHANGE_YEAR, PRE_CHANGE_RESERVE_FACTOR,
         POST_CHANGE_RESERVE_FACTOR)
}

# 3. Reporting delays, initial reserves and closure dates

n_claims <- nrow(claims)
# Reporting lags are heterogeneous. Most accidents are reported quickly;
# a small minority have much longer reporting delays (including IBNR).
# Serious BI often receives prompt notice but takes longer to resolve.
u <- runif(n_claims)
fast_threshold <- ifelse(claims$claim_type == "pd_only", 0.82,
                        ifelse(claims$claim_type == "severe_bi", 0.74, 0.63))
medium_threshold <- ifelse(claims$claim_type == "pd_only", 0.98,
                          ifelse(claims$claim_type == "severe_bi", 0.96, 0.93))
report_lag <- ifelse(
  u < fast_threshold, sample(0:7, n_claims, replace = TRUE),
  ifelse(u < medium_threshold, sample(8:60, n_claims, replace = TRUE),
         sample(61:365, n_claims, replace = TRUE))
)
# Some especially late injury notifications can take over a year.
very_late <- claims$loss_group == "BI" & runif(n_claims) < 0.006
report_lag[very_late] <- sample(366:540, sum(very_late), replace = TRUE)
report_date <- claims$accident_date + as.integer(report_lag)
report_year <- as.integer(format(report_date, "%Y"))
fnol_benchmark <- lookup_benchmark(report_year, claims$loss_group)
fnol_regime_factor <- reserve_factor(report_year)

# Mean-one lognormal noise. The initial reserve has NO direct relationship to
# this claim's individual ultimate, within a broad PD/BI category and limit.
# Initial case reserves may greatly exceed or fall short of eventual payments.
fnol_noise <- rlnorm(n_claims, meanlog = -FNOL_LOG_SD^2 / 2, sdlog = FNOL_LOG_SD)
fnol_cents <- pmax(1, round(100 * pmin(
  claims$contractual_ceiling,
  fnol_benchmark * fnol_regime_factor * fnol_noise
)))

# Settlement time is private simulation truth. Larger claims and complex injury
# claims tend to close later, but substantial independent randomness remains.
# Medians are in days AFTER first notice; all claims eventually settle in
# the complete private runoff. Recent claims remain open at valuation dates.
base_settlement_days <- case_when(
  claims$claim_type == "pd_only" ~ 65,
  claims$claim_type == "ordinary_bi" ~ 480,
  TRUE ~ 1250
)
settlement_log_sd <- case_when(
  claims$claim_type == "pd_only" ~ 0.95,
  claims$claim_type == "ordinary_bi" ~ 0.85,
  TRUE ~ 0.65
)
size_multiplier <- pmin(3.5, pmax(0.55,
  (claims$ultimate_incurred_loss / fnol_benchmark)^0.38))
settlement_days <- as.integer(pmin(MAX_SETTLEMENT_DAYS, pmax(1,
  round(rlnorm(n_claims, log(base_settlement_days * size_multiplier),
              settlement_log_sd)))))
settlement_date <- report_date + settlement_days

# Counts of intermediate reviews vary with duration; larger cases usually have
# more, but long inactive periods and rapid sequences of updates both occur.
review_count <- as.integer(pmin(14L, settlement_days - 1L,
  rpois(n_claims, pmin(10, settlement_days / 105)) +
    as.integer(claims$loss_group == "BI" & settlement_days >= 60L)))

claim_development_truth <- claims |>
  transmute(claim_id, vehicle_id, policy_id, account_id, policy_year,
            calendar_year, accident_date, claim_type, loss_group,
            ultimate_incurred_loss, contractual_ceiling,
            report_date = .env$report_date,
            report_year = .env$report_year,
            reporting_lag_days = as.integer(report_lag),
            initial_severity_benchmark = fnol_benchmark,
            initial_reserve_factor = fnol_regime_factor,
            initial_case_reserve = fnol_cents / 100,
            settlement_date = .env$settlement_date,
            settlement_lag_days = settlement_days,
            intermediate_review_count = review_count)

stopifnot(!anyNA(claim_development_truth),
          all(report_date >= claims$accident_date),
          all(settlement_date > report_date),
          all(is.finite(fnol_cents)), all(fnol_cents > 0),
          all(review_count < settlement_days))

# 4. Generate event-level paid and case reserve transactions

# Use integer valued cents (stored as doubles to avoid R integer overflow).
# First notice establishes a case reserve; no payment is assumed at FNOL.
# On later events we can make a partial payment and/or revise case reserves.
# Estimates learn the true loss gradually, with independent and persistent
# reserve error. Incurred can rise OR fall; it is not a smooth development curve.
# Payments never decrease, and the final payment plus release of case reserves
# brings the claim exactly to the already-simulated ultimate.
# Closure is terminal; reopened claims and recoveries are outside this scope.

simulate_one_claim <- function(i) {
  duration <- settlement_days[i]
  k <- review_count[i]
  mid_days <- if (k > 0L) sort(sample.int(duration - 1L, k)) else integer(0)

  # A subset of intermediate events includes partial payments.
  # PD tends to have fewer installments than BI. Keep a positive closing payment.
  partial_payment <- if (k > 0L) {
    payment_probability <- if (claims$loss_group[i] == "PD") 0.32 else 0.52
    runif(k) < payment_probability
  } else logical(0)
  partial_paid <- numeric(k)
  m <- sum(partial_payment)
  if (m > 0L && claims$ultimate_cents[i] > 1) {
    paid_fraction <- min(0.90, rbeta(1L, 2, 2.4))
    total_partial <- min(claims$ultimate_cents[i] - 1,
                         floor(claims$ultimate_cents[i] * paid_fraction))
    pay_weights <- rgamma(m, shape = 1.25, rate = 1)
    cumulative <- round(total_partial * cumsum(pay_weights / sum(pay_weights)))
    partial_paid[partial_payment] <- diff(c(0, cumulative))
  }
  paid_cents <- c(0, partial_paid, claims$ultimate_cents[i] - sum(partial_paid))
  cumulative_paid <- cumsum(paid_cents)

  # Compute reserve BALANCES at each event; differences are saved as transactions.
  outstanding <- c(fnol_cents[i], numeric(k), 0)
  if (k > 0L) {
    progress <- mid_days / duration
    event_year <- as.integer(format(report_date[i] + mid_days, "%Y"))
    historical_estimate <- lookup_benchmark(event_year, claims$loss_group[i]) *
      reserve_factor(event_year) * fnol_noise[i]

    # Early revisions still rely on coarse estimates. Later reviews have more
    # claim-specific information, with fluctuating estimates and fading bias.
    learning_weight <- progress^0.70
    residual_log_sd <- (if (claims$loss_group[i] == "PD") 0.35 else 0.55) *
      (1 - 0.65 * progress)
    update_noise <- rlnorm(k, -residual_log_sd^2 / 2, residual_log_sd)
    case_specific_estimate <- claims$ultimate_incurred_loss[i] *
      (1 + (reserve_factor(event_year) - 1) * (1 - progress)) *
      update_noise
    estimated_incurred <- (1 - learning_weight) * historical_estimate +
      learning_weight * case_specific_estimate

    # Actual payments can already exceed the current estimate. Open claims retain
    # at least a nominal reserve. Ordinary liability estimates respect combined
    # limits; an excess-of-limit contingency is recognized only late in runoff
    # (or once payments already exceed the contractual ceiling).
    ceiling <- rep(claims$contractual_ceiling[i], k)
    recognized_excess <- claims$ultimate_incurred_loss[i] > claims$contractual_ceiling[i] &
      (progress >= 0.60 | cumulative_paid[seq_len(k) + 1L] / 100 >
         claims$contractual_ceiling[i])
    ceiling[recognized_excess] <- claims$ultimate_incurred_loss[i] * 1.25
    estimated_cents <- round(pmin(estimated_incurred, ceiling) * 100)
    outstanding[seq_len(k) + 1L] <- pmax(
      1, estimated_cents - cumulative_paid[seq_len(k) + 1L]
    )
  }

  reserve_change <- diff(c(0, outstanding))
  event_types <- c("first_notice",
                  ifelse(partial_paid > 0, "payment_and_review", "reserve_review"),
                  "closure")
  # Avoid factor or Date coercion when concatenating lists across many claims.
  list(
    day = as.numeric(report_date[i]) + c(0, mid_days, duration),
    paid = paid_cents,
    reserve = reserve_change,
    type = event_types,
    status = c(rep("open", k + 1L), "closed")
  )
}

event_lists <- lapply(seq_len(n_claims), simulate_one_claim)
n_events <- vapply(event_lists, function(x) length(x$day), integer(1L))
extract_events <- function(field) unlist(lapply(event_lists, "[[", field), use.names = FALSE)

claim_transactions <- tibble(
  claim_id = rep(claims$claim_id, n_events),
  transaction_sequence = sequence(n_events),
  transaction_date = as.Date(extract_events("day"), origin = "1970-01-01"),
  transaction_type = extract_events("type"),
  paid_loss_change = extract_events("paid") / 100,
  case_reserve_change = extract_events("reserve") / 100,
  claim_status = extract_events("status")
) |>
  mutate(transaction_id = paste0(claim_id, "-T", sprintf("%02d", transaction_sequence)),
         .before = claim_id) |>
  arrange(claim_id, transaction_sequence)

rm(event_lists)
# The header is report-time information only. For a student extract, still filter
# report_date <= valuation_date, and do not infer status from the full runoff.
claims_reported <- claim_development_truth |>
  select(claim_id, vehicle_id, policy_id, account_id, policy_year,
         calendar_year, accident_date, report_date) |>
  arrange(claim_id)

# 5. Full-runoff validation

# Reconcile in integer cents, including many tiny negative reserve changes.
# This avoids binary floating-point rounding in payment/reserve checks.
balance_check <- claim_transactions |>
  group_by(claim_id) |>
  mutate(
    cumulative_paid_cents = cumsum(round(paid_loss_change * 100)),
    outstanding_reserve_cents = cumsum(round(case_reserve_change * 100)),
    cumulative_incurred_cents = cumulative_paid_cents + outstanding_reserve_cents
  ) |>
  ungroup()

claim_check <- balance_check |>
  group_by(claim_id) |>
  summarise(first_date = first(transaction_date), last_date = last(transaction_date),
            strictly_ordered = all(diff(as.numeric(transaction_date)) > 0),
            notice_events = sum(transaction_type == "first_notice"),
            closed_events = sum(claim_status == "closed"),
            initial_paid = first(cumulative_paid_cents),
            initial_reserve = first(outstanding_reserve_cents),
            final_paid = last(cumulative_paid_cents),
            final_reserve = last(outstanding_reserve_cents),
            final_incurred = last(cumulative_incurred_cents),
            final_status = last(claim_status),
            .groups = "drop") |>
  left_join(claim_development_truth |>
              select(claim_id, report_date, settlement_date, ultimate_incurred_loss,
                     initial_case_reserve),
            by = "claim_id", relationship = "one-to-one")

# 6. Instructor diagnostic exhibits: FNOL, reporting and incurred development

safe_ratio <- function(a, b) ifelse(b > 0, a / b, NA_real_)

fnol_reserve_summary <- claim_development_truth |>
  group_by(report_year) |>
  summarise(
    claims = n(),
    mean_benchmark = mean(initial_severity_benchmark),
    mean_initial_reserve = mean(initial_case_reserve),
    mean_ultimate = mean(ultimate_incurred_loss),
    aggregate_reserve_to_ultimate = sum(initial_case_reserve) / sum(ultimate_incurred_loss),
    median_absolute_error = median(abs(initial_case_reserve - ultimate_incurred_loss)),
    pct_under_reserved = mean(initial_case_reserve < ultimate_incurred_loss),
    pct_over_reserved = mean(initial_case_reserve > ultimate_incurred_loss),
    .groups = "drop"
  )

fnol_reserve_by_type <- claim_development_truth |>
  group_by(report_year, loss_group) |>
  summarise(
    claims = n(), mean_initial_reserve = mean(initial_case_reserve),
    mean_ultimate = mean(ultimate_incurred_loss),
    reserve_to_ultimate = sum(initial_case_reserve) / sum(ultimate_incurred_loss),
    reserve_ultimate_correlation = if (n() > 1L &&
      sd(initial_case_reserve) > 0 && sd(ultimate_incurred_loss) > 0)
      cor(initial_case_reserve, ultimate_incurred_loss) else NA_real_,
    .groups = "drop"
  )

reporting_and_settlement_summary <- claim_development_truth |>
  group_by(claim_type) |>
  summarise(
    claims = n(),
    report_lag_median = median(reporting_lag_days),
    report_lag_p90 = as.numeric(quantile(reporting_lag_days, 0.90)),
    pct_report_after_30_days = mean(reporting_lag_days > 30),
    settlement_lag_median = median(settlement_lag_days),
    settlement_lag_p90 = as.numeric(quantile(settlement_lag_days, 0.90)),
    .groups = "drop"
  )

# Repeat a true as-of valuation at each calendar year-end. Claims not yet
# reported contribute ZERO observed incurred, even though the instructor knows
# their eventual loss. No future closure status or reserve enters the snapshot.
# All years are included here for instructor diagnostics, including secret Y5.
# The year-end calendar matches the project's annual policy-term design.
valuation_years <- seq.int(FIRST_YEAR, LAST_YEAR)
development_snapshots <- vector("list", length(valuation_years))
closure_snapshots <- vector("list", length(valuation_years))
valuation_checks <- vector("list", length(valuation_years))

for (j in seq_along(valuation_years)) {
  valuation_year <- valuation_years[j]
  valuation_date <- as.Date(sprintf("%04d-12-31", valuation_year))

  observed <- claim_transactions |>
    filter(transaction_date <= valuation_date) |>
    group_by(claim_id) |>
    summarise(
      paid = sum(round(paid_loss_change * 100)) / 100,
      reserve = sum(round(case_reserve_change * 100)) / 100,
      closed = any(claim_status == "closed"),
      .groups = "drop"
    )

  as_of <- claim_development_truth |>
    filter(calendar_year <= valuation_year) |>
    select(claim_id, policy_year, calendar_year, claim_type,
           ultimate_incurred_loss, report_date, settlement_date) |>
    left_join(observed, by = "claim_id", relationship = "one-to-one") |>
    mutate(reported = !is.na(paid),
           paid = coalesce(paid, 0), reserve = coalesce(reserve, 0),
           closed = coalesce(closed, FALSE),
           open = reported & !closed,
           incurred = paid + reserve,
           valuation_year = .env$valuation_year,
           development_month = 12L * (valuation_year - calendar_year + 1L),
           large_loss = ultimate_incurred_loss >= LARGE_LOSS_THRESHOLD)

  valuation_checks[[j]] <- tibble(
    check = paste(c("Report cutoff differences", "Closure cutoff differences",
                    "Unreported claims with incurred loss", "Closed claims with incorrect incurred loss",
                    "Negative outstanding reserves", "Reported claim counts not reconciled",
                    "Closed claims with outstanding reserves"), "at", valuation_year),
    actual = c(sum(as_of$reported != (as_of$report_date <= valuation_date)),
               sum(as_of$closed != (as_of$settlement_date <= valuation_date)),
               sum(as_of$incurred[!as_of$reported] != 0),
               sum(abs(as_of$incurred[as_of$closed] -
                         as_of$ultimate_incurred_loss[as_of$closed]) >= 1e-6),
               sum(as_of$reserve < 0),
               as.integer(sum(as_of$reported) != sum(as_of$open) + sum(as_of$closed)),
               sum(as_of$reserve[as_of$closed] != 0))
  )

  development_snapshots[[j]] <- as_of |>
    group_by(policy_year, calendar_year, valuation_year, development_month) |>
    summarise(
      ultimate_claim_count = n(),
      reported_claims = sum(reported), unreported_claims = sum(!reported),
      closed_claims = sum(closed), open_claims = sum(open),
      reported_pct = mean(reported),
      closed_pct_of_all_claims = mean(closed),
      closed_pct_of_reported = safe_ratio(sum(closed), sum(reported)),
      paid_loss = sum(paid), outstanding_case_reserve = sum(reserve),
      reported_incurred_loss = sum(incurred),
      true_ultimate_loss = sum(ultimate_incurred_loss),
      unreported_ultimate_loss = sum(ultimate_incurred_loss[!reported]),
      incurred_to_ultimate = safe_ratio(sum(incurred), sum(ultimate_incurred_loss)),
      ultimate_to_incurred = safe_ratio(sum(ultimate_incurred_loss), sum(incurred)),
      open_incurred_to_ultimate = safe_ratio(sum(incurred[open]),
                                            sum(ultimate_incurred_loss[open])),
      open_case_reserve = sum(reserve[open]),
      open_true_unpaid_loss = sum(ultimate_incurred_loss[open] - paid[open]),
      open_reserve_to_true_unpaid = safe_ratio(sum(reserve[open]),
                               sum(ultimate_incurred_loss[open] - paid[open])),
      pct_open_under_reserved = safe_ratio(sum(open & incurred < ultimate_incurred_loss), sum(open)),
      pct_open_over_reserved = safe_ratio(sum(open & incurred > ultimate_incurred_loss), sum(open)),
      .groups = "drop"
    )

  closure_snapshots[[j]] <- as_of |>
    group_by(policy_year, valuation_year, development_month, large_loss) |>
    summarise(claims = n(), reported = sum(reported), closed = sum(closed),
              open = sum(open), unreported = sum(!reported),
              closed_pct = closed / claims,
              incurred_loss = sum(incurred),
              ultimate_loss = sum(ultimate_incurred_loss),
              incurred_to_ultimate = safe_ratio(sum(incurred), sum(ultimate_incurred_loss)),
              .groups = "drop")
}

development_summary <- bind_rows(development_snapshots) |>
  arrange(policy_year, development_month) |>
  group_by(policy_year) |>
  mutate(next_age_link_ratio = safe_ratio(lead(reported_incurred_loss),
                                         reported_incurred_loss)) |>
  ungroup()

# Calendar-year case reserve adequacy isolates open REPORTED claims and
# compares actual case reserves against their true remaining unpaid losses.
calendar_reserve_summary <- development_summary |>
  group_by(valuation_year) |>
  summarise(open_claims = sum(open_claims),
            outstanding_case_reserve = sum(open_case_reserve),
            true_unpaid_loss = sum(open_true_unpaid_loss),
            reserve_to_true_unpaid = safe_ratio(outstanding_case_reserve, true_unpaid_loss),
            .groups = "drop")

closure_summary <- bind_rows(closure_snapshots) |>
  arrange(policy_year, valuation_year, large_loss)

# Show that incurred movements are not monotonic; paid movements never reverse.
movement_summary <- claim_transactions |>
  filter(transaction_type != "first_notice") |>
  summarise(
    post_notice_events = n(),
    incurred_increases = sum(round((paid_loss_change + case_reserve_change) * 100) > 0),
    incurred_decreases = sum(round((paid_loss_change + case_reserve_change) * 100) < 0),
    zero_incurred_movements = sum(round((paid_loss_change + case_reserve_change) * 100) == 0),
    reserve_increases = sum(case_reserve_change > 0),
    reserve_decreases = sum(case_reserve_change < 0)
  )

# 7. Validate complete runoff and preserve reproducible valuation checks.
expected_counts <- c(n_claims, n_claims, n_claims, sum(n_events), rep(0, 25))
actual_counts <- c(
  nrow(claims_reported), nrow(claim_development_truth), nrow(claim_check),
  nrow(claim_transactions),
  sum(!complete.cases(claim_transactions)),
  sum(duplicated(claim_transactions$transaction_id)),
  sum(duplicated(claim_transactions[c("claim_id", "transaction_sequence")])),
  sum(duplicated(claim_transactions[c("claim_id", "transaction_date")])),
  length(setdiff(claims$claim_id, claim_transactions$claim_id)) +
    length(setdiff(claim_transactions$claim_id, claims$claim_id)),
  sum(claim_transactions$paid_loss_change < 0),
  sum(!is.finite(claim_transactions$paid_loss_change) |
        !is.finite(claim_transactions$case_reserve_change) |
        abs(claim_transactions$paid_loss_change * 100 - round(claim_transactions$paid_loss_change * 100)) > 1e-5 |
        abs(claim_transactions$case_reserve_change * 100 - round(claim_transactions$case_reserve_change * 100)) > 1e-5),
  sum(balance_check$outstanding_reserve_cents < 0),
  sum(balance_check$outstanding_reserve_cents[balance_check$claim_status == "open"] <= 0),
  sum(balance_check$cumulative_incurred_cents < 0),
  sum(!complete.cases(claim_check)),
  sum(claim_check$first_date != claim_check$report_date),
  sum(claim_check$last_date != claim_check$settlement_date),
  sum(!claim_check$strictly_ordered),
  sum(claim_check$notice_events != 1L),
  sum(claim_check$closed_events != 1L),
  sum(claim_check$initial_paid != 0),
  sum(claim_check$initial_reserve != round(claim_check$initial_case_reserve * 100)),
  sum(claim_check$final_status != "closed"),
  sum(claim_check$final_reserve != 0),
  sum(claim_check$final_paid != round(claim_check$ultimate_incurred_loss * 100)),
  sum(claim_check$final_incurred != round(claim_check$ultimate_incurred_loss * 100)),
  sum(claim_development_truth$report_date < claim_development_truth$accident_date),
  sum(claim_development_truth$settlement_date <= claim_development_truth$report_date),
  sum(claim_development_truth$initial_case_reserve <= 0)
)
checks <- tibble(
  step = "15_simulate_claim_transactions",
  check = c("Claim headers preserved", "Claim truth records preserved", "Claims with full runoff",
            "Transaction rows reconcile to generated event counts", "Missing transaction attributes",
            "Duplicate transaction IDs", "Duplicate claim-sequence keys", "Duplicate claim-date keys",
            "Original claim ID differences", "Negative paid movements", "Invalid transaction amounts",
            "Negative outstanding reserve balances", "Open claims with nonpositive case reserves",
            "Negative incurred balances", "Incomplete runoff records", "First event not on report date",
            "Last event not on settlement date", "Claims with unordered events",
            "Claims with incorrect first-notice counts", "Claims with incorrect closure counts",
            "Paid loss at first notice", "Initial reserve reconciliation differences",
            "Claims not closed at final runoff", "Final reserve balances not zero",
            "Final payments differ from ultimate", "Final incurred differs from ultimate",
            "Reports before accident", "Settlements on or before report", "Nonpositive initial reserves"),
  expected = sprintf("%.0f", expected_counts),
  actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL", missing = "FAIL"),
  purpose = c("One header per original claim", "One private development record per claim",
              "Every original claim has an opening and final runoff", "All simulated transactions are retained",
              "Complete transaction identifiers, dates, amounts and status",
              "Unique transaction identifiers", "One transaction per claim sequence",
              "Separate dates for each transaction on a claim", "No claims created or removed",
              "Payments never reverse", "Amounts are finite and cent-precise",
              "Outstanding case reserves cannot be negative", "Open claims retain positive reserves",
              "Cumulative incurred cannot be negative", "Full runoff matches private claim truth",
              "The first transaction occurs on first notice", "The last transaction occurs on closure",
              "Transactions are strictly chronological", "Every claim opens once", "Every claim closes once",
              "First notice establishes reserves only", "First notice agrees with generated reserve",
              "Closure is terminal", "Case reserve is released at settlement",
              "Full-runoff payments match the original simulated ultimate to the cent",
              "Final incurred equals the full-runoff payment", "Report cannot precede loss",
              "Settlement must follow report", "First notice establishes a positive case reserve")
)

as_of_checks <- bind_rows(valuation_checks) |>
  mutate(step = "15_simulate_claim_transactions", expected = "0",
         status = if_else(actual == 0, "PASS", "FAIL", missing = "FAIL"),
         actual = sprintf("%.0f", actual),
         purpose = "Reconcile reported, open and closed claim balances at the historical cutoff") |>
  select(step, check, expected, actual, status, purpose)

# Reserve adequacy and settlement timing are review thresholds, not hard constraints.
early <- fnol_reserve_summary$aggregate_reserve_to_ultimate[fnol_reserve_summary$report_year == FIRST_YEAR]
later <- fnol_reserve_summary$aggregate_reserve_to_ultimate[fnol_reserve_summary$report_year == RESERVE_CHANGE_YEAR]
latest <- development_summary$closed_pct_of_all_claims[
  development_summary$calendar_year == LAST_YEAR & development_summary$valuation_year == LAST_YEAR]
review_values <- c(if (length(early) == 1L) early else NA_real_,
                   if (length(later) == 1L) later else NA_real_,
                   if (length(latest) == 1L) latest else NA_real_)
review_ok <- c(review_values[1] < 1, review_values[2] > 1, review_values[3] <= 0.85)
review_checks <- tibble(
  step = "15_simulate_claim_transactions",
  check = c("Initial reserve adequacy, before practice change",
            "Initial reserve adequacy, after practice change",
            "Latest accident-year closure rate"),
  expected = c("Below 100%", "Above 100%", "At most 85%"),
  actual = sprintf("%.2f%%", 100 * review_values),
  status = if_else(review_ok, "PASS", "WARN", missing = "WARN"),
  purpose = c("Year 1 initial estimates should generally under-reserve",
              "Year 2 initial estimates should generally over-reserve",
              "Recent claims should remain materially immature at final valuation")
)

# Keep exact cent-precise valuation totals in the existing validation CSV.
# Step 16 independently reconstructs these values from the saved RDS tables.
development_metrics <- c("reported_claims", "paid_loss", "outstanding_case_reserve",
                         "reported_incurred_loss")
valuation_diagnostics <- development_summary |>
  select(policy_year, valuation_year, all_of(development_metrics)) |>
  pivot_longer(all_of(development_metrics), names_to = "metric", values_to = "value") |>
  transmute(check = paste0(metric, ", Year ", policy_year, " at ", valuation_year),
            expected = "Independent reconstruction in Step 16",
            actual = sprintf("%.2f", value),
            purpose = "Private year-end development cell, with loss amounts precise to cents")

annual <- filter(development_summary, development_month == 12L)
year_end <- development_summary |>
  group_by(valuation_year) |>
  summarise(across(c(reported_claims, open_claims, closed_claims, unreported_claims,
                     reported_incurred_loss), sum), .groups = "drop")
large_12 <- closure_summary |> filter(development_month == 12L, large_loss)
prior_reported <- c(9547, 19963, 30518, 41390, 52611)
prior_open <- c(3752, 5399, 6199, 6756, 7150)
prior_unreported <- c(463, 502, 498, 499, 536)
prior_incurred <- c(117510013, 305431876, 467842584, 659398983, 864143517)
prior_index <- year_end$valuation_year - FIRST_YEAR + 1L
diagnostics <- bind_rows(
  tibble(check = c("Claim transaction rows", "Complete runoff paid loss", "Last simulated settlement date",
                   "Reserve practice change date", "Incurred increases after first notice",
                   "Incurred decreases after first notice"),
         expected = c("Prior run: 229766", "Prior run: 890541245 (rounded)",
                      "Prior run: 2037-12-05", "January 1 of Year 2", "Descriptive", "Descriptive"),
         actual = c(sprintf("%.0f", nrow(claim_transactions)),
                    sprintf("%.2f", sum(claim_check$final_paid) / 100),
                    format(max(settlement_date)), format(RESERVE_CHANGE_DATE),
                    sprintf("%.0f", movement_summary$incurred_increases),
                    sprintf("%.0f", movement_summary$incurred_decreases)),
         purpose = "Compare overall runoff and reserve movement against the original simulation"),
  fnol_reserve_summary |>
    transmute(check = paste("FNOL reserve to ultimate, report year", report_year),
              expected = "Descriptive", actual = sprintf("%.2f%%", 100 * aggregate_reserve_to_ultimate),
              purpose = "Review change in initial reserve adequacy across reporting calendar years"),
  fnol_reserve_summary |>
    transmute(check = paste("Median absolute FNOL reserve error, report year", report_year),
              expected = "Descriptive", actual = sprintf("%.2f", median_absolute_error),
              purpose = "Initial estimates should differ materially from realized individual losses"),
  fnol_reserve_by_type |>
    filter(report_year <= LAST_YEAR) |>
    transmute(check = paste("FNOL reserve-ultimate correlation:", loss_group, report_year),
              expected = "Descriptive", actual = sprintf("%.4f", reserve_ultimate_correlation),
              purpose = "Review individual reserve predictiveness within broad claim groups"),
  reporting_and_settlement_summary |>
    transmute(check = paste("Median reporting delay, days:", claim_type),
              expected = "Descriptive", actual = sprintf("%.0f", report_lag_median),
              purpose = "Compare reporting lag by claim type"),
  reporting_and_settlement_summary |>
    transmute(check = paste("Median settlement delay, days:", claim_type),
              expected = "Descriptive", actual = sprintf("%.0f", settlement_lag_median),
              purpose = "Injury claims should generally resolve more slowly than PD claims"),
  annual |>
    transmute(check = paste("12-month incurred to ultimate, Year", policy_year),
              expected = paste("Prior run:", c("77.0%", "98.2%", "93.6%", "94.9%", "95.4%")[policy_year]),
              actual = sprintf("%.2f%%", 100 * incurred_to_ultimate),
              purpose = "Review the reserve regime change and immature claim development"),
  annual |>
    transmute(check = paste("12-month closure rate, Year", policy_year),
              expected = paste("Prior run:", c("57.9%", "56.6%", "56.9%", "57.0%", "57.3%")[policy_year]),
              actual = sprintf("%.2f%%", 100 * closed_pct_of_all_claims),
              purpose = "Review closure at first calendar-year evaluation"),
  large_12 |>
    transmute(check = paste("12-month large-claim closure rate, Year", policy_year),
              expected = "Descriptive", actual = sprintf("%.2f%%", 100 * closed_pct),
              purpose = "Large claims should generally develop over longer periods"),
  calendar_reserve_summary |>
    transmute(check = paste("Open case reserve to true unpaid, year-end", valuation_year),
              expected = "Descriptive", actual = sprintf("%.2f%%", 100 * reserve_to_true_unpaid),
              purpose = "Review reserve adequacy on reported open claims only"),
  tibble(check = paste("Reported claims at year-end", year_end$valuation_year),
         expected = paste("Prior run:", prior_reported[prior_index]),
         actual = sprintf("%.0f", year_end$reported_claims),
         purpose = "Review claim reporting completeness at each evaluation"),
  tibble(check = paste("Open claims at year-end", year_end$valuation_year),
         expected = paste("Prior run:", prior_open[prior_index]),
         actual = sprintf("%.0f", year_end$open_claims),
         purpose = "Review unresolved claims at each evaluation"),
  tibble(check = paste("Unreported claims at year-end", year_end$valuation_year),
         expected = paste("Prior run:", prior_unreported[prior_index]),
         actual = sprintf("%.0f", year_end$unreported_claims),
         purpose = "Review latent IBNR claim counts at each evaluation"),
  tibble(check = paste("Total incurred at year-end", year_end$valuation_year),
         expected = paste("Prior run (rounded):", sprintf("%.0f", prior_incurred[prior_index])),
         actual = sprintf("%.2f", year_end$reported_incurred_loss),
         purpose = "Review the accumulated loss development at each evaluation"),
  valuation_diagnostics
) |>
  mutate(step = "15_simulate_claim_transactions", status = "INFO") |>
  select(step, check, expected, actual, status, purpose)

checks <- bind_rows(checks, as_of_checks, review_checks, diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "15_simulate_claim_transactions"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "15_simulate_claim_transactions.R", "FAIL", "Review validation.csv.")
  stop("Claim transaction validation failed. Review ", validation_file)
}

# 8. Save the full private runoff, without changing the ultimate claim file.
saveRDS(claims_reported, header_output)
saveRDS(claim_transactions, transaction_output)
saveRDS(claim_development_truth, truth_output)
record_step(run, "15_simulate_claim_transactions.R", "PASS",
            if (any(checks$status == "WARN")) "Review warnings in validation.csv." else "")
message("Claim headers saved: ", header_output)
message("Claim transactions saved: ", transaction_output)
message("Private development truth saved: ", truth_output)
message("Validation: ", validation_file)
