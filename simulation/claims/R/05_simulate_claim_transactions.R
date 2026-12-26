# =============================================================================
# 05_simulate_claim_transactions.R
# INSTRUCTOR ONLY -- generate the full reporting, payment and reserve history
# for existing claims. Ultimate liability losses are NEVER resimulated.
#
# Amounts in the transaction table are signed movements, NOT balances:
#   paid to date = sum(paid_loss_change)
#   outstanding case reserve = sum(case_reserve_change)
#   incurred to date = paid to date + outstanding case reserve
#
# IMPORTANT: the full runoff and all truth/diagnostic files are private.
# At each student valuation, supply only claims reported by that date and
# transactions posted on or before that date. Never disclose ultimate losses,
# future transactions, eventual settlement dates, or the instructor diagnostics.
# =============================================================================

library(dplyr)
library(tidyr)
library(here)

set.seed(1205)

# =============================================================================
# 1. Configuration and existing ultimate claims
# =============================================================================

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

claims_dir <- here("simulation", "claims", "data", "output")
diagnostic_dir <- here("simulation", "claims", "diagnostics", "tables")
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)

claims <- readRDS(file.path(claims_dir, "claims_ultimate.rds")) |>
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

# =============================================================================
# 2. Historical severity benchmarks and reserving practice
# =============================================================================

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

# =============================================================================
# 3. Reporting delays, initial reserves and closure dates
# =============================================================================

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

# =============================================================================
# 4. Generate event-level paid and case reserve transactions
# =============================================================================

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

cat("\nGenerating reporting, payments and reserve movements for",
    format(n_claims, big.mark = ","), "claims ...\n")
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

# =============================================================================
# 5. Full-runoff validation
# =============================================================================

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

stopifnot(!anyNA(claim_transactions),
          !anyDuplicated(claim_transactions$transaction_id),
          !anyDuplicated(claim_transactions[c("claim_id", "transaction_sequence")]),
          !anyDuplicated(claim_transactions[c("claim_id", "transaction_date")]),
          all(claim_transactions$paid_loss_change >= 0),
          all(balance_check$outstanding_reserve_cents >= 0),
          all(balance_check$outstanding_reserve_cents[balance_check$claim_status == "open"] > 0),
          all(balance_check$cumulative_paid_cents >= 0),
          all(balance_check$cumulative_incurred_cents >= 0),
          setequal(claim_transactions$claim_id, claims$claim_id),
          nrow(claims_reported) == n_claims)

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

stopifnot(nrow(claim_check) == n_claims, !anyNA(claim_check),
          all(claim_check$first_date == claim_check$report_date),
          all(claim_check$last_date == claim_check$settlement_date),
          all(claim_check$strictly_ordered),
          all(claim_check$notice_events == 1L),
          all(claim_check$closed_events == 1L),
          all(claim_check$initial_paid == 0),
          all(claim_check$initial_reserve == round(claim_check$initial_case_reserve * 100)),
          all(claim_check$final_status == "closed"),
          all(claim_check$final_reserve == 0),
          all(claim_check$final_paid == round(claim_check$ultimate_incurred_loss * 100)),
          all(claim_check$final_incurred == round(claim_check$ultimate_incurred_loss * 100)))

# =============================================================================
# 6. Instructor diagnostic exhibits: FNOL, reporting and incurred development
# =============================================================================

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

  stopifnot(all(as_of$reported == (as_of$report_date <= valuation_date)),
            all(as_of$closed == (as_of$settlement_date <= valuation_date)),
            all(as_of$incurred[!as_of$reported] == 0),
            all(abs(as_of$incurred[as_of$closed] -
                      as_of$ultimate_incurred_loss[as_of$closed]) < 1e-6),
            all(as_of$reserve >= 0))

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
              open = sum(open), unreported = claims - reported,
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

# Instructor cumulative incurred triangle and observed age-to-age factors.
# Missing upper-right cells are NA, not zero. Do not distribute Y5 diagnostics.
incurred_triangle <- development_summary |>
  select(policy_year, development_month, reported_incurred_loss) |>
  mutate(development_month = paste0("age_", development_month)) |>
  pivot_wider(names_from = development_month, values_from = reported_incurred_loss) |>
  arrange(policy_year)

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

# =============================================================================
# 7. Report diagnostics and save
# =============================================================================

cat("\n============================================================\n")
cat("CLAIM REPORTING AND DEVELOPMENT VALIDATION\n")
cat("============================================================\n")
cat("Claims preserved:", format(n_claims, big.mark = ","), "\n")
cat("Transaction rows:", format(nrow(claim_transactions), big.mark = ","), "\n")
cat("Reserving practice change date:", format(RESERVE_CHANGE_DATE), "\n")
cat("FNOL factors before / after change:", PRE_CHANGE_RESERVE_FACTOR, "/", POST_CHANGE_RESERVE_FACTOR, "\n")
cat("Duplicate transaction IDs: 0\n")
cat("Transactions before claim report date: 0\n")
cat("Negative outstanding reserve balances: 0\n")
cat("Claims not reconciled to ultimate at final closure: 0\n")
cat("Total ultimate paid after full runoff:", format(sum(claim_check$final_paid) / 100,
                                                       big.mark = ",", scientific = FALSE), "\n")
cat("Last simulated settlement date:", format(max(settlement_date)), "\n")
cat("============================================================\n")

cat("\nInitial reserve adequacy by REPORT calendar year:\n")
print(fnol_reserve_summary, width = Inf)
cat("\nInitial reserve correlation within broad claim groups:\n")
print(filter(fnol_reserve_by_type, report_year <= LAST_YEAR), width = Inf)
cat("\nReporting and settlement timing by claim type:\n")
print(reporting_and_settlement_summary, width = Inf)
cat("\nSubsequent incurred and reserve movements:\n")
print(movement_summary, width = Inf)

cat("\n12-month development by policy year:\n")
print(development_summary |>
        filter(development_month == 12L) |>
        select(policy_year, reported_pct, closed_pct_of_all_claims,
               paid_loss, outstanding_case_reserve, reported_incurred_loss,
               true_ultimate_loss, incurred_to_ultimate, open_incurred_to_ultimate,
               pct_open_under_reserved, pct_open_over_reserved),
      width = Inf)
cat("\nCalendar-year adequacy of case reserves on open reported claims:\n")
print(calendar_reserve_summary, width = Inf)
cat("\nCumulative incurred development triangle (instructor only):\n")
print(incurred_triangle, width = Inf)
cat("\nClosure rates at final simulated calendar year-end, by loss size:\n")
print(closure_summary |>
        filter(valuation_year == LAST_YEAR) |>
        select(policy_year, development_month, large_loss, claims, reported,
               closed, open, unreported, closed_pct, incurred_to_ultimate),
      width = Inf)

# Diagnostic thresholds are warnings, rather than forced adjustments to losses.
early_adequacy <- fnol_reserve_summary$aggregate_reserve_to_ultimate[
  fnol_reserve_summary$report_year == FIRST_YEAR]
later_adequacy <- fnol_reserve_summary$aggregate_reserve_to_ultimate[
  fnol_reserve_summary$report_year == RESERVE_CHANGE_YEAR]
if (length(early_adequacy) != 1L || length(later_adequacy) != 1L ||
    early_adequacy >= 1 || later_adequacy <= 1) {
  warning("Review FNOL reserve factors: the realized Year 1/Year 2 aggregate ",
          "reserve-to-ultimate ratios did not cross 1 as intended.")
}
latest <- development_summary |>
  filter(calendar_year == LAST_YEAR, valuation_year == LAST_YEAR)
if (nrow(latest) != 1L || latest$closed_pct_of_all_claims > 0.85) {
  warning("Review settlement timing: latest accident-year closure rate is high.")
}

saveRDS(claims_reported, file.path(claims_dir, "claims_reported.rds"))
saveRDS(claim_transactions, file.path(claims_dir, "claim_transactions.rds"))
saveRDS(claim_development_truth, file.path(claims_dir, "claim_development_truth.rds"))

diagnostics <- list(
  historical_severity_benchmarks = severity_benchmarks,
  fnol_reserve_summary = fnol_reserve_summary,
  fnol_reserve_by_type = fnol_reserve_by_type,
  reporting_and_settlement_summary = reporting_and_settlement_summary,
  claim_development_summary = development_summary,
  calendar_reserve_summary = calendar_reserve_summary,
  incurred_loss_development_triangle = incurred_triangle,
  closure_by_loss_size = closure_summary,
  claim_transaction_movement_summary = movement_summary
)
for (nm in names(diagnostics)) {
  readr::write_csv(diagnostics[[nm]], file.path(diagnostic_dir, paste0(nm, ".csv")))
}

cat("\nSaved (instructor only; filter as of the relevant valuation before use):\n",
    file.path(claims_dir, "claims_reported.rds"), "\n",
    file.path(claims_dir, "claim_transactions.rds"), "\n",
    file.path(claims_dir, "claim_development_truth.rds"), "\n",
    paste(file.path(diagnostic_dir, paste0(names(diagnostics), ".csv")),
          collapse = "\n "), "\n")
