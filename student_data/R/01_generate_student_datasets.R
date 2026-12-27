# =============================================================================
# 01_generate_student_datasets.R
# INSTRUCTOR ONLY -- run after final population and claims validation.
#
# From the project root:
#   Rscript.exe student_data/R/01_generate_student_datasets.R group_01 42001
#
# Arguments: group ID and a positive integer seed unique to that group.
# No simulated population or claims RDS files are changed. No SQLite work yet.
#
# Student-facing output:
#   student_data/data/output/common/baseline/       Years 1-3 at end of Y3
#   student_data/data/output/groups/<id>/history/  Years 1-4 at end of Y4
#   student_data/data/output/common/year5_features/  ALL Year 5 scoring risks
#
# The history bundle is cumulative, NOT an append-only delta. It includes the
# common baseline terms plus the independent Y4 sample and all newly reported
# claims/development on those baseline terms. Never append the baseline bundle
# to the history bundle. Filter history by report/transaction dates to reconstruct
# the original valuation.
#
# Private output: student_data/data/private/
#   Only the instructor may access the manifests, diagnostics, and Y5 truth.
# Distribute the relevant student bundles, NOT this script or the private folder.
# =============================================================================

library(dplyr)
library(here)

# =============================================================================
# 1. Configuration
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript.exe student_data/R/01_generate_student_datasets.R group_01 42001",
       call. = FALSE)
}
GROUP_ID <- args[1L]
seed_num <- suppressWarnings(as.numeric(args[2L]))
if (!grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", GROUP_ID) ||
    !is.finite(seed_num) || seed_num != floor(seed_num) ||
    seed_num < 1 || seed_num > .Machine$integer.max) {
  stop("Use a group ID containing letters/numbers/_/- and a positive integer seed.",
       call. = FALSE)
}
GROUP_SEED <- as.integer(seed_num)

BASELINE_SAMPLE_RATE <- 0.70
YEAR4_SAMPLE_RATE <- 0.70
BASELINE_SEED <- 1301L
DATA_QUALITY_SEED <- 1302L
CREDIT_MISSING_RATE <- 0.08
MILEAGE_MISSING_RATE <- 0.05
MILEAGE_SWAP_RATE <- 0.08
VALUE_MISSING_RATE <- 0.03
MARITAL_MISSING_RATE <- 0.02

population_dir <- here("simulation", "population", "data", "output")
claims_dir <- here("simulation", "claims", "data", "output")
output_dir <- here("student_data", "data", "output")
private_dir <- here("student_data", "data", "private")
baseline_dir <- file.path(output_dir, "common", "baseline")
year5_dir <- file.path(output_dir, "common", "year5_features")
history_dir <- file.path(output_dir, "groups", GROUP_ID, "history")
group_private_dir <- file.path(private_dir, "groups", GROUP_ID)

policy_key <- "policy_id"
vehicle_key <- c("policy_id", "vehicle_id")
driver_key <- c("policy_id", "driver_id")
history_key <- c("policy_id", "driver_id", "event_id")
BASELINE_YEARS <- 1:3
UPDATE_YEAR <- 4L
EVALUATION_YEAR <- 5L

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(paste("FAILED:", message), call. = FALSE)
}
read_source <- function(directory, file, columns) {
  path <- file.path(directory, paste0(file, ".rds"))
  if (!file.exists(path)) stop("Missing input: ", path, call. = FALSE)
  data <- readRDS(path)
  absent <- setdiff(columns, names(data))
  if (length(absent)) stop(file, " missing columns: ",
                           paste(absent, collapse = ", "), call. = FALSE)
  select(data, all_of(columns))
}
unique_key <- function(data, key) {
  !anyNA(data[key]) && !anyDuplicated(data[key])
}
no_orphans <- function(child, parent, key) {
  nrow(anti_join(child |> select(all_of(key)) |> distinct(),
                 parent |> select(all_of(key)) |> distinct(), by = key)) == 0L
}
same_rows <- function(a, b) {
  identical(names(a), names(b)) &&
    nrow(a) == nrow(b) && dplyr::setequal(a, b)
}
end_of_year <- function(year) as.Date(sprintf("%04d-12-31", year))

# =============================================================================
# 2. Read explicit whitelists; exclude non-auto households/terms
# =============================================================================

# policy_id links the relational tables. Do NOT expose census tract, household
# demographics, latent traits, original combined limits or generation metadata.
# The only geographic feature is the vehicle-level ZCTA (zip_code).
policy_term_fields <- c("policy_id", "account_id", "policy_year",
                        "effective_date", "expiration_date")
policy_rating_fields <- c("credit_score", "payment_plan", "autopay_ind",
                          "multi_policy_ind", "bi_limit_per_person",
                          "bi_limit_per_accident", "pd_limit")
vehicle_rating_fields <- c("vehicle_id", "policy_id", "vehicle_age",
                           "vehicle_value", "body_type", "annual_mileage",
                           "vehicle_use", "performance_class", "safety_class",
                           "zip_code", "full_coverage_ind")
exposure_fields <- c("coverage_effective_date", "coverage_expiration_date",
                      "earned_exposure")
driver_fields <- c("driver_id", "policy_id", "driver_age", "marital_status")
history_fields <- c("driver_id", "policy_id", "event_id", "event_type", "event_date")
claim_fields <- c("claim_id", "vehicle_id", "policy_id", "accident_date", "report_date")
transaction_fields <- c("transaction_id", "claim_id", "transaction_date",
                        "transaction_sequence", "transaction_type",
                        "paid_loss_change", "case_reserve_change", "claim_status")

accounts <- read_source(population_dir, "accounts", "account_id")
policy_terms <- read_source(population_dir, "policy_terms", policy_term_fields)
policy_characteristics <- read_source(population_dir, "policy_characteristics",
  c("policy_id", "credit_score", "payment_plan", "autopay_ind", "multi_policy_ind"))
limits <- read_source(claims_dir, "policy_split_limits",
  c("policy_id", "bi_limit_per_person", "bi_limit_per_accident", "pd_limit"))
vehicles <- read_source(population_dir, "vehicles",
  setdiff(vehicle_rating_fields, "full_coverage_ind"))
vehicle_coverage <- read_source(population_dir, "vehicle_coverage",
  c(vehicle_key, "full_coverage_ind"))
exposure <- read_source(claims_dir, "vehicles_with_exposure",
  c(vehicle_key, exposure_fields))
drivers <- read_source(population_dir, "drivers", driver_fields)
driver_history <- read_source(population_dir, "driver_accidents_violations_history",
  history_fields)
reported_claims <- read_source(claims_dir, "claims_reported", claim_fields)
transactions <- read_source(claims_dir, "claim_transactions", transaction_fields)

check(unique_key(accounts, "account_id") && unique_key(policy_terms, policy_key) &&
        unique_key(policy_characteristics, policy_key) && unique_key(limits, policy_key) &&
        unique_key(vehicles, vehicle_key) && unique_key(vehicle_coverage, vehicle_key) &&
        unique_key(exposure, vehicle_key) && unique_key(drivers, driver_key) &&
        unique_key(driver_history, history_key) && unique_key(reported_claims, "claim_id") &&
        unique_key(transactions, "transaction_id"),
      "Source primary keys are nonmissing and unique")
check(no_orphans(policy_terms, accounts, "account_id") &&
        no_orphans(vehicles, policy_terms, policy_key) &&
        no_orphans(vehicles, vehicle_coverage, vehicle_key) &&
        no_orphans(vehicles, exposure, vehicle_key) &&
        no_orphans(vehicles, drivers, policy_key) &&
        no_orphans(driver_history, drivers, driver_key) &&
        no_orphans(reported_claims, vehicles, vehicle_key) &&
        no_orphans(transactions, reported_claims, "claim_id"),
      "Source relationships reconcile")

# The market simulation includes households without vehicles. Such households
# are not insured auto terms and are excluded from the sampling frame. Retain
# the entire driver roster and every vehicle of each selected auto policy term.
eligible_policy_ids <- distinct(vehicles, policy_id)
policies <- policy_terms |>
  semi_join(eligible_policy_ids, by = policy_key) |>
  left_join(policy_characteristics, by = policy_key, relationship = "one-to-one") |>
  left_join(limits, by = policy_key, relationship = "one-to-one") |>
  select(all_of(c(policy_term_fields, policy_rating_fields))) |>
  arrange(policy_year, account_id, policy_id)

vehicles <- vehicles |>
  left_join(vehicle_coverage, by = vehicle_key, relationship = "one-to-one") |>
  mutate(zip_code = as.character(zip_code)) |>
  select(all_of(vehicle_rating_fields)) |>
  arrange(policy_id, vehicle_id)

drivers <- drivers |>
  semi_join(eligible_policy_ids, by = policy_key) |>
  select(all_of(driver_fields)) |>
  arrange(policy_id, driver_id)

driver_history <- driver_history |>
  semi_join(drivers, by = driver_key) |>
  select(all_of(history_fields)) |>
  arrange(policy_id, driver_id, event_date, event_id)

check(!anyNA(policies) && !anyNA(vehicles) && !anyNA(drivers) &&
        !anyNA(exposure) && !anyNA(driver_history) &&
        !anyNA(reported_claims) && !anyNA(transactions),
      "Source tables are complete before student data quality changes")
check(all(grepl("^[0-9]{5}$", vehicles$zip_code)) &&
        all(policies$bi_limit_per_person > 0 &
            policies$bi_limit_per_accident >= policies$bi_limit_per_person &
            policies$pd_limit > 0),
      "ZCTA format and liability limits are valid")
check(all(exposure$earned_exposure > 0 & exposure$earned_exposure <= 1),
      "Final historical exposure is positive and at most one")

calendar <- policies |>
  distinct(policy_year, effective_date, expiration_date) |>
  arrange(policy_year)
check(nrow(calendar) == 5L && all(calendar$policy_year == 1:5) &&
        all(format(calendar$effective_date, "%m-%d") == "01-01") &&
        all(format(calendar$expiration_date, "%m-%d") == "12-31") &&
        all(format(calendar$effective_date, "%Y") ==
              format(calendar$expiration_date, "%Y")),
      "Five annual policy years have consistent scheduled term dates")
BASELINE_CUTOFF <- calendar$expiration_date[calendar$policy_year == 3L]
HISTORY_CUTOFF <- calendar$expiration_date[calendar$policy_year == 4L]
EVALUATION_START <- calendar$effective_date[calendar$policy_year == 5L]

# Add private temporary policy-year columns for stratified data-quality changes;
# these columns are not passed through the final vehicle or driver whitelist.
years <- policies |> select(policy_id, policy_year)
vehicles <- left_join(vehicles, years, by = policy_key, relationship = "many-to-one")
drivers <- left_join(drivers, years, by = policy_key, relationship = "many-to-one")
rm(policy_terms, policy_characteristics, limits, vehicle_coverage, eligible_policy_ids)

# =============================================================================
# 3. Generate student-only imperfections ONCE across the eligible population
# =============================================================================

# Work only on the whitelisted copies. Select masks within each year. Mild
# differences in missingness probabilities are based on other observed rating
# characteristics -- NEVER claims, ultimate losses or realized exposure.
# Fixed ordering and a separate seed ensure that a record appears with the
# same values in every group, including the common evaluation set.
# Input tables remain untouched; no missingness or swap indicator is exported.

set.seed(DATA_QUALITY_SEED)
data_quality_log <- list()
append_quality <- function(year, variable, records, missing, swapped = 0L,
                           changed_by_swap = 0L) {
  data_quality_log[[length(data_quality_log) + 1L]] <<- tibble(
    policy_year = year, variable = variable, records = records,
    missing = missing, missing_rate = missing / records,
    selected_for_swap = swapped, changed_by_swap = changed_by_swap
  )
}
sample_rows <- function(rows, rate, weights = NULL) {
  n_select <- as.integer(round(length(rows) * rate))
  if (n_select < 1L) return(integer())
  rows[sample.int(length(rows), size = n_select,
                  replace = FALSE, prob = weights)]
}

for (yr in 1:5) {
  p_rows <- which(policies$policy_year == yr)
  # Modestly more missing bureau scores on monthly/non-autopay business.
  credit_weights <- 1 + 0.45 * (policies$payment_plan[p_rows] == "monthly") +
    0.35 * (policies$autopay_ind[p_rows] == 0)
  credit_missing <- sample_rows(p_rows, CREDIT_MISSING_RATE, credit_weights)
  policies$credit_score[credit_missing] <- NA
  append_quality(yr, "credit_score", length(p_rows), length(credit_missing))

  v_rows <- which(vehicles$policy_year == yr)
  # A random cyclic permutation ensures no selected row receives its own
  # mileage from the original row, while preserving the year-level distribution
  # before masking. Coincidentally equal mileage values remain possible.
  swap_rows <- sample_rows(v_rows, MILEAGE_SWAP_RATE)
  changed <- 0L
  if (length(swap_rows) > 1L) {
    original <- vehicles$annual_mileage[swap_rows]
    vehicles$annual_mileage[swap_rows] <- c(original[-1L], original[1L])
    changed <- sum(original != vehicles$annual_mileage[swap_rows])
  }
  # Mileage is harder to obtain for some vehicle uses. Masks are independent
  # of losses. The 5% missing rate applies after the 8% swap process.
  mileage_weights <- 1 + 0.40 * (vehicles$vehicle_use[v_rows] == "pleasure")
  mileage_missing <- sample_rows(v_rows, MILEAGE_MISSING_RATE, mileage_weights)
  vehicles$annual_mileage[mileage_missing] <- NA
  append_quality(yr, "annual_mileage", length(v_rows), length(mileage_missing),
                 length(swap_rows), changed)

  # Older vehicle values are somewhat more likely to be unavailable.
  value_weights <- 1 + 0.6 * (vehicles$vehicle_age[v_rows] >= 15)
  value_missing <- sample_rows(v_rows, VALUE_MISSING_RATE, value_weights)
  vehicles$vehicle_value[value_missing] <- NA
  append_quality(yr, "vehicle_value", length(v_rows), length(value_missing))

  d_rows <- which(drivers$policy_year == yr)
  marital_weights <- 1 + 0.4 * (drivers$driver_age[d_rows] < 25)
  marital_missing <- sample_rows(d_rows, MARITAL_MISSING_RATE, marital_weights)
  drivers$marital_status[marital_missing] <- NA
  append_quality(yr, "marital_status", length(d_rows), length(marital_missing))
}

data_quality_summary <- bind_rows(data_quality_log)
# Verify that NA values were introduced ONLY in selected rating fields.
check(!anyNA(select(policies, -credit_score)) &&
        !anyNA(select(vehicles, -annual_mileage, -vehicle_value)) &&
        !anyNA(select(drivers, -marital_status)),
      "Only approved student-facing variables contain missing values")
check(all(vehicles$annual_mileage[!is.na(vehicles$annual_mileage)] > 0) &&
        all(vehicles$vehicle_value[!is.na(vehicles$vehicle_value)] > 0),
      "Observed mileage and vehicle values remain positive")

# =============================================================================
# 4. Sample accounts -- fixed baseline, group-specific update, whole Y5 market
# =============================================================================

# Sample distinct eligible account IDs once across Years 1-3. Keep all of
# their eligible historical auto terms. Do not sample vehicles or drivers
# independently. Year 4 is a fresh independent sample, NOT a retention rule.
# Rounding only affects the final account; annual vehicle shares need not
# equal exactly 70% because accounts contain different numbers of vehicles.

baseline_pool <- sort(unique(policies$account_id[policies$policy_year %in% BASELINE_YEARS]))
year4_pool <- sort(unique(policies$account_id[policies$policy_year == UPDATE_YEAR]))
year5_pool <- sort(unique(policies$account_id[policies$policy_year == EVALUATION_YEAR]))

set.seed(BASELINE_SEED)
baseline_accounts <- sort(baseline_pool[sample.int(length(baseline_pool),
  size = round(BASELINE_SAMPLE_RATE * length(baseline_pool)), replace = FALSE)])

set.seed(GROUP_SEED)
year4_accounts <- sort(year4_pool[sample.int(length(year4_pool),
  size = round(YEAR4_SAMPLE_RATE * length(year4_pool)), replace = FALSE)])

baseline_policies <- policies |>
  filter(policy_year %in% BASELINE_YEARS, account_id %in% baseline_accounts)
year4_policies <- policies |>
  filter(policy_year == UPDATE_YEAR, account_id %in% year4_accounts)
historical_policies <- bind_rows(baseline_policies, year4_policies) |>
  arrange(policy_year, account_id, policy_id)
year5_policies <- policies |> filter(policy_year == EVALUATION_YEAR)

check(length(baseline_accounts) == round(BASELINE_SAMPLE_RATE * length(baseline_pool)) &&
        length(year4_accounts) == round(YEAR4_SAMPLE_RATE * length(year4_pool)) &&
        setequal(baseline_policies$account_id, baseline_accounts) &&
        setequal(year4_policies$account_id, year4_accounts) &&
        setequal(year5_policies$account_id, year5_pool),
      "Fixed baseline and group Y4 samples contain the intended account counts")

# =============================================================================
# 5. Construct the three relational data bundles
# =============================================================================

# Historical claims are joined by the actual selected vehicle-policy terms.
# When a baseline account is not selected in Year 4, its older claims still
# develop. Late-reported baseline claims enter the updated header as soon as
# their reports occur, but never before.
make_bundle <- function(selected_policies, valuation_date = NULL) {
  is_historical <- !is.null(valuation_date)
  selected_vehicles <- vehicles |>
    semi_join(selected_policies, by = policy_key) |>
    select(all_of(vehicle_rating_fields)) |>
    arrange(policy_id, vehicle_id)
  selected_drivers <- drivers |>
    semi_join(selected_policies, by = policy_key) |>
    select(all_of(driver_fields)) |>
    arrange(policy_id, driver_id)
  selected_history <- driver_history |>
    semi_join(selected_drivers, by = driver_key) |>
    select(all_of(history_fields))

  if (is_historical) {
    # All selected historical policy terms have finished by valuation.
    check(all(selected_policies$expiration_date <= valuation_date),
          "Historical exposure can only be supplied for completed terms")
    selected_vehicles <- selected_vehicles |>
      left_join(exposure, by = vehicle_key, relationship = "one-to-one") |>
      select(all_of(c(vehicle_rating_fields, exposure_fields)))
  }

  # Every field is an explicit student whitelist. The evaluation bundle has
  # no historical claim headers or transactions and no earned exposure field.
  bundle <- list(
    accounts = accounts |>
      semi_join(selected_policies, by = "account_id") |>
      select(account_id) |> arrange(account_id),
    policy_terms = selected_policies |>
      select(all_of(c(policy_term_fields, policy_rating_fields))) |>
      arrange(policy_year, account_id, policy_id),
    vehicles = selected_vehicles,
    drivers = selected_drivers,
    driver_history = selected_history
  )

  if (is_historical) {
    bundle$claims <- reported_claims |>
      semi_join(selected_vehicles, by = vehicle_key) |>
      filter(report_date <= valuation_date) |>
      select(all_of(claim_fields)) |>
      arrange(claim_id)
    bundle$claim_transactions <- transactions |>
      semi_join(bundle$claims, by = "claim_id") |>
      filter(transaction_date <= valuation_date) |>
      select(all_of(transaction_fields)) |>
      arrange(claim_id, transaction_sequence)
  }
  bundle
}

baseline <- make_bundle(baseline_policies, BASELINE_CUTOFF)
history <- make_bundle(historical_policies, HISTORY_CUTOFF)
year5 <- make_bundle(year5_policies)

# =============================================================================
# 6. Keep actual Year 5 outcomes in a completely separate private file
# =============================================================================

# The common scoring grain is vehicle-policy-term. Year 5 has one term per
# vehicle_id, so students may submit vehicle_id as the required scoring ID.
# The private table retains both keys and actual exposure, never rated features.
# Evaluation may use exposure-weighted metrics and realized aggregate premiums.
ultimate <- read_source(claims_dir, "claims_ultimate",
  c(vehicle_key, "claim_id", "ultimate_incurred_loss"))
year5_loss <- ultimate |>
  semi_join(year5$vehicles, by = vehicle_key) |>
  group_by(across(all_of(vehicle_key))) |>
  summarise(claim_count = n(),
            ultimate_loss = sum(round(ultimate_incurred_loss * 100)) / 100,
            .groups = "drop")
evaluation_truth <- year5$vehicles |>
  select(all_of(vehicle_key)) |>
  left_join(year5$policy_terms |> select(policy_id, account_id, policy_year),
            by = policy_key, relationship = "many-to-one") |>
  left_join(exposure |> select(all_of(vehicle_key), earned_exposure),
            by = vehicle_key, relationship = "one-to-one") |>
  left_join(year5_loss, by = vehicle_key, relationship = "one-to-one") |>
  mutate(claim_count = coalesce(claim_count, 0L),
         ultimate_loss = coalesce(ultimate_loss, 0),
         ultimate_pure_premium = ultimate_loss / earned_exposure) |>
  select(vehicle_id, policy_id, account_id, policy_year, earned_exposure,
         claim_count, ultimate_loss, ultimate_pure_premium) |>
  arrange(vehicle_id, policy_id)

check(unique_key(evaluation_truth, "vehicle_id") &&
        nrow(evaluation_truth) == nrow(year5$vehicles) &&
        no_orphans(year5$vehicles, evaluation_truth, vehicle_key) &&
        no_orphans(evaluation_truth, year5$vehicles, vehicle_key) &&
        sum(evaluation_truth$claim_count) == sum(year5_loss$claim_count) &&
        all(is.finite(evaluation_truth$ultimate_pure_premium)),
      "Every common scoring vehicle has exactly one private outcome record")

# =============================================================================
# 7. Validate all student-facing tables and the common baseline
# =============================================================================

validate_bundle <- function(bundle, label, valuation_date = NULL) {
  is_historical <- !is.null(valuation_date)
  required <- list(
    accounts = "account_id",
    policy_terms = c(policy_term_fields, policy_rating_fields),
    vehicles = c(vehicle_rating_fields, if (is_historical) exposure_fields),
    drivers = driver_fields,
    driver_history = history_fields
  )
  if (is_historical) {
    required$claims <- claim_fields
    required$claim_transactions <- transaction_fields
  }
  check(identical(names(bundle), names(required)) &&
          all(vapply(names(required), function(nm) {
            identical(names(bundle[[nm]]), required[[nm]])
          }, logical(1L))),
        paste(label, "has exactly the approved student-facing fields"))
  check(unique_key(bundle$accounts, "account_id") &&
          unique_key(bundle$policy_terms, policy_key) &&
          unique_key(bundle$vehicles, vehicle_key) &&
          unique_key(bundle$drivers, driver_key) &&
          unique_key(bundle$driver_history, history_key),
        paste(label, "has unique keys"))
  check(no_orphans(bundle$policy_terms, bundle$accounts, "account_id") &&
          no_orphans(bundle$vehicles, bundle$policy_terms, policy_key) &&
          no_orphans(bundle$drivers, bundle$policy_terms, policy_key) &&
          no_orphans(bundle$policy_terms, bundle$vehicles, policy_key) &&
          no_orphans(bundle$policy_terms, bundle$drivers, policy_key) &&
          no_orphans(bundle$driver_history, bundle$drivers, driver_key),
        paste(label, "has complete account/policy/vehicle/driver relationships"))

  event_dates <- bundle$driver_history |>
    left_join(bundle$policy_terms |> select(policy_id, effective_date),
              by = policy_key, relationship = "many-to-one") |>
    mutate(lookback_start = as.Date(sprintf("%04d-01-01",
             as.integer(format(effective_date, "%Y")) - 3L)))
  check(!anyNA(event_dates) &&
          all(event_dates$event_date >= event_dates$lookback_start) &&
          all(event_dates$event_date < event_dates$effective_date),
        paste(label, "driver histories contain only prior three-year events"))

  if (is_historical) {
    check(unique_key(bundle$claims, "claim_id") &&
            unique_key(bundle$claim_transactions, "transaction_id") &&
            unique_key(bundle$claim_transactions, c("claim_id", "transaction_sequence")) &&
            no_orphans(bundle$claims, bundle$vehicles, vehicle_key) &&
            no_orphans(bundle$claim_transactions, bundle$claims, "claim_id") &&
            setequal(bundle$claims$claim_id, bundle$claim_transactions$claim_id) &&
            all(bundle$claims$report_date <= valuation_date) &&
            all(bundle$claim_transactions$transaction_date <= valuation_date),
          paste(label, "claims and transactions reconcile through the valuation cutoff"))
    claim_dates <- bundle$claims |>
      left_join(bundle$vehicles |> select(all_of(vehicle_key),
                                          coverage_effective_date, coverage_expiration_date),
                by = vehicle_key, relationship = "many-to-one")
    check(!anyNA(claim_dates) &&
            all(claim_dates$accident_date >= claim_dates$coverage_effective_date) &&
            all(claim_dates$accident_date <= claim_dates$coverage_expiration_date) &&
            all(claim_dates$report_date >= claim_dates$accident_date),
          paste(label, "occurrence/report dates agree with covered vehicle terms"))
    as_of_balances <- bundle$claim_transactions |>
      group_by(claim_id) |>
      summarise(first_date = first(transaction_date),
                valid_sequence = all(transaction_sequence == row_number()),
                reserve_cents = sum(round(case_reserve_change * 100)),
                paid_cents = sum(round(paid_loss_change * 100)),
                .groups = "drop") |>
      left_join(bundle$claims |> select(claim_id, report_date),
                by = "claim_id", relationship = "one-to-one")
    check(all(as_of_balances$valid_sequence) &&
            all(as_of_balances$first_date == as_of_balances$report_date) &&
            all(as_of_balances$reserve_cents >= 0 & as_of_balances$paid_cents >= 0) &&
            !anyNA(bundle$vehicles[exposure_fields]),
          paste(label, "observed transaction histories and exposure are valid"))
  } else {
    check(all(bundle$policy_terms$policy_year == EVALUATION_YEAR) &&
            all(bundle$policy_terms$effective_date == EVALUATION_START) &&
            unique_key(bundle$vehicles, "vehicle_id") &&
            !any(exposure_fields %in% names(bundle$vehicles)) &&
            !any(c("claims", "claim_transactions") %in% names(bundle)),
          paste(label, "contains no realized coverage or claim information"))
  }
  cat("PASS |", label, "\n")
}

validate_bundle(baseline, "Common baseline", BASELINE_CUTOFF)
validate_bundle(history, paste("Group", GROUP_ID, "historical bundle"), HISTORY_CUTOFF)
validate_bundle(year5, "Common Year 5 scoring features")

# Reconstruct the end-of-Year-3 view FROM the Year-4 student history.
# Every baseline row/feature must survive unchanged. Reconstructing the original
# claim cutoff must also produce the same exact headers and transactions.
baseline_view <- list(
  accounts = history$accounts |> semi_join(baseline$accounts, by = "account_id"),
  policy_terms = history$policy_terms |> filter(policy_year %in% BASELINE_YEARS),
  vehicles = history$vehicles |> semi_join(baseline$policy_terms, by = policy_key),
  drivers = history$drivers |> semi_join(baseline$policy_terms, by = policy_key),
  driver_history = history$driver_history |>
    semi_join(baseline$policy_terms, by = policy_key),
  claims = history$claims |>
    semi_join(baseline$policy_terms, by = policy_key) |>
    filter(report_date <= BASELINE_CUTOFF),
  claim_transactions = history$claim_transactions |>
    semi_join(baseline$claims, by = "claim_id") |>
    filter(transaction_date <= BASELINE_CUTOFF)
)
check(all(vapply(names(baseline), function(nm) {
  same_rows(baseline[[nm]], baseline_view[[nm]])
}, logical(1L))), "Common baseline is exactly reproducible from updated student history")

# Confirm that EVERY eligible additional report and transaction from baseline
# terms after the original valuation is present, regardless of Y4 membership.
expected_late_headers <- reported_claims |>
  semi_join(baseline$vehicles, by = vehicle_key) |>
  filter(report_date > BASELINE_CUTOFF, report_date <= HISTORY_CUTOFF)
actual_late_headers <- history$claims |>
  semi_join(baseline$vehicles, by = vehicle_key) |>
  filter(report_date > BASELINE_CUTOFF, report_date <= HISTORY_CUTOFF)
check(same_rows(expected_late_headers, actual_late_headers),
      "All late-reported baseline claims are included in the update")

baseline_claims_at_update <- reported_claims |>
  semi_join(baseline$vehicles, by = vehicle_key) |>
  filter(report_date <= HISTORY_CUTOFF)
expected_development <- transactions |>
  semi_join(baseline_claims_at_update, by = "claim_id") |>
  filter(transaction_date > BASELINE_CUTOFF, transaction_date <= HISTORY_CUTOFF)
actual_development <- history$claim_transactions |>
  semi_join(baseline_claims_at_update, by = "claim_id") |>
  filter(transaction_date > BASELINE_CUTOFF, transaction_date <= HISTORY_CUTOFF)
check(same_rows(expected_development, actual_development),
      "All new development on baseline claims is included in the update")

# =============================================================================
# 8. Instructor diagnostics and reproducible output
# =============================================================================

summarise_bundle <- function(bundle, label) {
  out <- bundle$policy_terms |>
    group_by(policy_year) |>
    summarise(accounts = n_distinct(account_id), policies = n(), .groups = "drop") |>
    left_join(bundle$vehicles |>
                left_join(bundle$policy_terms |> select(policy_id, policy_year),
                          by = policy_key, relationship = "many-to-one") |>
                count(policy_year, name = "vehicle_terms"), by = "policy_year") |>
    left_join(bundle$drivers |>
                left_join(bundle$policy_terms |> select(policy_id, policy_year),
                          by = policy_key, relationship = "many-to-one") |>
                count(policy_year, name = "driver_terms"), by = "policy_year")
  if ("claims" %in% names(bundle)) {
    out <- out |>
      left_join(bundle$claims |>
                  left_join(bundle$policy_terms |> select(policy_id, policy_year),
                            by = policy_key, relationship = "many-to-one") |>
                  count(policy_year, name = "reported_claims"), by = "policy_year") |>
      mutate(reported_claims = coalesce(reported_claims, 0L))
  }
  mutate(out, dataset = label, .before = 1L)
}
bundle_summary <- bind_rows(summarise_bundle(baseline, "baseline"),
                            summarise_bundle(history, "updated_history"),
                            summarise_bundle(year5, "year5_features"))

# Frozen files must not be silently replaced by a different cohort or source
# version. Existing identical files are accepted on a repeat run. Write each
# new RDS atomically within its destination directory.
write_frozen <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(path)) {
    if (!identical(readRDS(path), object)) {
      stop("Frozen file differs; refusing to overwrite: ", path,
           "\nUse a new group ID/data version or explicitly archive the old files.", call. = FALSE)
    }
    return(invisible(FALSE))
  }
  tmp <- tempfile(pattern = "student_", tmpdir = dirname(path), fileext = ".rds")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  saveRDS(object, tmp)
  if (!file.rename(tmp, path)) stop("Could not install output: ", path, call. = FALSE)
  invisible(TRUE)
}
write_bundle <- function(bundle, directory) {
  for (nm in names(bundle)) write_frozen(bundle[[nm]], file.path(directory, paste0(nm, ".rds")))
}

common_manifest <- list(baseline_seed = BASELINE_SEED,
                        data_quality_seed = DATA_QUALITY_SEED,
                        baseline_fraction = BASELINE_SAMPLE_RATE,
                        baseline_cutoff = BASELINE_CUTOFF,
                        history_cutoff = HISTORY_CUTOFF,
                        evaluation_start = EVALUATION_START,
                        baseline_account_ids = baseline_accounts,
                        quality_parameters = c(credit_missing = CREDIT_MISSING_RATE,
                          mileage_missing = MILEAGE_MISSING_RATE,
                          mileage_swap = MILEAGE_SWAP_RATE,
                          value_missing = VALUE_MISSING_RATE,
                          marital_missing = MARITAL_MISSING_RATE))
group_manifest <- list(group_id = GROUP_ID, year4_seed = GROUP_SEED,
                       year4_fraction = YEAR4_SAMPLE_RATE,
                       year4_account_ids = year4_accounts)

# Do not allow two different groups to accidentally reuse the same Year 4 seed.
# The same group can rerun only with the same seed and cohort.
existing_manifests <- list.files(file.path(private_dir, "groups"),
  pattern = "^sampling_manifest[.]rds$", recursive = TRUE, full.names = TRUE)
for (path in existing_manifests) {
  existing_group <- readRDS(path)
  if (existing_group$group_id != GROUP_ID &&
      identical(as.integer(existing_group$year4_seed), GROUP_SEED)) {
    stop("Year 4 seed already used by group ", existing_group$group_id,
         ". Choose a unique seed.", call. = FALSE)
  }
}
write_frozen(common_manifest, file.path(private_dir, "common_sampling_manifest.rds"))
write_frozen(group_manifest, file.path(group_private_dir, "sampling_manifest.rds"))
write_bundle(baseline, baseline_dir)
write_bundle(history, history_dir)
write_bundle(year5, year5_dir)
write_frozen(evaluation_truth, file.path(private_dir, "year5_evaluation_truth.rds"))
write_frozen(data_quality_summary, file.path(private_dir, "data_quality_summary.rds"))
write_frozen(bundle_summary, file.path(group_private_dir, "bundle_summary.rds"))

cat("\n============================================================\n")
cat("STUDENT DATASET GENERATION: ALL CHECKS PASSED\n")
cat("============================================================\n")
cat("Group:", GROUP_ID, "| Year 4 seed:", GROUP_SEED, "\n")
cat("Fixed baseline sample:", length(baseline_accounts), "/", length(baseline_pool),
    "eligible distinct accounts\n")
cat("Year 4 sample:", length(year4_accounts), "/", length(year4_pool),
    "eligible accounts\n")
cat("Year 4 accounts also in baseline sample:", sum(year4_accounts %in% baseline_accounts), "\n")
cat("Year 5 market:", length(year5_pool), "accounts,", nrow(year5$vehicles), "scoring vehicles\n")
cat("Late-reported baseline claims added at update:", nrow(actual_late_headers), "\n")
cat("New baseline claim transactions added at update:", nrow(actual_development), "\n")
cat("Baseline valuation:", format(BASELINE_CUTOFF), "\n")
cat("Updated history valuation:", format(HISTORY_CUTOFF), "\n")
print(bundle_summary, n = Inf, width = Inf)
cat("\nPopulation-level masked/swapped fields (instructor only):\n")
print(data_quality_summary, n = Inf, width = Inf)
cat("\nStudent data bundles:\n", baseline_dir, "\n", history_dir, "\n", year5_dir, "\n")
cat("\nPrivate instructor artifacts (DO NOT DISTRIBUTE):\n", private_dir, "\n")
cat("SQLite databases have not yet been created.\n")
