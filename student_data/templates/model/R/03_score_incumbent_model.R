# =============================================================================
# 03_score_incumbent_model.R
# Rerate historical vehicles using the inherited, frozen rating plan.
# Run from the student package root (containing data/, model/, indications/).
# =============================================================================

library(DBI)
library(RSQLite)
library(dplyr)

source(file.path("model", "R", "incumbent_scoring_functions.R"))

# =============================================================================
# 1. Select the experience period and the IN-FORCE rating plan
# =============================================================================

# To refresh the indication to Policy Years 2-4, change these three settings:
# first_policy_year    <- 2L
# last_policy_year     <- 4L
# loss_evaluation_date <- "2025-12-31"

first_policy_year    <- 1L
last_policy_year     <- 3L
loss_evaluation_date <- "2024-12-31"

# This is the current annual base rate under the inherited rating plan.
# Do not replace it with your newly selected base rate when refreshing the
# indication. The current plan is the denominator of the rate indication.
current_base_rate <- 700.00

database_path <- file.path("data", "history.sqlite")
sql_directory <- file.path("model", "sql")
model_path <- file.path("model", "incumbent", "incumbent_ols_model.rds")
pricing_path <- file.path("model", "incumbent", "incumbent_pricing_exhibit.csv")
premium_path <- file.path("model", "output", "incumbent_premiums.rds")
experience_path <- file.path("indications", "output", "incumbent_premium_experience.csv")

query_parameters <- list(
  first_policy_year = first_policy_year,
  last_policy_year = last_policy_year,
  loss_evaluation_date = loss_evaluation_date
)

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

check(length(first_policy_year) == 1L &&
        length(last_policy_year) == 1L &&
        first_policy_year >= 1L &&
        last_policy_year - first_policy_year == 2L &&
        first_policy_year == as.integer(first_policy_year) &&
        last_policy_year == as.integer(last_policy_year),
      "Select exactly three consecutive integer policy years.")
valuation_date <- as.Date(loss_evaluation_date, format = "%Y-%m-%d")
check(!is.na(valuation_date) &&
        format(valuation_date, "%Y-%m-%d") == loss_evaluation_date,
      "Specify a valid loss evaluation date in YYYY-MM-DD format.")
check(file.exists(model_path), "The inherited incumbent model is missing.")

model <- readRDS(model_path)
settings <- model$training_parameters
check(isTRUE(settings$first_policy_year == 1L) &&
        isTRUE(settings$last_policy_year == 3L) &&
        isTRUE(as.character(settings$loss_evaluation_date) == "2024-12-31"),
      "The incumbent must remain frozen on the common original Years 1-3.")

# =============================================================================
# 2. Query rating characteristics from the relational database
# =============================================================================

# Reuse the existing feature-only SQL queries. No claims, model target,
# or current-term loss information is pulled to determine the quote.

pull_data <- function() {
  check(file.exists(database_path),
        "Cannot find data/history.sqlite. Run from the student package root.")
  con <- dbConnect(SQLite(), dbname = database_path, flags = SQLITE_RO)
  on.exit(dbDisconnect(con), add = TRUE)

  run_query <- function(filename) {
    sql_path <- file.path(sql_directory, filename)
    check(file.exists(sql_path), paste("Missing SQL file:", sql_path))
    sql <- paste(readLines(sql_path, warn = FALSE), collapse = "\n")
    dbGetQuery(con, sql, params = query_parameters)
  }

  scope <- run_query("00_policy_year_scope.sql")

  check(identical(as.integer(scope$policy_year),
                  seq.int(first_policy_year, last_policy_year)),
        "The requested policy years are not all available.")
  check(tail(scope$last_expiration_date, 1L) == loss_evaluation_date &&
          all(substr(scope$first_effective_date, 6, 10) == "01-01") &&
          all(substr(scope$last_expiration_date, 6, 10) == "12-31") &&
          all(loss_evaluation_date <= scope$database_valuation_date),
        "Select three complete calendar years at the last year-end valuation.")

  list(scope = scope,
       vehicles = run_query("01_vehicle_policy.sql"),
       drivers = run_query("02_driver_summary.sql"))
}

pulls <- pull_data()
check(!anyDuplicated(pulls$vehicles[c("policy_id", "vehicle_id")]),
      "Duplicate vehicle-policy-term keys.")
check(!anyDuplicated(pulls$drivers$policy_id),
      "Duplicate driver-summary keys.")

rating_data <- pulls$vehicles |>
  left_join(pulls$drivers, by = "policy_id", relationship = "many-to-one") |>
  mutate(across(c(effective_date, expiration_date, coverage_effective_date,
                  coverage_expiration_date), as.Date))

check(nrow(rating_data) == nrow(pulls$vehicles) &&
        all(!is.na(rating_data$driver_count) & rating_data$driver_count >= 1),
      "Vehicle records do not reconcile to the policy driver summaries.")

# =============================================================================
# 3. Apply the current rating plan
# =============================================================================

# Annual quote = base rate x frozen risk score factor.
# Exposure determines earned premium, never the annual quoted amount.
scores <- score_incumbent(rating_data, model, current_base_rate)

premium_data <- bind_cols(
  select(rating_data, account_id, policy_id, vehicle_id, policy_year,
         effective_date, expiration_date, coverage_effective_date,
         coverage_expiration_date, earned_exposure),
  scores
) |>
  mutate(
    current_base_rate = current_base_rate,
    # Gross full-term written premium at inception, before any return premium.
    onlevel_written_premium = onlevel_incumbent_model_premium,
    onlevel_earned_premium = onlevel_incumbent_model_premium * earned_exposure
  )

check(!anyNA(premium_data) &&
        all(is.finite(premium_data$earned_exposure) &
              premium_data$earned_exposure > 0 &
              premium_data$earned_exposure <= 1),
      "Missing or invalid vehicle coverage, exposures, or premiums.")
check(all(premium_data$coverage_effective_date == premium_data$effective_date &
            premium_data$coverage_expiration_date >= premium_data$coverage_effective_date &
            premium_data$coverage_expiration_date <= premium_data$expiration_date),
      "Coverage dates must follow the annual inception and early-removal design.")

# Validate the inclusive-day convention used by the student database.
term_days <- as.numeric(premium_data$expiration_date - premium_data$effective_date) + 1
covered_days <- as.numeric(premium_data$coverage_expiration_date -
                             premium_data$coverage_effective_date) + 1

check(all(term_days %in% c(365, 366)) &&
        all(abs(covered_days / term_days - premium_data$earned_exposure) < 1e-9),
      "Earned exposure does not reconcile to covered days, including leap years.")

# =============================================================================
# 4. Allocate earned premium to calendar quarters for the indication
# =============================================================================

calendar_years <- as.integer(substr(pulls$scope$first_effective_date, 1, 4))
check(all(calendar_years == seq.int(calendar_years[1L], length.out = 3L)),
      "The selected calendar years must be consecutive.")
quarter_starts <- seq(as.Date(paste0(calendar_years[1L], "-01-01")),
                      by = "3 months", length.out = 13L)

cover_start <- as.numeric(premium_data$coverage_effective_date)
cover_end <- as.numeric(premium_data$coverage_expiration_date)
quarter_exposure_total <- numeric(nrow(premium_data))
quarter_results <- vector("list", 12L)

# Earn each annual quote uniformly by covered day. For a shortened term,
# only the days on or before its coverage expiration date earn premium.
for (i in seq_len(12L)) {
  start <- as.numeric(quarter_starts[i])
  end <- as.numeric(quarter_starts[i + 1L]) - 1
  idx <- which(cover_start <= end & cover_end >= start)

  days <- pmax(0, pmin(cover_end[idx], end) - pmax(cover_start[idx], start) + 1)
  quarter_exposure <- days / term_days[idx]

  quarter_exposure_total[idx] <- quarter_exposure_total[idx] + quarter_exposure

  exposure <- sum(quarter_exposure)
  earned_premium <- sum(premium_data$onlevel_incumbent_model_premium[idx] *
                          quarter_exposure)

  quarter_results[[i]] <- data.frame(
    accident_quarter = paste0(format(quarter_starts[i], "%Y"), " Q",
                             (i - 1L) %% 4L + 1L),
    valuation_date = loss_evaluation_date,
    current_base_rate = current_base_rate,
    earned_car_years = exposure,
    onlevel_earned_premium = earned_premium
  )
}

premium_experience <- bind_rows(quarter_results)

# =============================================================================
# 5. Reconcile to vehicle totals and reproduce the frozen baseline
# =============================================================================

check(nrow(premium_experience) == 12L &&
        all(premium_experience$earned_car_years > 0) &&
        all(premium_experience$onlevel_earned_premium > 0),
      "Quarterly premium experience is incomplete.")
check(all(abs(quarter_exposure_total - premium_data$earned_exposure) < 1e-9),
      "Quarterly exposure does not reconcile on every individual vehicle term.")
check(abs(sum(premium_experience$earned_car_years) -
            sum(premium_data$earned_exposure)) < 1e-5,
      "Quarterly earned exposure does not reconcile to vehicle totals.")
check(abs(sum(premium_experience$onlevel_earned_premium) -
            sum(premium_data$onlevel_earned_premium)) < 0.01,
      "Quarterly earned premium does not reconcile to vehicle totals.")

annual_summary <- premium_data |>
  group_by(policy_year) |>
  summarise(
    vehicle_terms = n(),
    earned_car_years = sum(earned_exposure),
    onlevel_written_premium = sum(onlevel_written_premium),
    onlevel_earned_premium = sum(onlevel_earned_premium),
    onlevel_average_premium = onlevel_earned_premium / earned_car_years,
    mean_risk_factor = weighted.mean(model_risk_score_factor, earned_exposure),
    .groups = "drop"
  ) |>
  arrange(policy_year)

quarter_annual <- premium_experience |>
  mutate(calendar_year = as.integer(substr(accident_quarter, 1, 4))) |>
  group_by(calendar_year) |>
  summarise(earned_car_years = sum(earned_car_years),
            onlevel_earned_premium = sum(onlevel_earned_premium),
            .groups = "drop") |>
  arrange(calendar_year)

check(identical(quarter_annual$calendar_year, calendar_years) &&
        all(abs(quarter_annual$earned_car_years -
                  annual_summary$earned_car_years) < 1e-5) &&
        all(abs(quarter_annual$onlevel_earned_premium -
                  annual_summary$onlevel_earned_premium) < 0.01),
      "Quarterly totals do not reconcile by policy year.")

if (first_policy_year == 1L && last_policy_year == 3L &&
    loss_evaluation_date == "2024-12-31") {
  check(file.exists(pricing_path), "The inherited pricing exhibit is missing.")
  baseline <- read.csv(pricing_path)
  reproduced <- premium_data |>
    group_by(risk_band) |>
    summarise(vehicle_terms = n(),
              earned_car_years = sum(earned_exposure),
              predicted_pure_premium = weighted.mean(ols_score, earned_exposure),
              .groups = "drop") |>
    arrange(risk_band)

  baseline <- baseline[order(baseline$risk_band), ]
  check(nrow(premium_data) == model$training_vehicle_terms &&
          nrow(reproduced) == 100L && nrow(baseline) == 100L &&
          all(reproduced$risk_band == baseline$risk_band) &&
          all(reproduced$vehicle_terms == baseline$vehicle_terms) &&
          all(abs(reproduced$earned_car_years - baseline$earned_car_years) < 1e-5) &&
          all(abs(reproduced$predicted_pure_premium -
                    baseline$predicted_pure_premium) < 1e-6),
        "The inherited model does not reproduce the original pricing exhibit.")

  check(abs(weighted.mean(premium_data$model_risk_score_factor,
                          premium_data$earned_exposure) - 1) < 1e-9 &&
          abs(sum(premium_data$onlevel_earned_premium) -
                current_base_rate * sum(premium_data$earned_exposure)) < 0.01,
        "Baseline premiums must reconcile to the original normalized factors.")
  cat("PASS | Original 100 risk bands and baseline rate-level normalization reproduced.\n")
}

# Retain full precision until presentation in the indication workbook.
attr(premium_data, "query_parameters") <- query_parameters
attr(premium_data, "current_base_rate") <- current_base_rate

dir.create(dirname(premium_path), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(experience_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(premium_data, premium_path)
write.csv(premium_experience, experience_path, row.names = FALSE, na = "")

# =============================================================================
# 6. Diagnostics
# =============================================================================

cat("\n============================================================\n")
cat("INCUMBENT ON-LEVEL PREMIUM: VALIDATION PASSED\n")
cat("============================================================\n")
cat("Policy years:", first_policy_year, "through", last_policy_year, "\n")
cat("Valuation date:", loss_evaluation_date, "\n")
cat("Current annual base rate: $", formatC(current_base_rate, format = "f", digits = 2), "\n", sep = "")
cat("Vehicle terms:", format(nrow(premium_data), big.mark = ","), "\n")
cat("Total earned car-years:", format(round(sum(premium_data$earned_exposure), 4),
                                     big.mark = ","), "\n")
cat("Total on-level earned premium: $",
    formatC(sum(premium_data$onlevel_earned_premium), format = "f", digits = 2,
            big.mark = ","), "\n", sep = "")
cat("On-level average earned premium: $",
    formatC(sum(premium_data$onlevel_earned_premium) / sum(premium_data$earned_exposure),
            format = "f", digits = 2), "\n", sep = "")
print(annual_summary, width = Inf)
cat("\nQuarterly experience for the premium trend exhibit:\n")
print(premium_experience, row.names = FALSE)
cat("\nVehicle-level premiums:", normalizePath(premium_path, winslash = "/"), "\n")
cat("Quarterly premium experience:", normalizePath(experience_path, winslash = "/"), "\n")
cat("These are hypothetical premiums at the current frozen rating plan.\n")
cat("Premium trend and the selected new base rate have not been applied.\n")

cat("Paste CSV data rows A2:E13 (without headers) into indication workbook Data!A59:E70.\n")
cat("Confirm the Premium data check in Data!B72 is Complete.\n")
