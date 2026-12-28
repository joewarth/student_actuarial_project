# =============================================================================
# 01_prepare_model_data.R
# Construct the historical vehicle-level modeling dataset.
#
# Run from the root of your student package (the folder containing data/,
# indications/ and model/):
#   Rscript.exe model/R/01_prepare_model_data.R
# =============================================================================

library(DBI)
library(RSQLite)
library(dplyr)

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Install the readxl package before running this script.", call. = FALSE)
}

# =============================================================================
# 1. Select the experience period and loss valuation date
# =============================================================================

# The incumbent model uses Policy Years 1-3, valued at December 31, 2024.
# To refresh the modeling data for your new model, change these three values:
#   first_policy_year   <- 2L
#   last_policy_year    <- 4L
#   loss_evaluation_date <- "2025-12-31"
#
# Keep the loss evaluation date in YYYY-MM-DD format.

first_policy_year    <- 1L
last_policy_year     <- 3L
loss_evaluation_date <- "2024-12-31"

# For Years 2-4, change this path to your completed student indication workbook.
# Recalculate, save and close the workbook before running this script.
indication_path <- file.path("indications", "workbooks", "indication_baseline.xlsx")

database_path <- file.path("data", "history.sqlite")
sql_directory <- file.path("model", "sql")
output_path <- file.path("model", "output", "modeling_data.rds")

# All queries receive the same named parameters from R.
query_parameters <- list(
  first_policy_year = first_policy_year,
  last_policy_year = last_policy_year,
  loss_evaluation_date = loss_evaluation_date
)

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

# =============================================================================
# 2. Pull data from SQLite using the separate SQL files
# =============================================================================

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

  # Validate the requested period before pulling any modeling records.
  scope <- run_query("00_policy_year_scope.sql")
  expected_years <- seq.int(first_policy_year, last_policy_year)

  check(identical(as.integer(scope$policy_year), expected_years),
        "The requested policy years are not all available in the database.")
  check(tail(scope$last_expiration_date, 1L) == loss_evaluation_date &&
          all(substr(scope$first_effective_date, 6, 10) == "01-01") &&
          all(substr(scope$last_expiration_date, 6, 10) == "12-31"),
        "Select three full calendar policy years valued at the end of the latest year.")
  check(all(loss_evaluation_date <= scope$database_valuation_date),
        "The loss evaluation date is after the available historical data.")

  list(
    scope    = scope,
    vehicles = run_query("01_vehicle_policy.sql"),
    drivers  = run_query("02_driver_summary.sql"),
    losses   = run_query("03_vehicle_losses.sql")
  )
}

valuation_date <- as.Date(loss_evaluation_date, format = "%Y-%m-%d")
check(length(first_policy_year) == 1L &&
        length(last_policy_year) == 1L &&
        first_policy_year >= 1L &&
        last_policy_year - first_policy_year == 2L &&
        first_policy_year == as.integer(first_policy_year) &&
        last_policy_year == as.integer(last_policy_year),
      "Select exactly three consecutive integer policy years.")
check(!is.na(valuation_date) &&
        format(valuation_date, "%Y-%m-%d") == loss_evaluation_date,
      "Specify a valid loss evaluation date in YYYY-MM-DD format.")

data_pulls <- pull_data()

vehicle_data <- data_pulls$vehicles
driver_data  <- data_pulls$drivers
quarter_loss_data <- data_pulls$losses

# =============================================================================
# 3. Import selected actuarial factors and adjust observed losses
# =============================================================================

# The workbook supplies saved Excel formula results, not new claim records.
check(file.exists(indication_path), paste("Cannot find indication workbook:", indication_path))
factor_columns <- c("accident_quarter", "valuation_date", "loss_ldf",
                    "retro_freq_factor", "retro_sev_factor",
                    "prosp_freq_factor", "prosp_sev_factor", "loss_trend_factor",
                    "reported_incurred", "ultimate_incurred", "trended_incurred",
                    "reported_claims", "earned_car_years")
actuarial_factors <- readxl::read_excel(
  indication_path, sheet = "Output for Modeling", range = "A5:M17",
  col_types = c("text", "text", rep("numeric", 11))
)
check(identical(names(actuarial_factors), factor_columns) && nrow(actuarial_factors) == 12L,
      "The Output for Modeling tab must contain the original 12-quarter layout.")
check(!anyNA(actuarial_factors) &&
        all(is.finite(as.matrix(actuarial_factors[factor_columns[3:13]]))),
      "Complete the loss development and trend selections, recalculate and save the workbook.")
calendar_years <- as.integer(substr(data_pulls$scope$first_effective_date, 1, 4))
check(all(calendar_years == seq.int(calendar_years[1L], length.out = 3L)),
      "The selected calendar policy years must be consecutive.")
expected_quarters <- paste0(rep(calendar_years, each = 4L), " Q", rep(1:4, 3L))
check(identical(actuarial_factors$accident_quarter, expected_quarters) &&
        all(actuarial_factors$valuation_date == loss_evaluation_date),
      "Workbook accident quarters or valuation date differ from the requested historical data.")
check(all(as.matrix(actuarial_factors[factor_columns[3:8]]) > 0) &&
        all(as.matrix(actuarial_factors[factor_columns[9:12]]) >= 0) &&
        all(actuarial_factors$reported_claims == trunc(actuarial_factors$reported_claims)) &&
        all(actuarial_factors$earned_car_years > 0),
      "Invalid factors, reported losses, claim counts or exposures in the workbook.")

# Import the pricing selection separately from the loss-cost target.
# The selected base rate is used later to calibrate the challenger rating plan.
rate_columns <- c("valuation_date", "current_base_rate", "expense_ratio",
                  "target_profit_margin", "target_combined_ratio", "weighted_loss_ratio",
                  "indicated_rate_change", "selected_rate_change", "selected_base_rate",
                  "projected_combined_ratio", "projected_profit_margin")
rate_selection <- readxl::read_excel(
  indication_path, sheet = "Output for Modeling", range = "A25:K26",
  col_types = c("text", rep("numeric", 10))
)
check(identical(names(rate_selection), rate_columns) && nrow(rate_selection) == 1L &&
        !anyNA(rate_selection) &&
        all(is.finite(as.matrix(rate_selection[rate_columns[-1L]]))),
      "Complete the final rate indication and selected rate change, then recalculate and save the workbook.")
check(identical(rate_selection$valuation_date, loss_evaluation_date),
      "The pricing selection valuation date differs from the requested historical data.")
check(with(rate_selection,
        current_base_rate > 0 && abs(expense_ratio - 0.25) < 1e-10 &&
        target_profit_margin >= 0 && target_combined_ratio > expense_ratio &&
        abs(target_combined_ratio - (1 - target_profit_margin)) < 1e-10 &&
        weighted_loss_ratio >= 0 && selected_rate_change > -1 && selected_base_rate > 0),
      "Invalid expense, profitability or rate selections.")
check(with(rate_selection,
        abs(indicated_rate_change -
              (weighted_loss_ratio / (target_combined_ratio - expense_ratio) - 1)) < 1e-9 &&
        abs(selected_base_rate - current_base_rate * (1 + selected_rate_change)) < 0.005 &&
        abs(projected_combined_ratio -
              (weighted_loss_ratio / (1 + selected_rate_change) + expense_ratio)) < 1e-9 &&
        abs(projected_profit_margin - (1 - projected_combined_ratio)) < 1e-9),
      "Rate selection calculations do not reconcile. Recalculate and save the workbook.")

# The product of four frequency/severity trend factors adjusts the observed
# loss dollars, not the number of claims. Keep full factor precision.
trend_factor <- with(actuarial_factors,
  retro_freq_factor * retro_sev_factor * prosp_freq_factor * prosp_sev_factor)

matches_amount <- function(actual, expected, tolerance = 0.02) {
  length(actual) == length(expected) &&
    all(is.finite(actual)) && all(is.finite(expected)) &&
    all(abs(actual - expected) <= pmax(tolerance, abs(expected) * 1e-10))
}
check(matches_amount(trend_factor, actuarial_factors$loss_trend_factor, 1e-10),
      "The workbook total trend factor does not equal the four component factors.")
check(matches_amount(actuarial_factors$reported_incurred * actuarial_factors$loss_ldf,
                     actuarial_factors$ultimate_incurred) &&
        matches_amount(actuarial_factors$ultimate_incurred * trend_factor,
                       actuarial_factors$trended_incurred),
      "The workbook loss calculations do not reconcile. Recalculate and save it.")

check(!anyDuplicated(quarter_loss_data[c("policy_id", "vehicle_id", "accident_quarter")]),
      "Loss records contain duplicate vehicle-policy-term and accident-quarter keys.")
check(all(quarter_loss_data$accident_quarter %in% expected_quarters),
      "At least one loss falls outside the selected accident quarters.")
check(all(is.finite(quarter_loss_data$reported_incurred_loss) &
            quarter_loss_data$reported_incurred_loss >= 0),
      "Invalid reported incurred losses.")

adjusted_losses <- quarter_loss_data |>
  left_join(select(actuarial_factors, accident_quarter, loss_ldf, loss_trend_factor),
            by = "accident_quarter", relationship = "many-to-one") |>
  mutate(
    ultimate_incurred_loss = reported_incurred_loss * loss_ldf,
    ultimate_trended_incurred_loss = ultimate_incurred_loss * loss_trend_factor
  )
check(!anyNA(adjusted_losses$loss_ldf) && !anyNA(adjusted_losses$loss_trend_factor),
      "Some claim quarters could not be matched to actuarial selections.")

# Reconcile model losses and claim counts to the indication for every quarter.
quarter_totals <- adjusted_losses |>
  group_by(accident_quarter) |>
  summarise(
    actual_reported = sum(reported_incurred_loss),
    actual_ultimate = sum(ultimate_incurred_loss),
    actual_trended = sum(ultimate_trended_incurred_loss),
    actual_claims = sum(reported_claim_count),
    .groups = "drop"
  )
quarter_recon <- actuarial_factors |>
  left_join(quarter_totals, by = "accident_quarter", relationship = "one-to-one") |>
  mutate(across(c(actual_reported, actual_ultimate, actual_trended, actual_claims),
                ~ coalesce(.x, 0)))
check(matches_amount(quarter_recon$actual_reported, quarter_recon$reported_incurred) &&
        matches_amount(quarter_recon$actual_ultimate, quarter_recon$ultimate_incurred) &&
        matches_amount(quarter_recon$actual_trended, quarter_recon$trended_incurred) &&
        all(quarter_recon$actual_claims == quarter_recon$reported_claims),
      "Quarterly losses or reported claim counts differ from the indication. Check the workbook, group and valuation date.")

# Calendar-year exposures must agree because all policy terms begin January 1.
workbook_exposure <- actuarial_factors |>
  mutate(calendar_year = as.integer(substr(accident_quarter, 1, 4))) |>
  group_by(calendar_year) |>
  summarise(indication_exposure = sum(earned_car_years), .groups = "drop")
vehicle_exposure <- vehicle_data |>
  mutate(calendar_year = as.integer(substr(effective_date, 1, 4))) |>
  group_by(calendar_year) |>
  summarise(model_exposure = sum(earned_exposure), .groups = "drop")
exposure_recon <- workbook_exposure |>
  left_join(vehicle_exposure, by = "calendar_year", relationship = "one-to-one")
check(matches_amount(exposure_recon$model_exposure, exposure_recon$indication_exposure, 1e-4),
      "Earned exposure differs from the indication for at least one experience year.")

# Aggregate after applying the accident-quarter factors.
loss_data <- adjusted_losses |>
  group_by(policy_id, vehicle_id) |>
  summarise(across(c(reported_claim_count, paid_loss, outstanding_case_reserve,
                     reported_incurred_loss, ultimate_incurred_loss,
                     ultimate_trended_incurred_loss), sum), .groups = "drop")

# =============================================================================
# 4. Assemble the vehicle-level dataset
# =============================================================================

# Driver summaries are calculated once per policy term and applied to each
# vehicle on that term. Students may revise the driver feature construction
# in the associated SQL query if they wish.
#
# Vehicles with no reported claims receive zero losses and zero claim counts.
# Missing rating characteristics are retained as NA, not replaced with zero.

check(nrow(vehicle_data) > 0L, "No vehicles were returned.")
check(!anyDuplicated(vehicle_data[c("policy_id", "vehicle_id")]),
      "Vehicle data contain duplicate vehicle-policy terms.")
check(!anyDuplicated(driver_data$policy_id),
      "Driver summaries contain duplicate policy terms.")
check(!anyDuplicated(loss_data[c("policy_id", "vehicle_id")]),
      "Loss data contain duplicate vehicle-policy terms.")

modeling_data <- vehicle_data |>
  left_join(driver_data, by = "policy_id", relationship = "many-to-one") |>
  left_join(loss_data, by = c("policy_id", "vehicle_id"),
            relationship = "one-to-one") |>
  mutate(
    reported_claim_count = coalesce(as.integer(reported_claim_count), 0L),
    paid_loss = coalesce(as.numeric(paid_loss), 0),
    outstanding_case_reserve = coalesce(as.numeric(outstanding_case_reserve), 0),
    reported_incurred_loss = coalesce(as.numeric(reported_incurred_loss), 0),
    ultimate_incurred_loss = coalesce(as.numeric(ultimate_incurred_loss), 0),
    ultimate_trended_incurred_loss = coalesce(as.numeric(ultimate_trended_incurred_loss), 0),
    reported_pure_premium = reported_incurred_loss / earned_exposure,
    ultimate_trended_pure_premium = ultimate_trended_incurred_loss / earned_exposure,
    across(c(effective_date, expiration_date, coverage_effective_date,
             coverage_expiration_date), as.Date)
  )

# Earned exposure and observed losses describe the historical experience.
# They are not prospective rating characteristics.
# The modeled target is ultimate_trended_pure_premium. Raw incurred, claim
# counts, adjusted losses and realized exposure are outcomes, not predictors.

# =============================================================================
# 5. Validate and save
# =============================================================================

check(nrow(modeling_data) == nrow(vehicle_data),
      "Joining the data changed the number of vehicle terms.")
check(!anyNA(modeling_data$driver_count) &&
        all(modeling_data$driver_count >= 1),
      "At least one vehicle term is missing its policy driver summary.")
check(!anyNA(modeling_data$earned_exposure) &&
        all(modeling_data$earned_exposure > 0 &
              modeling_data$earned_exposure <= 1),
      "Invalid earned exposure.")
check(all(modeling_data$paid_loss >= 0 &
            modeling_data$outstanding_case_reserve >= 0 &
            modeling_data$reported_incurred_loss >= 0),
      "Invalid loss balances.")
check(all(abs(modeling_data$reported_incurred_loss -
                modeling_data$paid_loss -
                modeling_data$outstanding_case_reserve) < 0.005),
      "Reported incurred loss does not reconcile to paid plus case reserves.")
check(sum(as.numeric(modeling_data$reported_claim_count)) ==
        sum(as.numeric(loss_data$reported_claim_count)),
      "Reported claim counts changed during the join.")
check(abs(sum(modeling_data$reported_incurred_loss) -
            sum(loss_data$reported_incurred_loss)) < 0.005,
      "Reported incurred loss changed during the join.")
check(matches_amount(sum(modeling_data$ultimate_incurred_loss), sum(actuarial_factors$ultimate_incurred)) &&
        matches_amount(sum(modeling_data$ultimate_trended_incurred_loss), sum(actuarial_factors$trended_incurred)),
      "Adjusted loss dollars changed during the vehicle-level join.")
check(all(is.finite(modeling_data$ultimate_trended_pure_premium) &
            modeling_data$ultimate_trended_pure_premium >= 0),
      "Invalid developed and trended pure premium.")
check(all(modeling_data$ultimate_trended_incurred_loss[modeling_data$reported_claim_count == 0L] == 0),
      "Claim-free terms must have zero adjusted losses.")

# Preserve the exact historical settings used to produce the dataset.
attr(modeling_data, "query_parameters") <- query_parameters
attr(modeling_data, "actuarial_factors") <- actuarial_factors
attr(modeling_data, "rate_selection") <- rate_selection
attr(modeling_data, "target_definition") <- "ultimate_trended_pure_premium"

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(modeling_data, output_path)

experience_summary <- modeling_data |>
  group_by(policy_year) |>
  summarise(
    vehicle_terms = n(),
    earned_car_years = sum(earned_exposure),
    reported_claims = sum(reported_claim_count),
    reported_incurred_loss = sum(reported_incurred_loss),
    reported_pure_premium = reported_incurred_loss / earned_car_years,
    ultimate_incurred_loss = sum(ultimate_incurred_loss),
    ultimate_trended_incurred_loss = sum(ultimate_trended_incurred_loss),
    ultimate_trended_pure_premium = ultimate_trended_incurred_loss / earned_car_years,
    .groups = "drop"
  )

cat("\n============================================================\n")
cat("HISTORICAL MODELING DATA: VALIDATION PASSED\n")
cat("============================================================\n")
cat("Policy years:", first_policy_year, "through", last_policy_year, "\n")
cat("Loss evaluation date:", loss_evaluation_date, "\n")
cat("Vehicle terms:", format(nrow(modeling_data), big.mark = ","), "\n")
print(experience_summary, width = Inf)
cat("\nSaved:", normalizePath(output_path, winslash = "/"), "\n")
cat("Indication workbook:", normalizePath(indication_path, winslash = "/"), "\n")
cat("PASS | Quarterly losses, claim counts and annual exposure reconcile to the indication.\n")
cat("Overall ultimate, trended pure premium:",
    round(sum(modeling_data$ultimate_trended_incurred_loss) / sum(modeling_data$earned_exposure), 2), "\n")
cat("Target: ultimate_trended_pure_premium. Reported claim counts are unchanged.\n")
cat(sprintf("Selected rate change: %+.2f%%\n", 100 * rate_selection$selected_rate_change))
cat(sprintf("Selected annual base rate: $%.2f\n", rate_selection$selected_base_rate))
cat(sprintf("Target profit margin: %.2f%%\n", 100 * rate_selection$target_profit_margin))
cat("Pricing selections are saved as metadata; they do not alter the loss-cost target.\n")
