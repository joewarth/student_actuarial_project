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
  check(all(scope$last_expiration_date <= loss_evaluation_date),
        "The loss evaluation date must be on or after the end of all selected policy terms.")
  check(all(loss_evaluation_date <= scope$database_valuation_date),
        "The loss evaluation date is after the available historical data.")

  list(
    vehicles = run_query("01_vehicle_policy.sql"),
    drivers  = run_query("02_driver_summary.sql"),
    losses   = run_query("03_vehicle_losses.sql")
  )
}

valuation_date <- as.Date(loss_evaluation_date, format = "%Y-%m-%d")
check(length(first_policy_year) == 1L &&
        length(last_policy_year) == 1L &&
        first_policy_year >= 1L &&
        last_policy_year >= first_policy_year &&
        first_policy_year == as.integer(first_policy_year) &&
        last_policy_year == as.integer(last_policy_year),
      "Specify valid integer policy years in increasing order.")
check(!is.na(valuation_date) &&
        format(valuation_date, "%Y-%m-%d") == loss_evaluation_date,
      "Specify a valid loss evaluation date in YYYY-MM-DD format.")

data_pulls <- pull_data()

vehicle_data <- data_pulls$vehicles
driver_data  <- data_pulls$drivers
loss_data    <- data_pulls$losses

# =============================================================================
# 3. Assemble the vehicle-level dataset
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
    across(c(effective_date, expiration_date, coverage_effective_date,
             coverage_expiration_date), as.Date)
  )

# Earned exposure and observed losses describe the historical experience.
# They are not prospective rating characteristics.
# The final modeled target will be developed and trended pure premium.
# Loss development and trend selections have NOT yet been applied here.

# =============================================================================
# 4. Validate and save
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

# Preserve the exact historical settings used to produce the dataset.
attr(modeling_data, "query_parameters") <- query_parameters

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
cat("Loss development and trend have not yet been applied.\n")
