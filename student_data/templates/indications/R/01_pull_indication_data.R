# =============================================================================
# 01_pull_indication_data.R
# Extract incurred loss, claim count and exposure exhibits for the indication.
#
# Run from the root of the student package, containing data/ and indications/.
# From the instructor repository root, use:
# Rscript.exe -e "setwd('student_package/group_01'); source('indications/R/01_pull_indication_data.R')"
# =============================================================================

library(DBI)
library(RSQLite)

# =============================================================================
# 1. Experience period and loss evaluation date
# =============================================================================

# Original indication: Policy Years 1-3, valued at December 31, 2024.
# For your updated indication, change the following settings to:
#   first_policy_year    <- 2L
#   last_policy_year     <- 4L
#   loss_evaluation_date <- "2025-12-31"
#
# This workbook is designed for three complete policy years, evaluated at
# the end of the latest year. Use the YYYY-MM-DD date format.

first_policy_year    <- 1L
last_policy_year     <- 3L
loss_evaluation_date <- "2024-12-31"

database_path <- file.path("data", "history.sqlite")
sql_path <- file.path("indications", "sql", "01_incurred_loss_triangle.sql")
output_path <- file.path("indications", "output", "incurred_loss_triangle.csv")
count_sql_path <- file.path("indications", "sql", "02_claim_count_triangle.sql")
count_output_path <- file.path("indications", "output", "claim_count_triangle.csv")
valuation_sql_path <- file.path("indications", "sql", "03_loss_valuation_summary.sql")
valuation_output_path <- file.path("indications", "output", "loss_valuation_summary.csv")

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

check(length(first_policy_year) == 1L && length(last_policy_year) == 1L &&
        first_policy_year >= 1L &&
        first_policy_year == as.integer(first_policy_year) &&
        last_policy_year == as.integer(last_policy_year) &&
        last_policy_year - first_policy_year == 2L,
      "Select exactly three consecutive policy years.")
valuation_date <- as.Date(loss_evaluation_date, format = "%Y-%m-%d")
check(length(valuation_date) == 1L && !is.na(valuation_date) &&
        format(valuation_date, "%Y-%m-%d") == loss_evaluation_date,
      "Specify a valid evaluation date in YYYY-MM-DD format.")

# =============================================================================
# 2. Pull cumulative incurred losses from SQLite
# =============================================================================

query_parameters <- list(
  first_policy_year = first_policy_year,
  last_policy_year = last_policy_year,
  loss_evaluation_date = loss_evaluation_date
)

pull_triangle <- function(sql_path) {
  check(file.exists(database_path),
        "Cannot find data/history.sqlite. Run from the student package root.")
  check(file.exists(sql_path), paste("Missing SQL query:", sql_path))

  con <- dbConnect(SQLite(), dbname = database_path, flags = SQLITE_RO)
  on.exit(dbDisconnect(con), add = TRUE)

  sql <- paste(readLines(sql_path, warn = FALSE), collapse = "\n")
  dbGetQuery(con, sql, params = query_parameters)
}

triangle_long <- pull_triangle(sql_path)

check(nrow(triangle_long) == 144L, "Expected 12 quarters and 12 development ages.")
check(all(triangle_long$selected_year_count == 3L) &&
        all(triangle_long$first_selected_year == first_policy_year) &&
        all(triangle_long$last_selected_year == last_policy_year),
      "One or more selected policy years are missing from the database.")
check(all(triangle_long$last_expiration_date == loss_evaluation_date) &&
        all(loss_evaluation_date <= triangle_long$database_valuation_date),
      "Evaluate at the end of the latest selected policy year within the available data.")
check(all(substr(triangle_long$first_effective_date, 6, 10) == "01-01"),
      "Selected policy years must begin on January 1.")

# =============================================================================
# 3. Create the exact workbook paste layout
# =============================================================================

ages <- seq.int(3L, 36L, by = 3L)
quarter_index <- as.integer(triangle_long$quarter_index)
development_months <- as.integer(triangle_long$development_months)
age_index <- match(development_months, ages)

check(!anyNA(age_index) && setequal(quarter_index, 1:12) &&
        !anyDuplicated(data.frame(quarter_index, age_index)),
      "Invalid or duplicate accident-quarter/development-age combinations.")

triangle <- matrix(NA_real_, nrow = 12L, ncol = 12L)
triangle[cbind(quarter_index, age_index)] <-
  as.numeric(triangle_long$cumulative_incurred_loss)

# At the end of three full years, the upper-left triangle is observed.
# Unobserved future maturities remain NA, rather than being set to zero.
observed <- outer(1:12, 1:12, "+") <= 13L

check(all(!is.na(triangle[observed])) &&
        all(is.finite(triangle[observed])) &&
        all(triangle[observed] >= 0),
      "Observed cumulative incurred losses must be nonmissing and nonnegative.")
check(all(is.na(triangle[!observed])),
      "Future development cells must remain blank.")

quarter_labels <- triangle_long$accident_quarter[
  match(1:12, quarter_index)
]

exhibit <- data.frame(
  accident_quarter = quarter_labels,
  valuation_date = rep(loss_evaluation_date, 12L),
  triangle,
  check.names = FALSE
)
names(exhibit) <- c("Accident quarter", "Valuation date", paste(ages, "mo"))

# The most recent observed value for each accident quarter is on the
# latest diagonal. The sum must reconcile to the selected as-of experience.
latest_diagonal <- triangle[cbind(1:12, 12:1)]
reported_incurred <- sum(latest_diagonal)

control_total <- unique(as.numeric(triangle_long$valuation_incurred_loss))
check(length(control_total) == 1L &&
        abs(reported_incurred - control_total) < 0.005,
      "Latest incurred diagonal does not reconcile to the valuation total.")

# =============================================================================
# 4. Pull quarterly claim counts and earned exposure
# =============================================================================

count_long <- pull_triangle(count_sql_path)

check(nrow(count_long) == 144L &&
        identical(as.integer(count_long$quarter_index), quarter_index) &&
        identical(as.integer(count_long$development_months), development_months),
      "Claim count and incurred loss triangle grids must match.")
check(all(count_long$accident_quarter == triangle_long$accident_quarter) &&
        all(count_long$loss_evaluation_date == loss_evaluation_date),
      "Claim count dates must match the incurred loss triangle.")

counts <- matrix(NA_real_, nrow = 12L, ncol = 12L)
counts[cbind(quarter_index, age_index)] <-
  as.numeric(count_long$cumulative_reported_claims)

check(all(!is.na(counts[observed])) &&
        all(is.finite(counts[observed])) &&
        all(counts[observed] >= 0) &&
        all(counts[observed] == trunc(counts[observed])),
      "Observed report counts must be nonnegative integers.")
check(all(is.na(counts[!observed])),
      "Future claim count maturities must remain blank.")
check(all(vapply(seq_len(12L), function(i) {
  all(diff(counts[i, seq_len(13L - i)]) >= 0)
}, logical(1))), "Cumulative reported claim counts cannot decrease.")

exposures <- as.numeric(count_long$earned_car_years[match(1:12, quarter_index)])
check(all(is.finite(exposures)) && all(exposures > 0),
      "Each accident quarter must have positive earned exposure.")

exposure_control <- unique(as.numeric(count_long$total_earned_exposure))
count_control <- unique(as.numeric(count_long$total_reported_claims))
check(length(exposure_control) == 1L &&
        abs(sum(exposures) - exposure_control) < 0.0001,
      "Quarterly earned exposure does not reconcile to vehicle-term exposure.")
check(length(count_control) == 1L &&
        sum(counts[cbind(1:12, 12:1)]) == count_control,
      "Latest claim-count diagonal does not reconcile to reported claims.")

count_exhibit <- data.frame(
  accident_quarter = quarter_labels,
  valuation_date = rep(loss_evaluation_date, 12L),
  earned_car_years = exposures,
  counts,
  check.names = FALSE
)
names(count_exhibit) <- c("Accident quarter", "Valuation date",
                          "Earned car-years", paste(ages, "mo"))

# =============================================================================
# 5. Pull paid and outstanding loss amounts at the evaluation date
# =============================================================================

valuation <- pull_triangle(valuation_sql_path)
check(nrow(valuation) == 12L &&
        identical(as.integer(valuation$quarter_index), 1:12) &&
        all(valuation$accident_quarter == quarter_labels) &&
        all(valuation$loss_evaluation_date == loss_evaluation_date),
      "Loss valuation summary does not match the triangle quarters or cutoff.")
check(all(is.finite(valuation$paid_loss)) &&
        all(is.finite(valuation$outstanding_loss)) &&
        all(valuation$paid_loss >= 0) && all(valuation$outstanding_loss >= 0),
      "Paid and outstanding loss amounts must be finite and nonnegative.")
check(all(abs(valuation$paid_loss + valuation$outstanding_loss -
                latest_diagonal) < 0.005),
      "Paid plus outstanding loss does not reconcile to the latest incurred diagonal.")

valuation_exhibit <- data.frame(
  accident_quarter = valuation$accident_quarter,
  valuation_date = valuation$loss_evaluation_date,
  paid_loss = valuation$paid_loss,
  outstanding_loss = valuation$outstanding_loss,
  check.names = FALSE
)
names(valuation_exhibit) <- c("Accident quarter", "Valuation date",
                              "Paid loss", "Outstanding loss")

# =============================================================================
# 6. Save and explain the workbook refresh
# =============================================================================

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
write.csv(exhibit, output_path, row.names = FALSE, na = "")
write.csv(count_exhibit, count_output_path, row.names = FALSE, na = "")
write.csv(valuation_exhibit, valuation_output_path, row.names = FALSE, na = "")

cat("\n============================================================\n")
cat("LOSS DEVELOPMENT DATA: VALIDATION PASSED\n")
cat("============================================================\n")
cat("Policy years:", first_policy_year, "through", last_policy_year, "\n")
cat("Loss evaluation date:", loss_evaluation_date, "\n")
cat("Accident quarters:", nrow(exhibit), "\n")
cat("Observed development cells:", sum(observed), "\n")
cat("Unobserved development cells:", sum(!observed), "\n")
cat("Latest diagonal incurred loss: $",
    formatC(reported_incurred, format = "f", digits = 2, big.mark = ","),
    "\n", sep = "")
cat("\nCSV saved to:\n", normalizePath(output_path, winslash = "/"), "\n", sep = "")
cat("Reported claims at valuation:", format(count_control, big.mark = ","), "\n")
cat("Earned car-years:", formatC(exposure_control, format = "f", digits = 4, big.mark = ","), "\n")
cat("Claim count CSV saved to:\n", normalizePath(count_output_path, winslash = "/"), "\n", sep = "")

cat("Paid loss: $", formatC(sum(valuation$paid_loss), format = "f", digits = 2, big.mark = ","), "\n", sep = "")
cat("Outstanding loss: $", formatC(sum(valuation$outstanding_loss), format = "f", digits = 2, big.mark = ","), "\n", sep = "")
cat("Paid/outstanding CSV saved to:\n", normalizePath(valuation_output_path, winslash = "/"), "\n", sep = "")

cat("\nEXCEL REFRESH INSTRUCTIONS\n")
cat("1. Open the CSV in Excel. Copy the complete range A1:N13, including headers.\n")
cat("2. In the indication workbook, select the Data tab.\n")
cat("3. Clear the contents of Data!A5:N17, then paste VALUES into Data!A5.\n")
cat("4. Open claim_count_triangle.csv in Excel. Copy A1:O13, including headers.\n")
cat("5. Clear Data!A23:O35 and paste VALUES into Data!A23.\n")
cat("6. Open loss_valuation_summary.csv. Copy A1:D13, clear Data!A40:D52, and paste VALUES into Data!A40.\n")
cat("7. Review loss development. Enter the loss tail in M40 and cumulative LDFs in B48:M48.\n")
cat("8. Review quarterly frequency and severity in Trending and enter your retrospective and prospective trend selections.\n")
cat("9. Review the annual loss and claim count summaries on Summary.\n")
cat("\nNo development or trend assumptions are selected by this script.\n")
