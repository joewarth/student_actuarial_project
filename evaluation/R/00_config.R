# Run all scripts from the main capstone repository root.
# This is an instructor-only module; never copy it into student packages.

evaluation_dir <- "evaluation"
scoring_year <- 5L
scoring_effective_date <- "2026-01-01"
scoring_expiration_date <- "2026-12-31"

scoring_db <- file.path("student_data", "data", "sqlite", "common", "year5_features.sqlite")
incumbent_path <- file.path("student_data", "templates", "model", "incumbent",
                           "incumbent_ols_model.rds")
incumbent_helper <- file.path("student_data", "templates", "model", "R",
                             "incumbent_scoring_functions.R")
# Current frozen incumbent annual base rate. Its scale does not affect Gini,
# but it matters if the incumbent participates in the market.
incumbent_base_rate <- 700.00

# -------------------------------------------------------------------------
# Change to "live" only when genuine student submissions have arrived.
# Mock and real submissions/results are never mixed.
# -------------------------------------------------------------------------
submission_mode <- "mock"
# Optional: set the exact expected filenames WITHOUT .csv in live mode.
# E.g., expected_live_groups <- sprintf("group_%02d", 1:15)
expected_live_groups <- NULL

# Market settings (ratios expressed as decimals).
include_incumbent_in_market <- FALSE
expense_ratio <- 0.25
max_combined_ratio <- 1.10
min_market_share <- 0.01
min_combined_ratio <- NULL   # Disabled; set to 0.85 to activate optional floor.
tie_seed <- 20261229L
mock_seed <- 42029L

# Diagnostic warnings only; these do NOT disqualify a valid positive price.
warn_price_below <- 10
warn_price_above <- 10000

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}
check(submission_mode %in% c("mock", "live"), "Set submission_mode to mock or live.")
check(is.finite(incumbent_base_rate) && incumbent_base_rate > 0,
      "Incumbent base rate must be positive.")
check(is.finite(expense_ratio) && expense_ratio >= 0 && expense_ratio < 1,
      "Expense ratio must be between zero and one.")
check(is.finite(max_combined_ratio) && max_combined_ratio > expense_ratio,
      "Maximum combined ratio must exceed the expense ratio.")
check(is.finite(min_market_share) && min_market_share >= 0 && min_market_share <= 1,
      "Minimum market share must be between zero and one.")
check(is.null(min_combined_ratio) ||
        (length(min_combined_ratio) == 1L && is.finite(min_combined_ratio) &&
           min_combined_ratio >= expense_ratio && min_combined_ratio <= max_combined_ratio),
      "Optional minimum combined ratio must fall between expense ratio and maximum combined ratio.")

sql_dir <- file.path(evaluation_dir, "sql")
data_dir <- file.path(evaluation_dir, "data")
submission_dir <- file.path(evaluation_dir, "submissions", submission_mode)
mock_submission_dir <- file.path(evaluation_dir, "submissions", "mock")
output_dir <- file.path(evaluation_dir, "output", submission_mode)
reference_path <- file.path(data_dir, "year5_reference.rds")
validated_path <- file.path(output_dir, "validated_submissions.rds")
status_path <- file.path(output_dir, "submission_validation_status.txt")
for (path in c(data_dir, submission_dir, mock_submission_dir, output_dir)) {
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
}
