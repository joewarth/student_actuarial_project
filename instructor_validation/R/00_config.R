# Instructor only. Run all scripts from the main capstone repository root.
# Do not put this folder in student_data/templates or student_package.

group_id <- "group_01"
project_dir <- "instructor_validation"
group_dir <- file.path("student_package", group_id)
sql_dir <- file.path(project_dir, "sql")
cache_dir <- file.path(project_dir, "cache")
output_dir <- file.path(project_dir, "output", group_id)

history_db <- file.path(group_dir, "data", "history.sqlite")
scoring_db <- file.path(group_dir, "data", "year5_features.sqlite")
incumbent_path <- file.path(group_dir, "model", "incumbent", "incumbent_ols_model.rds")
incumbent_helper <- file.path(group_dir, "model", "R", "incumbent_scoring_functions.R")

train_years <- 1:4
valuation_date <- "2025-12-31"
scoring_year <- 5L
scoring_term_end <- "2026-12-31"
acs_year <- 2024L

# Any positive fixed base rate gives exactly the same ordered Gini.
# 700 is the current inherited rating-plan base, not a new indication.
incumbent_base_rate <- 700

seed <- 42029L
n_folds <- 5L
n_trials <- 20L
n_threads <- 6L

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
