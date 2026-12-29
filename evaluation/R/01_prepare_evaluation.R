# Prepare the common prospective evaluation key universe and inherited ratings.
# No private targets or observed Year 5 exposure are accessed here.
source("evaluation/R/00_config.R")
library(DBI)
library(RSQLite)
library(dplyr)

for (path in c(scoring_db, incumbent_path, incumbent_helper)) {
  check(file.exists(path), paste("Missing required instructor staging file:", path))
}
source(incumbent_helper)
incumbent <- readRDS(incumbent_path)
settings <- incumbent$training_parameters
check(isTRUE(settings$first_policy_year == 1L) &&
        isTRUE(settings$last_policy_year == 3L) &&
        isTRUE(as.character(settings$loss_evaluation_date) == "2024-12-31"),
      "The common incumbent must be the frozen Years 1-3 rating plan.")

pull <- function() {
  con <- dbConnect(SQLite(), scoring_db, flags = SQLITE_RO)
  on.exit(dbDisconnect(con), add = TRUE)
  check(setequal(dbListTables(con), c("accounts", "policy_terms", "vehicles",
                                     "drivers", "driver_history")) &&
          !any(c("earned_exposure", "coverage_expiration_date") %in% dbListFields(con, "vehicles")),
        "Use the feature-only Year 5 database.")
  params <- list(first_policy_year = scoring_year, last_policy_year = scoring_year,
                 loss_evaluation_date = scoring_expiration_date)
  run_query <- function(filename) {
    sql <- paste(readLines(file.path(sql_dir, filename), warn = FALSE), collapse = "\n")
    dbGetQuery(con, sql, params = params)
  }
  scope <- run_query("00_policy_year_scope.sql")
  check(nrow(scope) == 1L && scope$policy_year == scoring_year &&
          scope$first_effective_date == scoring_effective_date &&
          scope$last_expiration_date == scoring_expiration_date,
        "Wrong prospective policy year.")
  vehicles <- run_query("04_scoring_vehicle_policy.sql")
  drivers <- run_query("02_driver_summary.sql")
  check(nrow(vehicles) > 0L && !anyDuplicated(vehicles$vehicle_id) &&
          !anyDuplicated(drivers$policy_id), "Duplicate or empty evaluation feature keys.")
  result <- vehicles |>
    left_join(drivers, by = "policy_id", relationship = "many-to-one") |>
    arrange(vehicle_id)
  check(nrow(result) == nrow(vehicles) &&
          n_distinct(result$policy_id) == scope$policy_count &&
          all(!is.na(result$driver_count) & result$driver_count >= 1) &&
          all(result$effective_date == scoring_effective_date) &&
          all(result$expiration_date == scoring_expiration_date),
        "Year 5 vehicle or driver scope failed to reconcile.")
  result
}
features <- pull()
inc <- score_incumbent(features, incumbent, incumbent_base_rate)
reference <- select(features, policy_id, vehicle_id, account_id, policy_year) |>
  mutate(incumbent_premium = round(inc$onlevel_incumbent_model_premium * 100) / 100)
check(!anyNA(reference) && !anyDuplicated(reference$vehicle_id) &&
        all(is.finite(reference$incumbent_premium) & reference$incumbent_premium > 0) &&
        sum(round(reference$incumbent_premium * 100)) <= 2^53,
      "Invalid evaluation reference IDs or incumbent premiums.")
saveRDS(list(scoring_year = scoring_year, incumbent_base_rate = incumbent_base_rate,
             reference = reference,
             source_model_md5 = unname(tools::md5sum(incumbent_path)),
             source_db_md5 = unname(tools::md5sum(scoring_db))),
        reference_path)
# Optional to share: no predictions or targets, just the expected submission IDs.
template <- select(reference, policy_id, vehicle_id)
template$prediction <- NA_real_
write.csv(template, file.path(data_dir, "submission_template.csv"),
          row.names = FALSE, na = "")

cat("\n============================================================\n")
cat("YEAR 5 EVALUATION REFERENCE: VALIDATION PASSED\n")
cat("============================================================\n")
cat("Vehicle terms:", format(nrow(reference), big.mark = ","), "\n")
cat("Policies:", format(n_distinct(reference$policy_id), big.mark = ","), "\n")
cat("Accounts:", format(n_distinct(reference$account_id), big.mark = ","), "\n")
cat(sprintf("Incumbent annual base: $%.2f\n", incumbent_base_rate))
cat("Saved feature-only reference:", reference_path, "\n")
cat("Optional blank CSV template:", file.path(data_dir, "submission_template.csv"), "\n")
cat("No private evaluation outcomes were accessed.\n")
