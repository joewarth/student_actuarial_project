# Build the common feature-only quote key universe and inherited rating plan.
library(DBI)
library(RSQLite)
library(dplyr)

source("workflow.R")
source("04_class_evaluation/functions.R")
run <- load_run("04_class_evaluation")
ctx <- evaluation_inputs(run)
step <- "01_prepare_reference"
check <- evaluation_checks(run, step)

# Invalidate any old draft submission validation if the reference changes.
unlink(ctx$validated)
check(all(file.exists(c(ctx$scoring_db, ctx$incumbent_model, ctx$incumbent_helper))),
      "Finalized prospective database and incumbent artifacts exist")
expected_hash <- unname(tools::md5sum(ctx$scoring_db))
group_dbs <- file.path(ctx$class_folder, "groups", ctx$roster, "data", "evaluation.sqlite")
check(all(file.exists(group_dbs)) &&
        all(unname(tools::md5sum(group_dbs)) == expected_hash),
      "Every group has the identical finalized prospective database")
source(ctx$incumbent_helper)
incumbent <- readRDS(ctx$incumbent_model)
settings <- incumbent$training_parameters
check(settings$first_policy_year == 1L && settings$last_policy_year == 3L &&
        as.character(settings$loss_evaluation_date) == ctx$baseline_date,
      "Incumbent is the common frozen baseline rating plan")

# Run parameterized SQL from external scripts; no hidden truth is opened.
con <- dbConnect(SQLite(), ctx$scoring_db, flags = SQLITE_RO)
params <- list(first_policy_year = ctx$scoring_year, last_policy_year = ctx$scoring_year,
               loss_evaluation_date = ctx$expiration_date)
query <- function(filename) {
  sql <- paste(readLines(file.path(ctx$sql, filename), warn = FALSE), collapse = "\n")
  dbGetQuery(con, sql, params = params)
}
check(setequal(dbListTables(con), c("accounts", "policy_terms", "vehicles", "drivers", "driver_history")) &&
        !any(c("earned_exposure", "coverage_effective_date", "coverage_expiration_date") %in%
               dbListFields(con, "vehicles")),
      "Evaluation database contains no realized exposure or claim tables")
scope <- query("00_policy_year_scope.sql")
vehicles <- query("04_scoring_vehicle_policy.sql")
drivers <- query("02_driver_summary.sql")
dbDisconnect(con)
check(nrow(scope) == 1L && scope$policy_year == ctx$scoring_year &&
        scope$first_effective_date == ctx$effective_date &&
        scope$last_expiration_date == ctx$expiration_date,
      "Correct prospective policy year and scheduled dates")
check(nrow(vehicles) > 0L && !anyDuplicated(vehicles$vehicle_id) && !anyDuplicated(drivers$policy_id),
      "Vehicle and driver summary keys are unique")
features <- vehicles |>
  left_join(drivers, by = "policy_id", relationship = "many-to-one") |>
  arrange(vehicle_id)
check(nrow(features) == nrow(vehicles) && n_distinct(features$policy_id) == scope$policy_count &&
        all(!is.na(features$driver_count) & features$driver_count >= 1) &&
        all(features$effective_date == ctx$effective_date & features$expiration_date == ctx$expiration_date),
      "Prospective vehicle and policy scope reconciles")
scores <- score_incumbent(features, incumbent, ctx$incumbent_base_rate)
reference <- select(features, policy_id, vehicle_id, account_id, policy_year) |>
  mutate(incumbent_premium = round(scores$onlevel_incumbent_model_premium * 100) / 100)
check(!anyNA(reference) && !anyDuplicated(reference$vehicle_id) &&
        all(is.finite(reference$incumbent_premium) & reference$incumbent_premium > 0) &&
        sum(round(reference$incumbent_premium * 100)) <= 2^53,
      "All evaluation keys and inherited annual premiums are valid")
dir.create(dirname(ctx$reference), recursive = TRUE, showWarnings = FALSE)
saveRDS(list(scoring_year = ctx$scoring_year, incumbent_base_rate = ctx$incumbent_base_rate,
             source_hashes = source_hashes(ctx), reference = reference), ctx$reference)
record_step(run, paste0(step, ".R"), "PASS")
message("Evaluation reference: ", nrow(reference), " vehicles. No private outcomes accessed.")
