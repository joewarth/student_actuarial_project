# =============================================================================
# Build an instructor-only proxy student's training and scoring datasets.
# Run from the main repository root. All inputs are student-accessible data.
# This script NEVER reads simulation files or Year 5 outcomes.
# =============================================================================

source("instructor_validation/R/00_config.R")
library(DBI)
library(RSQLite)
library(dplyr)
source(file.path(project_dir, "R", "acs_features.R"))

for (path in c(history_db, scoring_db, incumbent_path, incumbent_helper)) {
  check(file.exists(path), paste("Missing student package input:", path))
}

source(incumbent_helper)
incumbent <- readRDS(incumbent_path)
check(identical(as.integer(incumbent$training_parameters$first_policy_year), 1L) &&
        identical(as.integer(incumbent$training_parameters$last_policy_year), 3L) &&
        as.character(incumbent$training_parameters$loss_evaluation_date) == "2024-12-31",
      "Use the original frozen Years 1-3 incumbent.")

run_query <- function(con, filename, params) {
  path <- file.path(sql_dir, filename)
  dbGetQuery(con, paste(readLines(path, warn = FALSE), collapse = "\n"),
             params = params)
}

pull_terms <- function(con, years, cutoff, historical) {
  params <- list(first_policy_year = min(years), last_policy_year = max(years),
                 loss_evaluation_date = cutoff)
  scope <- run_query(con, "00_policy_year_scope.sql", params)
  check(identical(as.integer(scope$policy_year), as.integer(years)) &&
          tail(scope$last_expiration_date, 1L) == cutoff,
        "Unexpected historical or prospective scope.")
  vehicles <- run_query(con, if (historical) "01_vehicle_policy.sql" else
                       "04_scoring_vehicle_policy.sql", params)
  drivers <- run_query(con, "02_driver_summary.sql", params)
  driver_more <- run_query(con, "05_driver_extras.sql", params)
  check(!anyDuplicated(vehicles[c("policy_id","vehicle_id")]) &&
          !anyDuplicated(drivers$policy_id) && !anyDuplicated(driver_more$policy_id),
        "Duplicate feature keys.")
  result <- vehicles |>
    left_join(drivers, by = "policy_id", relationship = "many-to-one") |>
    left_join(driver_more, by = "policy_id", relationship = "many-to-one") |>
    group_by(policy_id) |>
    mutate(vehicle_count = n(),
           driver_vehicle_ratio = driver_count / vehicle_count) |>
    ungroup() |>
    mutate(driver_age_sd = sqrt(pmax(0, mean_squared_driver_age - avg_driver_age^2))) |>
    select(-mean_squared_driver_age)
  check(nrow(result) == nrow(vehicles) &&
          n_distinct(result$policy_id) == sum(scope$policy_count) &&
          all(!is.na(result$driver_count) & result$driver_count >= 1),
        "Feature grain or required driver summary is invalid.")

  if (historical) {
    raw_loss <- run_query(con, "03_vehicle_losses.sql", params)
    losses <- raw_loss |>
      group_by(policy_id, vehicle_id) |>
      summarise(reported_claim_count = sum(reported_claim_count),
                reported_incurred_loss = sum(reported_incurred_loss), .groups = "drop")
    result <- result |>
      left_join(losses, by = c("policy_id", "vehicle_id"), relationship = "one-to-one") |>
      mutate(reported_claim_count = coalesce(reported_claim_count, 0L),
             reported_incurred_loss = coalesce(reported_incurred_loss, 0),
             target = reported_incurred_loss / earned_exposure)
    check(all(is.finite(result$earned_exposure) & result$earned_exposure > 0 &
                result$earned_exposure <= 1) &&
            all(is.finite(result$target) & result$target >= 0) &&
            abs(sum(result$reported_incurred_loss) - sum(raw_loss$reported_incurred_loss)) < 0.02 &&
            sum(result$reported_claim_count) == sum(raw_loss$reported_claim_count),
          "Observed loss and exposure target validation failed.")
  }
  result
}

# Prior-account and vehicle experience from only sample history available
# BEFORE the current term began. No known history is distinguished from
# claims-free history through the prior earned exposure features.
add_prior_experience <- function(terms, history_con) {
  terms_by_year <- split(terms, terms$policy_year)
  bind_rows(lapply(terms_by_year, function(t) {
    inception <- unique(t$effective_date)
    check(length(inception) == 1L, "Expected annual terms at January 1.")
    prior <- run_query(history_con, "06_prior_experience.sql",
                       list(inception_date = as.character(inception)))
    if (nrow(prior) > 0L) {
      check(!anyDuplicated(prior[c("policy_id","vehicle_id")]) &&
              all(prior$prior_incurred >= 0) && all(prior$earned_exposure > 0),
            "Invalid prior loss history.")
    }
    account <- prior |>
      group_by(account_id) |>
      summarise(prior_account_exposure = sum(earned_exposure),
                prior_account_claim_count = sum(prior_claims),
                prior_account_incurred = sum(prior_incurred), .groups = "drop")
    vehicle <- prior |>
      group_by(vehicle_id) |>
      summarise(prior_vehicle_exposure = sum(earned_exposure),
                prior_vehicle_claim_count = sum(prior_claims),
                prior_vehicle_incurred = sum(prior_incurred), .groups = "drop")
    t |>
      left_join(account, by = "account_id", relationship = "many-to-one") |>
      left_join(vehicle, by = "vehicle_id", relationship = "many-to-one") |>
      mutate(across(starts_with("prior_"), ~ as.numeric(coalesce(.x, 0))))
  }))
}

pull_all <- function() {
  h <- dbConnect(SQLite(), history_db, flags = SQLITE_RO)
  on.exit(dbDisconnect(h), add = TRUE)
  s <- dbConnect(SQLite(), scoring_db, flags = SQLITE_RO)
  on.exit(dbDisconnect(s), add = TRUE)
  check(setequal(dbListTables(s),
                 c("accounts", "policy_terms", "vehicles", "drivers", "driver_history")) &&
          !any(c("coverage_expiration_date", "earned_exposure") %in% dbListFields(s, "vehicles")),
        "Year 5 must be a prospective feature-only database.")

  train <- pull_terms(h, train_years, valuation_date, TRUE)
  score <- pull_terms(s, scoring_year, scoring_term_end, FALSE)
  check(!anyDuplicated(score$vehicle_id), "Year 5 vehicle IDs are not unique.")
  train <- add_prior_experience(train, h)
  score <- add_prior_experience(score, h)
  check(all(train$prior_account_exposure[train$policy_year == 1L] == 0) &&
          all(train$prior_vehicle_exposure[train$policy_year == 1L] == 0),
        "Year 1 cannot have observed prior sample experience.")
  list(train = arrange(train, policy_year, account_id, policy_id, vehicle_id),
       score = arrange(score, vehicle_id))
}

pulls <- pull_all()
train <- pulls$train
score <- pulls$score
rm(pulls)

# Reuse the existing, exact incumbent scoring functions and original feature
# definitions. Incumbent predictions serve ONLY as the comparison reference.
train$incumbent_premium <- score_incumbent(train, incumbent, incumbent_base_rate)$onlevel_incumbent_model_premium
score$incumbent_premium <- score_incumbent(score, incumbent, incumbent_base_rate)$onlevel_incumbent_model_premium

acs <- get_zcta_features(c(train$zip_code, score$zip_code), acs_year, cache_dir)
train <- left_join(train, acs, by = "zip_code", relationship = "many-to-one")
score <- left_join(score, acs, by = "zip_code", relationship = "many-to-one")

# Explicit whitelist: IDs, policy-year, dates, exposure, contemporaneous loss,
# and incumbent output are not predictors. All student-visible rating fields
# and derived prior experience are used, plus public ACS geodemographics.
rating_features <- c(
  "credit_score", "payment_plan", "autopay_ind", "multi_policy_ind",
  "bi_limit_per_person", "bi_limit_per_accident", "pd_limit",
  "vehicle_age", "vehicle_value", "body_type", "annual_mileage", "vehicle_use",
  "performance_class", "safety_class", "zip_code", "full_coverage_ind",
  "driver_count", "avg_driver_age", "at_fault_accidents_3yr",
  "minor_violations_3yr", "major_violations_3yr", "any_married_ind",
  "min_driver_age", "max_driver_age", "driver_age_sd", "share_drivers_under25",
  "share_drivers_70plus", "share_known_married", "share_marital_missing",
  "max_driver_accidents", "max_driver_minor_violations", "max_driver_major_violations",
  "drivers_with_accidents", "drivers_with_minor_violations", "drivers_with_major_violations",
  "vehicle_count", "driver_vehicle_ratio",
  "prior_account_exposure", "prior_account_claim_count", "prior_account_incurred",
  "prior_vehicle_exposure", "prior_vehicle_claim_count", "prior_vehicle_incurred"
)
feature_names <- c(rating_features, setdiff(names(acs), "zip_code"))
categorical_features <- c("payment_plan", "body_type", "vehicle_use",
                          "performance_class", "safety_class", "zip_code")

check(all(feature_names %in% names(train)) && all(feature_names %in% names(score)),
      "Some training or scoring rating fields are missing.")
check(!anyDuplicated(feature_names), "Duplicate model features.")
check(!anyDuplicated(train[c("policy_id","vehicle_id")]) &&
        !anyDuplicated(score$vehicle_id), "Feature joins changed the model grain.")

# Retain only necessary metadata and explicit predictors in the saved artifacts.
# Score features contain no observed Year 5 outcomes.
ids <- c("account_id", "policy_id", "vehicle_id", "policy_year")
train <- select(train, all_of(c(ids, feature_names, "earned_exposure",
                  "reported_claim_count", "reported_incurred_loss", "target",
                  "incumbent_premium")))
score <- select(score, all_of(c(ids, feature_names, "incumbent_premium")))

# Stable categorical encoding: derive levels from training features only;
# scoring-only unseen categories become missing, not arbitrary numeric codes.
factor_levels <- lapply(train[categorical_features], function(x) sort(unique(x[!is.na(x)])))
for (field in categorical_features) {
  train[[field]] <- factor(train[[field]], levels = factor_levels[[field]])
  score[[field]] <- factor(score[[field]], levels = factor_levels[[field]])
}
for (field in setdiff(feature_names, categorical_features)) {
  train[[field]] <- as.numeric(train[[field]])
  score[[field]] <- as.numeric(score[[field]])
  check(all(is.na(train[[field]]) | is.finite(train[[field]])) &&
          all(is.na(score[[field]]) | is.finite(score[[field]])),
        paste("Nonfinite predictor:", field))
}

saveRDS(list(group_id = group_id, valuation_date = valuation_date,
             feature_names = feature_names, categorical_features = categorical_features,
             factor_levels = factor_levels, acs_year = acs_year),
        file.path(output_dir, "feature_spec.rds"))
saveRDS(train, file.path(output_dir, "training_data.rds"))
saveRDS(score, file.path(output_dir, "scoring_features.rds"))

annual <- train |>
  group_by(policy_year) |>
  summarise(accounts = n_distinct(account_id), vehicle_terms = n(),
            earned_car_years = sum(earned_exposure), reported_claims = sum(reported_claim_count),
            incurred_loss = sum(reported_incurred_loss),
            pure_premium = incurred_loss / earned_car_years, .groups = "drop")
write.csv(annual, file.path(output_dir, "training_summary.csv"), row.names = FALSE)
missing <- data.frame(feature = feature_names,
                      train_missing = vapply(train[feature_names], function(x) mean(is.na(x)), numeric(1)),
                      score_missing = vapply(score[feature_names], function(x) mean(is.na(x)), numeric(1)))
write.csv(missing, file.path(output_dir, "predictor_missingness.csv"), row.names = FALSE)

cat("\n============================================================\n")
cat("INSTRUCTOR STUDENT-PROXY DATA: VALIDATION PASSED\n")
cat("============================================================\n")
cat("Group:", group_id, "| Valuation:", valuation_date, "\n")
print(annual, width = Inf)
cat("Training vehicle terms:", format(nrow(train), big.mark = ","), "\n")
cat("Year 5 feature-only vehicles:", format(nrow(score), big.mark = ","), "\n")
cat("Predictors:", length(feature_names), "| ACS ZCTA estimates:", acs_year, "\n")
cat("Missing ACS population:", sum(is.na(acs$acs_population)), "/", nrow(acs), "ZCTAs\n")
cat("Private output directory:", normalizePath(output_dir, winslash = "/"), "\n")
