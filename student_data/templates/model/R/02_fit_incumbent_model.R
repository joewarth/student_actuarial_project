# =============================================================================
# 02_fit_incumbent_model.R
# Fit the deliberately simple incumbent OLS model on the common baseline.
#
# From the instructor's project root, after running script 01 for group_01:
# Rscript.exe -e "setwd('student_package/group_01'); source('model/R/02_fit_incumbent_model.R')"
#
# Do not change the experience period for this model. The incumbent is fixed
# to Policy Years 1-3 at the original December 31, 2024 valuation.
# =============================================================================

library(dplyr)

input_path <- file.path("model", "output", "modeling_data.rds")
model_path <- file.path("model", "output", "incumbent_ols_model.rds")
pricing_path <- file.path("model", "output", "incumbent_pricing_exhibit.csv")

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(message, call. = FALSE)
}

check(file.exists(input_path), "Run 01_prepare_model_data.R on the baseline first.")
# The exhibit is now generated entirely by this script. Existing generated
# outputs can be replaced. Protect any previously entered manual selections.
if (file.exists(pricing_path)) {
  previous_exhibit <- read.csv(pricing_path)
  if ("selected_risk_score_factor" %in% names(previous_exhibit)) {
    check(!any(!is.na(previous_exhibit$selected_risk_score_factor)),
          "Archive the previous pricing exhibit before replacing its manual selections.")
  }
}

modeling_data <- readRDS(input_path)
settings <- attr(modeling_data, "query_parameters")

check(!is.null(settings) &&
        isTRUE(settings$first_policy_year == 1L) &&
        isTRUE(settings$last_policy_year == 3L) &&
        identical(settings$loss_evaluation_date, "2024-12-31") &&
        setequal(modeling_data$policy_year, 1:3),
      "The incumbent must be fitted to Policy Years 1-3 valued at 2024-12-31.")
check(!anyDuplicated(modeling_data[c("policy_id", "vehicle_id")]),
      "Duplicate vehicle-policy terms.")
check(all(is.finite(modeling_data$earned_exposure) &
            modeling_data$earned_exposure > 0 &
            modeling_data$earned_exposure <= 1),
      "Invalid earned exposure.")
check(all(is.finite(modeling_data$reported_incurred_loss) &
            modeling_data$reported_incurred_loss >= 0),
      "Invalid reported incurred loss.")
check(identical(attr(modeling_data, "target_definition"), "ultimate_trended_pure_premium") &&
        is.data.frame(attr(modeling_data, "actuarial_factors")) &&
        all(c("ultimate_incurred_loss", "ultimate_trended_incurred_loss",
              "ultimate_trended_pure_premium") %in% names(modeling_data)),
      "Rebuild the baseline modeling dataset using completed actuarial selections.")
check(all(is.finite(modeling_data$ultimate_trended_incurred_loss) &
            modeling_data$ultimate_trended_incurred_loss >= 0) &&
        all(is.finite(modeling_data$ultimate_trended_pure_premium) &
            modeling_data$ultimate_trended_pure_premium >= 0) &&
        all(abs(modeling_data$ultimate_trended_pure_premium * modeling_data$earned_exposure -
                modeling_data$ultimate_trended_incurred_loss) < 0.005),
      "Invalid ultimate, trended modeling target.")

# =============================================================================
# 1. Explicitly select the incumbent rating characteristics
# =============================================================================

# Simple additive main effects only. No ZIP code, ID, policy year, prior
# account-level loss history, interactions, or nonlinear transformations.
# The component liability limits are combined into one categorical package.
# Neither realized exposure nor any current-term claim fields are predictors.

numeric_fields <- c(
  "avg_driver_age", "driver_count",
  "at_fault_accidents_3yr", "minor_violations_3yr", "major_violations_3yr",
  "vehicle_age", "vehicle_value", "annual_mileage", "credit_score"
)

indicator_fields <- c(
  "any_married_ind", "autopay_ind", "multi_policy_ind", "full_coverage_ind"
)

categorical_fields <- c(
  "body_type", "vehicle_use", "performance_class", "safety_class",
  "payment_plan", "liability_package"
)

rating_fields <- c(numeric_fields, indicator_fields, categorical_fields)

# The same feature construction is used on future scoring data.
create_rating_data <- function(data) {
  required <- c(setdiff(rating_fields, "liability_package"),
                "bi_limit_per_person", "bi_limit_per_accident", "pd_limit")
  check(all(required %in% names(data)), "Required rating characteristics are missing.")

  data$liability_package <- paste(data$bi_limit_per_person,
                                  data$bi_limit_per_accident,
                                  data$pd_limit, sep = "/")
  as.data.frame(data[rating_fields])
}

rating_data <- create_rating_data(modeling_data)

# =============================================================================
# 2. Fit and retain simple missing-value rules
# =============================================================================

# Continuous/count variables: median of the baseline.
# Binary indicators and categorical variables: most common baseline value.
# Previously unseen categories at scoring time use the baseline modal level.
# No missing records are removed. Original data remain unchanged.

most_common <- function(x) {
  observed <- x[!is.na(x)]
  check(length(observed) > 0L, "Cannot determine a mode from an entirely missing field.")
  counts <- table(observed)
  names(counts)[which.max(counts)]
}

preprocessing <- list(
  numeric_fields = numeric_fields,
  indicator_fields = indicator_fields,
  categorical_fields = categorical_fields,
  numeric_medians = vapply(rating_data[numeric_fields], function(x) {
    median(as.numeric(x), na.rm = TRUE)
  }, numeric(1)),
  indicator_modes = vapply(rating_data[indicator_fields], function(x) {
    observed <- as.numeric(x)
    check(all(is.na(observed) | observed %in% c(0, 1)), "Invalid binary indicator.")
    as.numeric(most_common(observed))
  }, numeric(1)),
  categorical_modes = vapply(rating_data[categorical_fields], most_common, character(1)),
  categorical_levels = lapply(rating_data[categorical_fields], function(x) {
    sort(unique(as.character(x[!is.na(x)])), method = "radix")
  })
)

check(all(is.finite(preprocessing$numeric_medians)), "Invalid numeric imputation values.")
check(all(lengths(preprocessing$categorical_levels) >= 2L),
      "An incumbent categorical predictor has fewer than two observed levels.")

apply_preprocessing <- function(data, rules) {
  for (field in rules$numeric_fields) {
    x <- as.numeric(data[[field]])
    x[is.na(x)] <- rules$numeric_medians[[field]]
    data[[field]] <- x
  }

  for (field in rules$indicator_fields) {
    x <- as.numeric(data[[field]])
    x[is.na(x)] <- rules$indicator_modes[[field]]
    data[[field]] <- x
  }

  for (field in rules$categorical_fields) {
    x <- as.character(data[[field]])
    levels <- rules$categorical_levels[[field]]
    x[is.na(x) | !x %in% levels] <- rules$categorical_modes[[field]]
    data[[field]] <- factor(x, levels = levels)
  }

  check(!anyNA(data), "Missing values remain after incumbent preprocessing.")
  data
}

fit_data <- apply_preprocessing(rating_data, preprocessing)

# =============================================================================
# 3. Fit the OLS model
# =============================================================================

# The incumbent intentionally uses ordinary, unweighted least squares.
# The target is ultimate, prospectively trended incurred loss per earned car-year.
# Overall rate-level calibration comes later.
# Large losses and short-exposure terms are retained without capping.
# Negative predictions are permitted for ranking; they are not quoted premiums.

fit_data$ultimate_trended_pure_premium <- modeling_data$ultimate_trended_pure_premium

model_formula <- reformulate(rating_fields, response = "ultimate_trended_pure_premium")

ols_fit <- lm(
  model_formula,
  data = fit_data,
  na.action = na.fail,
  contrasts = setNames(
    lapply(categorical_fields, function(x) "contr.treatment"),
    categorical_fields
  ),
  model = FALSE, x = FALSE, y = FALSE, qr = FALSE
)

coefficients <- coef(ols_fit)

# Preserve zero coefficients for any exactly redundant terms.
# This reproduces the fitted scores on the baseline.
aliased_terms <- names(coefficients)[is.na(coefficients)]
if (length(aliased_terms)) {
  warning("Setting aliased coefficients to zero: ",
          paste(aliased_terms, collapse = ", "))
  coefficients[is.na(coefficients)] <- 0
}

# Use the saved-model scoring calculation for the baseline as well.
# This makes the fixed band boundaries reproducible when scoring new data.
score_matrix <- model.matrix(
  reformulate(rating_fields),
  data = fit_data,
  contrasts.arg = ols_fit$contrasts
)
check(identical(colnames(score_matrix), names(coefficients)),
      "Scoring design matrix does not match the original coefficient order.")

ols_score <- as.numeric(score_matrix %*% coefficients)
check(length(ols_score) == nrow(modeling_data) && all(is.finite(ols_score)),
      "Invalid incumbent model predictions.")
check(max(abs(ols_score - as.numeric(fitted(ols_fit)))) < 1e-5,
      "Stored coefficients do not reproduce the original fitted OLS values.")
rm(score_matrix)

# =============================================================================
# 4. Establish the 100 fixed risk bands
# =============================================================================

# Each band contains approximately 1% of the original baseline vehicle terms.
# Tied scores stay together (a score must map to exactly one band).
# The 99 internal cutoffs are fixed permanently for future scoring.
# Band 1: score <= first cutoff; band 100: score > last cutoff.

n_bands <- 100L
score_cutoffs <- as.numeric(quantile(
  ols_score,
  probs = seq_len(n_bands - 1L) / n_bands,
  type = 1,
  names = FALSE
))

check(length(unique(score_cutoffs)) == n_bands - 1L,
      "Tied quantile cutoffs prevent creating 100 distinct score bands.")

risk_band <- cut(
  ols_score,
  breaks = c(-Inf, score_cutoffs, Inf),
  labels = FALSE,
  right = TRUE
)

check(setequal(risk_band, seq_len(n_bands)), "Not all 100 risk bands are populated.")

# =============================================================================
# 5. Create the risk-band exhibit and select formulaic risk factors
# =============================================================================

# Predicted and observed pure premiums here are exposure-weighted within
# each band, despite the deliberately unweighted OLS fitting procedure.
#
# The selected factor is a dimensionless multiplier, not a dollar premium.
# Final premium = actuarially selected base rate * model_risk_score_factor.
# Actual loss-cost relativity is measured against overall baseline pure premium.

overall_reported_pure_premium <-
  sum(modeling_data$reported_incurred_loss) / sum(modeling_data$earned_exposure)
overall_actual_pure_premium <-
  sum(modeling_data$ultimate_trended_incurred_loss) / sum(modeling_data$earned_exposure)
overall_predicted_pure_premium <-
  weighted.mean(ols_score, modeling_data$earned_exposure)

check(overall_actual_pure_premium > 0, "Baseline pure premium must be positive.")
check(overall_predicted_pure_premium > 0, "Mean OLS score must be positive to exhibit score relativities.")

pricing_exhibit <- modeling_data |>
  transmute(
    risk_band = risk_band,
    earned_exposure,
    reported_claim_count,
    reported_incurred_loss,
    ultimate_incurred_loss,
    ultimate_trended_incurred_loss,
    ols_score = ols_score
  ) |>
  group_by(risk_band) |>
  summarise(
    vehicle_terms = n(),
    earned_car_years = sum(earned_exposure),
    reported_claims = sum(reported_claim_count),
    reported_incurred_loss = sum(reported_incurred_loss),
    ultimate_incurred_loss = sum(ultimate_incurred_loss),
    ultimate_trended_incurred_loss = sum(ultimate_trended_incurred_loss),
    reported_frequency = reported_claims / earned_car_years,
    reported_severity = if_else(reported_claims > 0,
                                reported_incurred_loss / reported_claims,
                                NA_real_),
    reported_pure_premium = reported_incurred_loss / earned_car_years,
    actual_pure_premium = ultimate_trended_incurred_loss / earned_car_years,
    predicted_pure_premium = sum(ols_score * earned_exposure) / earned_car_years,
    .groups = "drop"
  ) |>
  arrange(risk_band) |>
  mutate(
    # Blank boundary means the lowest/highest band is open-ended.
    lower_score_cutoff = c(NA_real_, score_cutoffs),
    upper_score_cutoff = c(score_cutoffs, NA_real_),
    actual_loss_cost_relativity = actual_pure_premium / overall_actual_pure_premium,
    ols_score_relativity = predicted_pure_premium / overall_predicted_pure_premium
  ) |>
  select(risk_band, lower_score_cutoff, upper_score_cutoff, everything())

check(nrow(pricing_exhibit) == n_bands &&
        sum(pricing_exhibit$vehicle_terms) == nrow(modeling_data),
      "Risk bands do not reconcile to the original vehicle population.")
check(abs(sum(pricing_exhibit$earned_car_years) -
            sum(modeling_data$earned_exposure)) < 0.005,
      "Risk-band exposure does not reconcile.")
check(sum(pricing_exhibit$reported_claims) ==
        sum(modeling_data$reported_claim_count),
      "Risk-band claim counts do not reconcile.")
check(abs(sum(pricing_exhibit$reported_incurred_loss) -
            sum(modeling_data$reported_incurred_loss)) < 0.005,
      "Risk-band reported losses do not reconcile.")
check(abs(sum(pricing_exhibit$ultimate_incurred_loss) -
            sum(modeling_data$ultimate_incurred_loss)) < 0.01 &&
        abs(sum(pricing_exhibit$ultimate_trended_incurred_loss) -
            sum(modeling_data$ultimate_trended_incurred_loss)) < 0.01,
      "Risk-band ultimate and trended loss amounts do not reconcile.")
check(abs(weighted.mean(pricing_exhibit$actual_loss_cost_relativity,
                        pricing_exhibit$earned_car_years) - 1) < 1e-10,
      "Observed loss-cost relativities do not average to 1.00.")

# Smooth the observed relativities with a simple log-linear curve. Convert
# each band midpoint to a standard-normal quantile so the tails can change
# more rapidly than the middle, while preserving the original OLS ranking.
#
#   z = qnorm((risk_band - 0.5) / 100)
#   raw_factor = exp(intercept + slope * z)
#   model_risk_score_factor = raw_factor / weighted.mean(raw_factor, exposure)
#
# Estimate the curve from the original baseline only. Do not use negative
# OLS scores as price relativities or refit the curve on later policy years.

check(all(is.finite(pricing_exhibit$actual_loss_cost_relativity) &
            pricing_exhibit$actual_loss_cost_relativity > 0),
      "All observed band relativities must be positive for the log-linear curve.")

pricing_exhibit$normal_score <- qnorm((pricing_exhibit$risk_band - 0.5) / n_bands)

factor_fit <- lm(
  log(actual_loss_cost_relativity) ~ normal_score,
  data = pricing_exhibit,
  weights = earned_car_years
)

factor_coefficients <- coef(factor_fit)
check(all(is.finite(factor_coefficients)) &&
        factor_coefficients[["normal_score"]] > 0,
      "The selected smoothing curve must increase with risk band.")

raw_factor <- exp(as.numeric(predict(factor_fit, newdata = pricing_exhibit)))
normalization_constant <- weighted.mean(raw_factor, pricing_exhibit$earned_car_years)

pricing_exhibit$model_risk_score_factor <- raw_factor / normalization_constant

check(all(is.finite(pricing_exhibit$model_risk_score_factor)) &&
        all(pricing_exhibit$model_risk_score_factor > 0) &&
        all(diff(pricing_exhibit$model_risk_score_factor) > 0),
      "The rating plan must contain 100 distinct, positive, increasing factors.")
check(abs(weighted.mean(pricing_exhibit$model_risk_score_factor,
                        pricing_exhibit$earned_car_years) - 1) < 1e-10,
      "The selected factors do not average to 1.00 on the baseline portfolio.")

# =============================================================================
# 6. Save a compact, reusable representation of the incumbent
# =============================================================================

# Store the formula, coefficients, preprocessing, band cutoffs and final
# normalized factors, rather than a full lm object containing hundreds of
# thousands of residuals or fitted values. No training records are stored.

incumbent_model <- list(
  model_type = "Ordinary least squares",
  training_parameters = settings,
  formula = paste(deparse(model_formula, width.cutoff = 500L), collapse = " "),
  rating_fields = rating_fields,
  coefficients = coefficients,
  contrasts = ols_fit$contrasts,
  preprocessing = preprocessing,
  score_cutoffs = score_cutoffs,
  number_of_bands = n_bands,
  band_factors = data.frame(
    risk_band = pricing_exhibit$risk_band,
    model_risk_score_factor = pricing_exhibit$model_risk_score_factor
  ),
  factor_curve = list(
    method = "Exposure-weighted log-linear fit to normal-score band midpoints",
    coefficients = factor_coefficients,
    normalization_constant = normalization_constant,
    reference_period = settings
  ),
  target_definition = "ultimate_trended_pure_premium",
  baseline_reported_pure_premium = overall_reported_pure_premium,
  baseline_ultimate_trended_pure_premium = overall_actual_pure_premium,
  actuarial_factors = attr(modeling_data, "actuarial_factors"),
  training_vehicle_terms = nrow(modeling_data),
  aliased_terms = aliased_terms
)

dir.create(dirname(model_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(incumbent_model, model_path)
write.csv(pricing_exhibit, pricing_path, row.names = FALSE, na = "")

# =============================================================================
# 7. Diagnostics
# =============================================================================

cat("\n============================================================\n")
cat("INCUMBENT OLS MODEL: VALIDATION PASSED\n")
cat("============================================================\n")
cat("Training terms:", format(nrow(modeling_data), big.mark = ","), "\n")
cat("Risk bands:", nrow(pricing_exhibit), "\n")
cat("OLS coefficients:", length(coefficients), "\n")
cat("Aliased terms:", length(aliased_terms), "\n")
cat("Negative OLS scores:", sum(ols_score < 0), "\n")
cat("Reported overall pure premium:", round(overall_reported_pure_premium, 2), "\n")
cat("Actual ultimate, trended pure premium:", round(overall_actual_pure_premium, 2), "\n")
cat("Exposure-weighted mean OLS score:",
    round(overall_predicted_pure_premium, 2), "\n")
cat("Smallest / largest band sizes:",
    min(pricing_exhibit$vehicle_terms), "/", max(pricing_exhibit$vehicle_terms), "\n")

print(as.data.frame(pricing_exhibit[c(1:5, 96:100),
                                  c("risk_band", "vehicle_terms", "earned_car_years",
                                    "reported_claims", "reported_pure_premium",
                                    "actual_pure_premium",
                                    "predicted_pure_premium",
                                    "actual_loss_cost_relativity",
                                    "model_risk_score_factor")]),
      row.names = FALSE)

cat("\nSaved model:", normalizePath(model_path, winslash = "/"), "\n")
cat("Model size (MiB):", round(file.info(model_path)$size / 1024^2, 3), "\n")
cat("Saved pricing exhibit:", normalizePath(pricing_path, winslash = "/"), "\n")
cat("\nFactor range:", round(min(pricing_exhibit$model_risk_score_factor), 4),
    "to", round(max(pricing_exhibit$model_risk_score_factor), 4), "\n")
cat("Exposure-weighted mean factor:",
    format(weighted.mean(pricing_exhibit$model_risk_score_factor,
                         pricing_exhibit$earned_car_years), digits = 10), "\n")
cat("Final premium = actuarially selected base rate * model_risk_score_factor.\n")
cat("Factors are normalized on the original baseline portfolio. The base rate is not yet selected.\n")
