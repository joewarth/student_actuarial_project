# Reference only: fit the original incumbent to the frozen baseline.

library(dplyr)

input_path <- file.path("model", "output", "modeling_data.rds")
model_path <- file.path("model", "incumbent", "incumbent_ols_model.rds")
pricing_path <- file.path("model", "incumbent", "incumbent_pricing_exhibit.csv")

modeling_data <- readRDS(input_path)
settings <- attr(modeling_data, "query_parameters")
stopifnot(identical(as.integer(settings$first_policy_year), 1L),
          identical(as.integer(settings$last_policy_year), 3L),
          settings$loss_evaluation_date == "2024-12-31",
          all(modeling_data$earned_exposure > 0),
          !anyDuplicated(modeling_data[c("policy_id", "vehicle_id")]))

# 1. Explicitly select the incumbent rating characteristics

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

create_rating_data <- function(data) {
  data$liability_package <- paste(data$bi_limit_per_person,
                                  data$bi_limit_per_accident,
                                  data$pd_limit, sep = "/")
  as.data.frame(data[rating_fields])
}

rating_data <- create_rating_data(modeling_data)

# 2. Fit and retain simple missing-value rules

# Continuous/count variables: median of the baseline.
# Previously unseen categories at scoring time use the baseline modal level.

most_common <- function(x) {
  observed <- x[!is.na(x)]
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
    as.numeric(most_common(observed))
  }, numeric(1)),
  categorical_modes = vapply(rating_data[categorical_fields], most_common, character(1)),
  categorical_levels = lapply(rating_data[categorical_fields], function(x) {
    sort(unique(as.character(x[!is.na(x)])), method = "radix")
  })
)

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

  data
}

fit_data <- apply_preprocessing(rating_data, preprocessing)

# 3. Fit the OLS model

# The incumbent intentionally uses ordinary, unweighted least squares.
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

aliased_terms <- names(coefficients)[is.na(coefficients)]
if (length(aliased_terms)) {
  warning("Setting aliased coefficients to zero: ",
          paste(aliased_terms, collapse = ", "))
  coefficients[is.na(coefficients)] <- 0
}

score_matrix <- model.matrix(
  reformulate(rating_fields),
  data = fit_data,
  contrasts.arg = ols_fit$contrasts
)

stopifnot(identical(colnames(score_matrix), names(coefficients)))
ols_score <- as.numeric(score_matrix %*% coefficients)
rm(score_matrix)

# 4. Establish the 100 fixed risk bands

# The 99 internal cutoffs are fixed permanently for future scoring.

n_bands <- 100L
score_cutoffs <- as.numeric(quantile(
  ols_score,
  probs = seq_len(n_bands - 1L) / n_bands,
  type = 1,
  names = FALSE
))

stopifnot(length(unique(score_cutoffs)) == n_bands - 1L)
risk_band <- cut(
  ols_score,
  breaks = c(-Inf, score_cutoffs, Inf),
  labels = FALSE,
  right = TRUE
)

# 5. Create the risk-band exhibit and select formulaic risk factors

overall_reported_pure_premium <-
  sum(modeling_data$reported_incurred_loss) / sum(modeling_data$earned_exposure)
overall_actual_pure_premium <-
  sum(modeling_data$ultimate_trended_incurred_loss) / sum(modeling_data$earned_exposure)
overall_predicted_pure_premium <-
  weighted.mean(ols_score, modeling_data$earned_exposure)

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

#   raw_factor = exp(intercept + slope * z)
#   model_risk_score_factor = raw_factor / weighted.mean(raw_factor, exposure)

pricing_exhibit$normal_score <- qnorm((pricing_exhibit$risk_band - 0.5) / n_bands)

factor_fit <- lm(
  log(actual_loss_cost_relativity) ~ normal_score,
  data = pricing_exhibit,
  weights = earned_car_years
)

factor_coefficients <- coef(factor_fit)

raw_factor <- exp(as.numeric(predict(factor_fit, newdata = pricing_exhibit)))
normalization_constant <- weighted.mean(raw_factor, pricing_exhibit$earned_car_years)

pricing_exhibit$model_risk_score_factor <- raw_factor / normalization_constant
stopifnot(nrow(pricing_exhibit) == n_bands,
          all(diff(pricing_exhibit$model_risk_score_factor) > 0),
          all(pricing_exhibit$model_risk_score_factor > 0))

# 6. Save a compact, reusable representation of the incumbent

# Only scoring rules and coefficients are retained; no training records are stored.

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

message("Saved frozen incumbent: ", model_path)
message("Saved pricing exhibit: ", pricing_path)
