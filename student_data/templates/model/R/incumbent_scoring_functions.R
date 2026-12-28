# =============================================================================
# incumbent_scoring_functions.R
# Score the inherited OLS rating plan without refitting anything.
# This function can also score prospective, feature-only vehicle records.
# =============================================================================

score_incumbent <- function(data, model, base_rate) {
  require_true <- function(condition, message) {
    if (!isTRUE(condition)) stop(message, call. = FALSE)
  }

  require_true(length(base_rate) == 1L && is.finite(base_rate) && base_rate > 0,
               "The current annual base rate must be positive.")
  require_true(identical(model$target_definition, "ultimate_trended_pure_premium"),
               "Use the frozen incumbent fitted to ultimate, trended pure premium.")
  require_true(isTRUE(model$number_of_bands == 100L) &&
                 length(model$score_cutoffs) == 99L &&
                 all(is.finite(model$score_cutoffs)) &&
                 all(diff(model$score_cutoffs) > 0),
               "The inherited model must have 99 increasing score cutoffs.")

  bands <- model$band_factors
  require_true(nrow(bands) == 100L &&
                 setequal(bands$risk_band, seq_len(100L)) &&
                 all(is.finite(bands$model_risk_score_factor)) &&
                 all(bands$model_risk_score_factor > 0) &&
                 all(diff(bands$model_risk_score_factor[order(bands$risk_band)]) > 0),
               "The inherited model must have 100 positive, increasing factors.")

  # Use the original training-time feature definitions and imputation rules.
  required <- c(setdiff(model$rating_fields, "liability_package"),
                "bi_limit_per_person", "bi_limit_per_accident", "pd_limit")
  require_true(all(required %in% names(data)), "Required rating characteristics are missing.")
  require_true(nrow(data) > 0L, "No vehicles are available for scoring.")

  data$liability_package <- paste(data$bi_limit_per_person,
                                  data$bi_limit_per_accident,
                                  data$pd_limit, sep = "/")
  rating_data <- as.data.frame(data[model$rating_fields])
  rules <- model$preprocessing

  for (field in rules$numeric_fields) {
    x <- as.numeric(rating_data[[field]])
    x[is.na(x)] <- rules$numeric_medians[[field]]
    rating_data[[field]] <- x
  }

  for (field in rules$indicator_fields) {
    x <- as.numeric(rating_data[[field]])
    x[is.na(x)] <- rules$indicator_modes[[field]]
    rating_data[[field]] <- x
  }

  for (field in rules$categorical_fields) {
    x <- as.character(rating_data[[field]])
    levels <- rules$categorical_levels[[field]]
    x[is.na(x) | !x %in% levels] <- rules$categorical_modes[[field]]
    rating_data[[field]] <- factor(x, levels = levels)
  }

  require_true(!anyNA(rating_data), "Missing values remain after incumbent preprocessing.")

  score_matrix <- model.matrix(
    reformulate(model$rating_fields),
    data = rating_data,
    contrasts.arg = model$contrasts
  )
  require_true(nrow(score_matrix) == nrow(data) &&
                 identical(colnames(score_matrix), names(model$coefficients)),
               "The scoring matrix does not match the frozen model.")

  ols_score <- as.numeric(score_matrix %*% model$coefficients)
  require_true(all(is.finite(ols_score)), "Invalid incumbent OLS scores.")

  # Negative raw OLS scores are valid ranks. All actual premiums are positive.
  # These cutoffs and relativities are inherited; do not re-estimate them.
  risk_band <- cut(ols_score,
                   breaks = c(-Inf, model$score_cutoffs, Inf),
                   labels = FALSE,
                   right = TRUE)

  model_risk_score_factor <- bands$model_risk_score_factor[
    match(risk_band, bands$risk_band)
  ]

  onlevel_incumbent_model_premium <- base_rate * model_risk_score_factor
  require_true(all(is.finite(onlevel_incumbent_model_premium) &
                     onlevel_incumbent_model_premium > 0),
               "All quoted annual premiums must be finite and positive.")

  data.frame(
    ols_score = ols_score,
    risk_band = risk_band,
    model_risk_score_factor = model_risk_score_factor,
    onlevel_incumbent_model_premium = onlevel_incumbent_model_premium
  )
}
