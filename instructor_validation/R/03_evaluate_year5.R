# =============================================================================
# Final, instructor-only holdout evaluation.
# This is the ONLY script allowed to access the Year 5 outcome file.
# Do not use these results to select Optuna hyperparameters.
# =============================================================================

source("instructor_validation/R/00_config.R")
source(file.path(project_dir, "R", "gini_functions.R"))
library(dplyr)

truth_path <- file.path("student_data", "data", "private", "year5_evaluation_truth.rds")
pred_path <- file.path(output_dir, "year5_predictions.csv")
check(file.exists(truth_path) && file.exists(pred_path),
      "Run the student-proxy training and scoring workflow first.")

meta <- readRDS(file.path(output_dir, "fitted_model_metadata.rds"))
check(identical(meta$group_id, group_id) &&
        identical(meta$valuation_date, valuation_date), "Wrong fitted model metadata.")
truth <- readRDS(truth_path)
pred <- read.csv(pred_path,
                 colClasses = c(vehicle_id = "character", policy_id = "character",
                                account_id = "character", policy_year = "integer",
                                incumbent_premium = "numeric", challenger_pp = "numeric"))
keys <- c("vehicle_id", "policy_id", "account_id", "policy_year")
truth_fields <- c(keys, "earned_exposure", "ultimate_loss")
check(all(truth_fields %in% names(truth)) && all(keys %in% names(pred)) &&
        !anyDuplicated(truth$vehicle_id) && !anyDuplicated(pred$vehicle_id) &&
        all(truth$policy_year == scoring_year) && all(pred$policy_year == scoring_year),
      "Evaluation and submission IDs or fields are invalid.")

results <- pred |>
  inner_join(select(truth, all_of(truth_fields)), by = keys, relationship = "one-to-one")
check(nrow(results) == nrow(pred) && nrow(results) == nrow(truth),
      "The prediction file must match every private Year 5 vehicle exactly once.")
check(all(is.finite(results$ultimate_loss) & results$ultimate_loss >= 0) &&
        all(is.finite(results$earned_exposure) & results$earned_exposure > 0 &
              results$earned_exposure <= 1) &&
        all(is.finite(results$incumbent_premium) & results$incumbent_premium > 0) &&
        all(is.finite(results$challenger_pp) & results$challenger_pp > 0),
      "Invalid holdout losses, exposures or predictions.")

loss <- results$ultimate_loss
e <- results$earned_exposure
inc <- results$incumbent_premium
xgb <- results$challenger_pp

gini_inc <- absolute_gini(loss, e, inc)
gini_xgb <- absolute_gini(loss, e, xgb)
gini_ordered <- ordered_gini(loss, e, xgb, inc)
gini_reverse <- ordered_gini(loss, e, inc, xgb)

summary <- data.frame(
  group = group_id,
  vehicle_terms = nrow(results),
  earned_car_years = sum(e),
  actual_ultimate_loss = sum(loss),
  actual_ultimate_pure_premium = sum(loss) / sum(e),
  mean_cv_ordered_gini = meta$best_cv_gini,
  absolute_incumbent_gini = gini_inc,
  absolute_challenger_gini = gini_xgb,
  absolute_gini_improvement = gini_xgb - gini_inc,
  challenger_vs_incumbent_ordered_gini = gini_ordered,
  incumbent_vs_challenger_ordered_gini = gini_reverse
)
write.csv(summary, file.path(output_dir, "year5_gini_summary.csv"), row.names = FALSE)

# Double-lift diagnostic: sort by the annual challenger/incumbent relativity.
# Equal-count buckets, and use earned exposure to calculate actual loss rates.
# This illustrates discrimination only, not the proposed price level.
lift <- results |>
  mutate(relative_score = challenger_pp / incumbent_premium,
         band = ntile(relative_score, 10L)) |>
  group_by(band) |>
  summarise(
    vehicle_terms = n(),
    earned_car_years = sum(earned_exposure),
    ultimate_loss = sum(ultimate_loss),
    actual_pp = ultimate_loss / earned_car_years,
    incumbent_avg = weighted.mean(incumbent_premium, earned_exposure),
    challenger_avg = weighted.mean(challenger_pp, earned_exposure),
    relative_score = challenger_avg / incumbent_avg,
    actual_to_incumbent = actual_pp / incumbent_avg,
    .groups = "drop"
  )
write.csv(lift, file.path(output_dir, "year5_double_lift.csv"), row.names = FALSE)

cat("\n============================================================\n")
cat("FINAL YEAR 5 HOLDOUT: SYNTHETIC REPRODUCIBILITY TEST\n")
cat("============================================================\n")
cat("Group:", group_id, "\n")
cat("Vehicle terms:", format(nrow(results), big.mark = ","), "\n")
cat(sprintf("Mean CV ordered Gini:            %.5f\n", meta$best_cv_gini))
cat(sprintf("Incumbent absolute Gini:         %.5f\n", gini_inc))
cat(sprintf("Challenger absolute Gini:        %.5f\n", gini_xgb))
cat(sprintf("Difference in absolute Ginis:   %+.5f\n", gini_xgb - gini_inc))
cat(sprintf("Challenger vs incumbent Gini:    %.5f\n", gini_ordered))
cat(sprintf("Incumbent vs challenger Gini:    %.5f\n", gini_reverse))
cat("\nOrdered Gini is the requested primary test (not the difference in absolute Ginis).\n")
print(lift, width = Inf)
cat("\nSaved evaluation exhibits to:", normalizePath(output_dir, winslash = "/"), "\n")
