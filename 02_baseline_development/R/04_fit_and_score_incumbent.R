# Fit the frozen incumbent and produce quarterly on-level premium experience.
library(readxl)
library(dplyr)

source("workflow.R")
source("02_baseline_development/functions.R")
run <- load_run("02_baseline_development")
step <- "04_fit_and_score_incumbent"
check <- baseline_checks(run, step)
paths <- paste_inputs(run)

# Ensure the existing loss and count values actually reproduce the data pulls.
# If upstream data changed, paste the updated three extracts, recalculate and save.
check(compare_paste(paths$workbook, paths$loss, "A6:N17", 12),
      "Workbook incurred triangle matches CSV")
check(compare_paste(paths$workbook, paths$count, "A24:O35", 13, .0001),
      "Workbook reported count and exposure match CSV")

run_reference(run, "model/R/01_prepare_model_data.R")
run_reference(run, "model/R/02_fit_incumbent_model.R")
run_reference(run, "model/R/03_score_incumbent_model.R")

work <- file.path(run$directory, "old_work")
fit <- readRDS(file.path(work, "model", "incumbent", "incumbent_ols_model.rds"))
pricing <- read.csv(file.path(work, "model", "incumbent", "incumbent_pricing_exhibit.csv"))
premium <- read.csv(paths$premium)
check(nrow(pricing) == 100L && all(diff(pricing$model_risk_score_factor) > 0),
      "One hundred increasing positive risk factors", "100", nrow(pricing))
mean_factor <- weighted.mean(pricing$model_risk_score_factor, pricing$earned_car_years)
check(abs(mean_factor - 1) < 1e-9, "Exposure-weighted factor mean", 1, mean_factor)
check(sum(pricing$vehicle_terms) == fit$training_vehicle_terms,
      "Risk bands reconcile to vehicle terms", fit$training_vehicle_terms, sum(pricing$vehicle_terms))
expected_premium <- run$parameters$current_base_rate * sum(premium$earned_car_years)
check(abs(sum(premium$onlevel_earned_premium) - expected_premium) < .01,
      "On-level premium at frozen base rate", expected_premium, sum(premium$onlevel_earned_premium))
record_step(run, paste0(step, ".R"), "PASS")
message("Now paste all four CSVs into ", paths$workbook)
message("  incurred_loss_triangle.csv, including headers -> Data!A5:N17")
message("  claim_count_triangle.csv, including headers -> Data!A23:O35")
message("  loss_valuation_summary.csv, including headers -> Data!A40:D52")
message("  incumbent_premium_experience.csv, data only -> Data!A59:E70")
message("Keep the original actuarial selections, recalculate, save and close Excel.")
