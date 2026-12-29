# Freeze the common baseline only after the saved Excel workbook reconciles.
library(readxl)

source("workflow.R")
source("02_baseline_development/functions.R")
run <- load_run("02_baseline_development")
step <- "05_finalize_baseline"
check <- baseline_checks(run, step)
paths <- paste_inputs(run)
work <- file.path(run$directory, "old_work")
model_path <- file.path(work, "model", "incumbent", "incumbent_ols_model.rds")
pricing_path <- file.path(work, "model", "incumbent", "incumbent_pricing_exhibit.csv")

# Each pasted source must agree to its independently produced extract.
check(compare_paste(paths$workbook, paths$loss, "A6:N17", 12),
      "Workbook incurred triangle matches CSV")
check(compare_paste(paths$workbook, paths$count, "A24:O35", 13, .0001),
      "Workbook reported count and exposure match CSV")
check(compare_paste(paths$workbook, paths$valuation, "A41:D52", 2),
      "Workbook paid and outstanding losses match CSV")
check(compare_paste(paths$workbook, paths$premium, "A59:E70", 3),
      "Workbook on-level premium matches CSV")

# The workbook must be recalculated and its loss selections must match those
# used for the incumbent; if selections change, rerun step 04.
model <- readRDS(model_path)
pricing <- read.csv(pricing_path)
factors <- read_excel(paths$workbook, sheet = "Output for Modeling", range = "A5:M17",
                      col_types = c("text", "text", rep("numeric", 11)))
fit_factors <- model$actuarial_factors
check(isTRUE(all.equal(as.data.frame(factors), as.data.frame(fit_factors),
                       tolerance = 1e-10, check.attributes = FALSE)),
      "Final workbook factors equal incumbent training factors")
rate <- read_excel(paths$workbook, sheet = "Output for Modeling", range = "A25:K26",
                   col_types = c("text", rep("numeric", 10)))
check(nrow(rate) == 1 && !anyNA(rate), "Final indication and rate selection complete")
check(rate$valuation_date == model$training_parameters$loss_evaluation_date &&
        rate$selected_rate_change > -1 &&
        abs(rate$current_base_rate - run$parameters$current_base_rate) < .005 &&
        abs(rate$expense_ratio - .25) < 1e-10 &&
        rate$target_combined_ratio > rate$expense_ratio && rate$selected_base_rate > 0,
      "Final rate assumptions agree with the frozen baseline")
check(abs(rate$target_combined_ratio - (1 - rate$target_profit_margin)) < 1e-9 &&
        abs(rate$indicated_rate_change -
              (rate$weighted_loss_ratio / (rate$target_combined_ratio - rate$expense_ratio) - 1)) < 1e-9 &&
        abs(rate$selected_base_rate - rate$current_base_rate * (1 + rate$selected_rate_change)) < .005 &&
        abs(rate$projected_combined_ratio -
              (rate$weighted_loss_ratio / (1 + rate$selected_rate_change) + rate$expense_ratio)) < 1e-9,
      "Indicated and selected rate calculations reconcile")

# Persist the final reference amounts for future instructor workflows.
summary <- data.frame(
  valuation_date = rate$valuation_date, vehicle_terms = model$training_vehicle_terms,
  earned_car_years = sum(factors$earned_car_years), reported_claims = sum(factors$reported_claims),
  reported_incurred_loss = sum(factors$reported_incurred),
  ultimate_trended_loss = sum(factors$trended_incurred),
  ultimate_trended_pure_premium = sum(factors$trended_incurred) / sum(factors$earned_car_years),
  current_base_rate = rate$current_base_rate, indicated_rate_change = rate$indicated_rate_change,
  selected_rate_change = rate$selected_rate_change, selected_base_rate = rate$selected_base_rate,
  expense_ratio = rate$expense_ratio, target_profit_margin = rate$target_profit_margin)
write.csv(summary, file.path(run$directory, "baseline_summary.csv"), row.names = FALSE)
checks <- read.csv(file.path(run$directory, "validation.csv"))
manifest <- read.csv(file.path(run$directory, "run_manifest.csv"))
required_steps <- paste0(sprintf("%02d", 1:4), c("_prepare_baseline_data.R", "_build_baseline_databases.R",
                                               "_prepare_baseline_work.R", "_fit_and_score_incumbent.R"))
check(all(required_steps %in% manifest$step[manifest$status == "PASS"]) &&
        !any(checks$status == "FAIL"), "All earlier baseline steps passed")

# Confirm the handoff artifacts before clearing reproducible staging data.
required_outputs <- c("data/baseline.sqlite", "data/year5_features.sqlite",
                      "private/history_pool.sqlite", "private/year5_evaluation_truth.rds",
                      "old_work/indications/workbooks/indication_baseline.xlsx",
                      "old_work/model/incumbent/incumbent_ols_model.rds",
                      "old_work/model/incumbent/incumbent_pricing_exhibit.csv",
                      "baseline_summary.csv", "validation.csv")
check(all(file.exists(file.path(run$directory, required_outputs))), "All final handoff artifacts exist")

# Keep only the deliverable incumbent, workbook and source/reference code.
# Remove reproducible large staging files; don't remove database source inputs or truth.
unlink(file.path(work, "model", "output", c("modeling_data.rds", "incumbent_premiums.rds")))
unlink(file.path(run$directory, "intermediate", c("baseline.rds", "history_pool.rds", "year5_features.rds")))
record_step(run, paste0(step, ".R"), "PASS")
finalize_run(run, required_outputs, TRUE)
message("Baseline finalized: ", run$directory)
