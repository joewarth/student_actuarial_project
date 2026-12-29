# Construct a historical vehicle-policy-term pure premium dataset.
library(DBI)
library(RSQLite)
library(dplyr)
library(readxl)

# Change these settings to match your completed loss indication.
first_policy_year <- 1L
last_policy_year <- 3L
loss_evaluation_date <- "2024-12-31"
database_path <- getOption("course.history_database", "../data/history.sqlite")
indication_path <- "indications/workbooks/indication_baseline.xlsx"
output_path <- "model/output/modeling_data.rds"

params <- list(first_policy_year = first_policy_year, last_policy_year = last_policy_year,
               loss_evaluation_date = loss_evaluation_date)

# Pull all features and reported loss amounts at the specified valuation.
con <- dbConnect(SQLite(), database_path, flags = SQLITE_RO)
query <- function(filename) {
  sql <- paste(readLines(file.path("model/sql", filename)), collapse = "\n")
  dbGetQuery(con, sql, params = params)
}
scope <- query("00_policy_year_scope.sql")
vehicles <- query("01_vehicle_policy.sql")
drivers <- query("02_driver_summary.sql")
losses <- query("03_vehicle_losses.sql")
dbDisconnect(con)
stopifnot(identical(as.integer(scope$policy_year), seq.int(first_policy_year, last_policy_year)),
          tail(scope$last_expiration_date, 1) == loss_evaluation_date,
          all(scope$database_valuation_date >= loss_evaluation_date))

# Adjust reported loss dollars by accident quarter, not claim counts.
# Recalculate and save the workbook in Excel before running.
factors <- read_excel(indication_path, sheet = "Output for Modeling", range = "A5:M17",
                      col_types = c("text", "text", rep("numeric", 11)))
stopifnot(nrow(factors) == 12, !anyNA(factors),
          all(factors$valuation_date == loss_evaluation_date),
          !anyDuplicated(factors$accident_quarter),
          all(losses$accident_quarter %in% factors$accident_quarter),
          all(factors$loss_ldf > 0), all(factors$loss_trend_factor > 0))

adjusted <- losses |>
  left_join(select(factors, accident_quarter, loss_ldf, loss_trend_factor),
            by = "accident_quarter", relationship = "many-to-one") |>
  mutate(ultimate_incurred_loss = reported_incurred_loss * loss_ldf,
         ultimate_trended_incurred_loss = ultimate_incurred_loss * loss_trend_factor)
quarter_totals <- adjusted |>
  group_by(accident_quarter) |>
  summarise(reported = sum(reported_incurred_loss),
            ultimate = sum(ultimate_incurred_loss), trended = sum(ultimate_trended_incurred_loss),
            claims = sum(reported_claim_count), .groups = "drop")
recon <- left_join(factors, quarter_totals, by = "accident_quarter")
stopifnot(all(abs(recon$reported - recon$reported_incurred) < .02),
          all(abs(recon$ultimate - recon$ultimate_incurred) < .02),
          all(abs(recon$trended - recon$trended_incurred) < .02),
          all(recon$claims == recon$reported_claims))

loss_totals <- adjusted |>
  group_by(policy_id, vehicle_id) |>
  summarise(across(c(reported_claim_count, paid_loss, outstanding_case_reserve,
                     reported_incurred_loss, ultimate_incurred_loss,
                     ultimate_trended_incurred_loss), sum), .groups = "drop")

# Each driver summary belongs to a policy; each loss summary to a vehicle term.
# Claim-free terms have zero loss; missing rating features remain missing.
modeling_data <- vehicles |>
  left_join(drivers, by = "policy_id", relationship = "many-to-one") |>
  left_join(loss_totals, by = c("policy_id", "vehicle_id"), relationship = "one-to-one") |>
  mutate(across(all_of(setdiff(names(loss_totals), c("policy_id", "vehicle_id"))), ~coalesce(.x, 0)),
         reported_claim_count = as.integer(reported_claim_count),
         reported_pure_premium = reported_incurred_loss / earned_exposure,
         ultimate_trended_pure_premium = ultimate_trended_incurred_loss / earned_exposure,
         across(c(effective_date, expiration_date, coverage_effective_date, coverage_expiration_date), as.Date))

stopifnot(nrow(modeling_data) == nrow(vehicles),
          all(modeling_data$earned_exposure > 0 & modeling_data$earned_exposure <= 1),
          abs(sum(modeling_data$earned_exposure) - sum(factors$earned_car_years)) < .0001)
attr(modeling_data, "query_parameters") <- params
attr(modeling_data, "actuarial_factors") <- factors
attr(modeling_data, "target_definition") <- "ultimate_trended_pure_premium"
dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(modeling_data, output_path)
message("Modeling dataset: ", output_path)
message("Target: ultimate_trended_pure_premium. Weight models by earned_exposure.")
