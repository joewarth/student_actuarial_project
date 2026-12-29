# Score historical vehicle terms using the inherited rating plan.
library(DBI)
library(RSQLite)
library(dplyr)

# Update the experience dates for the next indication. Keep the inherited base
# rate and fitted incumbent unchanged when computing on-level premiums.
first_policy_year <- 1L
last_policy_year <- 3L
loss_evaluation_date <- "2024-12-31"
current_base_rate <- getOption("course.current_base_rate", 700.00)
database_path <- getOption("course.history_database", "../data/history.sqlite")
model_path <- "model/incumbent/incumbent_ols_model.rds"
pricing_path <- "model/incumbent/incumbent_pricing_exhibit.csv"
premium_path <- "model/output/incumbent_premiums.rds"
experience_path <- "indications/output/incumbent_premium_experience.csv"

source("model/R/incumbent_scoring_functions.R")
model <- readRDS(model_path)
params <- list(first_policy_year = first_policy_year,
               last_policy_year = last_policy_year,
               loss_evaluation_date = loss_evaluation_date)

con <- dbConnect(SQLite(), database_path, flags = SQLITE_RO)
query <- function(filename) {
  sql <- paste(readLines(file.path("model/sql", filename)), collapse = "\n")
  dbGetQuery(con, sql, params = params)
}
scope <- query("00_policy_year_scope.sql")
vehicles <- query("01_vehicle_policy.sql")
drivers <- query("02_driver_summary.sql")
dbDisconnect(con)
stopifnot(identical(as.integer(scope$policy_year), seq.int(first_policy_year, last_policy_year)),
          tail(scope$last_expiration_date, 1) == loss_evaluation_date,
          all(scope$database_valuation_date >= loss_evaluation_date))

rating_data <- vehicles |>
  left_join(drivers, by = "policy_id", relationship = "many-to-one") |>
  mutate(across(c(effective_date, expiration_date, coverage_effective_date,
                  coverage_expiration_date), as.Date))
scores <- score_incumbent(rating_data, model, current_base_rate)
premium_data <- bind_cols(
  select(rating_data, account_id, policy_id, vehicle_id, policy_year,
         effective_date, expiration_date, coverage_effective_date,
         coverage_expiration_date, earned_exposure),
  scores
) |>
  mutate(current_base_rate = current_base_rate,
         onlevel_written_premium = onlevel_incumbent_model_premium,
         onlevel_earned_premium = onlevel_incumbent_model_premium * earned_exposure)

# Earn the annual quote uniformly over covered days in each accident quarter.
term_days <- as.numeric(premium_data$expiration_date - premium_data$effective_date) + 1
cover_start <- as.numeric(premium_data$coverage_effective_date)
cover_end <- as.numeric(premium_data$coverage_expiration_date)
first_calendar_year <- min(as.integer(substr(scope$first_effective_date, 1, 4)))
quarter_starts <- seq(as.Date(paste0(first_calendar_year, "-01-01")),
                      by = "3 months", length.out = 13)
premium_experience <- bind_rows(lapply(1:12, function(i) {
  start <- as.numeric(quarter_starts[i])
  end <- as.numeric(quarter_starts[i + 1]) - 1
  idx <- which(cover_start <= end & cover_end >= start)
  days <- pmax(0, pmin(cover_end[idx], end) - pmax(cover_start[idx], start) + 1)
  exposure <- days / term_days[idx]
  data.frame(
    accident_quarter = paste0(format(quarter_starts[i], "%Y"), " Q", (i - 1) %% 4 + 1),
    valuation_date = loss_evaluation_date,
    current_base_rate = current_base_rate,
    earned_car_years = sum(exposure),
    onlevel_earned_premium = sum(premium_data$onlevel_incumbent_model_premium[idx] * exposure)
  )
}))

stopifnot(abs(sum(premium_experience$earned_car_years) - sum(premium_data$earned_exposure)) < .0001,
          abs(sum(premium_experience$onlevel_earned_premium) - sum(premium_data$onlevel_earned_premium)) < .01)

# The original three years must exactly reproduce the inherited price bands.
if (first_policy_year == 1L && last_policy_year == 3L &&
    loss_evaluation_date == "2024-12-31") {
  original <- read.csv(pricing_path)
  actual <- premium_data |>
    group_by(risk_band) |>
    summarise(vehicle_terms = n(),
              predicted_pure_premium = weighted.mean(ols_score, earned_exposure),
              .groups = "drop") |>
    arrange(risk_band)
  stopifnot(identical(as.integer(actual$risk_band), as.integer(original$risk_band)),
            all(actual$vehicle_terms == original$vehicle_terms),
            all(abs(actual$predicted_pure_premium - original$predicted_pure_premium) < 1e-6))
}

attr(premium_data, "query_parameters") <- params
attr(premium_data, "current_base_rate") <- current_base_rate
dir.create(dirname(premium_path), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(experience_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(premium_data, premium_path)
write.csv(premium_experience, experience_path, row.names = FALSE)
message("Quarterly premium experience: ", experience_path)
message("Paste CSV A2:E13 (data only) into Data!A59:E70.")
