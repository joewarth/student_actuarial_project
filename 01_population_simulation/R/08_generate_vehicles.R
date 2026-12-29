# Generate one record per vehicle and policy term across the synthetic market.

library(dplyr)
library(tidyr)
library(purrr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["vehicles"]]
n_years <- run$parameters$policy_years
max_vehicles <- 7L
driver_count_penalty <- 0.45
four_plus_shares <- c(0.75, 0.18, 0.05, 0.02)
p_add_vehicle <- 0.65
p_remove_vehicle <- 0.50
replacement_age_limits <- c(2, 5, 10, 15, 20)
replacement_rates <- c(0.025, 0.050, 0.080, 0.120, 0.180, 0.250)
depreciation_age_limits <- c(0, 3, 7, 12)
depreciation_rates <- c(0.20, 0.12, 0.09, 0.06, 0.04)
body_types <- c("sedan", "suv", "pickup", "minivan", "coupe", "hatchback")
body_probabilities <- c(0.29, 0.39, 0.18, 0.06, 0.03, 0.05)
body_base_values <- setNames(c(30000, 42000, 48000, 40000, 42000, 26000), body_types)
body_performance_effect <- setNames(c(0, 0.05, 0.15, -0.15, 0.35, 0), body_types)
initial_age_shape <- 2
initial_age_scale <- 6
initial_age_cap <- 30L
purchase_age_shape <- 1.5
purchase_age_scale <- 3
purchase_age_cap <- 20L
performance_cutoffs <- c(0.30, 0.80)
performance_value_factors <- c(low = 0.85, standard = 1, high = 1.30)
reference_income <- 75000
income_power <- 0.25
income_factor_bounds <- c(0.70, 1.50)
new_value_log_sd <- 0.25
minimum_vehicle_value <- 1000
age_value_decay <- 0.10
safety_intercept <- 0.85
safety_age_effect <- 0.025
safety_sd <- 0.15
safety_cutoffs <- c(0.35, 0.70)
use_types <- c("pleasure", "commute", "business")
use_probabilities <- c(0.30, 0.65, 0.05)
pleasure_mileage <- 6500
commute_mileage_base <- 7000
commute_mileage_per_minute <- 180
business_mileage <- 18000
baseline_mileage_bounds <- c(1000, 40000)
baseline_mileage_log_sd <- 0.30
annual_mileage_bounds <- c(500, 50000)
annual_mileage_log_sd <- 0.10
repair_parameters <- c(intercept = 0.40, large_body = 0.10, high_performance = 0.15, sd = 0.15)
parts_parameters <- c(intercept = 0.45, value_effect = 0.15, reference_value = 35000, sd = 0.15)
protection_means <- c(low = 0.30, standard = 0.60, high = 0.85)
protection_sd <- 0.10
condition_parameters <- c(intercept = 0.95, age_effect = 0.020, sd = 0.10)
annual_condition_decline <- c(0.005, 0.035)

intermediate_dir <- file.path(run$directory, "intermediate")
output_file <- file.path(intermediate_dir, "vehicles.rds")
validation_file <- file.path(run$directory, "validation.csv")

# 1. Assemble the household-year sampling frame.
accounts <- readRDS(file.path(intermediate_dir, "accounts.rds"))
policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds"))
drivers <- readRDS(file.path(intermediate_dir, "drivers.rds"))
geography <- readRDS(file.path(intermediate_dir, "ohio_geography.rds")) |>
  sf::st_drop_geometry()

household_years <- policy_terms |>
  select(policy_id, account_id, policy_year) |>
  left_join(count(drivers, policy_id, name = "driver_count"), by = "policy_id") |>
  mutate(driver_count = replace_na(driver_count, 0L)) |>
  left_join(select(accounts, account_id, tract_geoid, zcta), by = "account_id") |>
  left_join(select(geography, tract_geoid, median_household_income,
                   population_density, mean_commute_time, pct_no_vehicle,
                   pct_1_vehicle, pct_2_vehicle, pct_3_vehicle, pct_4plus_vehicle),
            by = "tract_geoid")

# 2. Define vehicle count and purchase distributions.
# ACS vehicle availability is adjusted toward the number of licensed drivers.
sample_vehicle_count <- function(driver_count, p0, p1, p2, p3, p4plus) {
  if (driver_count == 0L) return(0L)

  possible_counts <- 0:max_vehicles
  probabilities <- c(p0, p1, p2, p3, p4plus * four_plus_shares)
  driver_adjustment <- exp(-driver_count_penalty * abs(possible_counts - driver_count))
  sample(possible_counts, size = 1, prob = probabilities * driver_adjustment)
}

replacement_probability <- function(vehicle_age) {
  case_when(
    vehicle_age <= replacement_age_limits[1] ~ replacement_rates[1],
    vehicle_age <= replacement_age_limits[2] ~ replacement_rates[2],
    vehicle_age <= replacement_age_limits[3] ~ replacement_rates[3],
    vehicle_age <= replacement_age_limits[4] ~ replacement_rates[4],
    vehicle_age <= replacement_age_limits[5] ~ replacement_rates[5],
    TRUE ~ replacement_rates[6]
  )
}

depreciation_rate <- function(vehicle_age) {
  case_when(
    vehicle_age <= depreciation_age_limits[1] ~ depreciation_rates[1],
    vehicle_age <= depreciation_age_limits[2] ~ depreciation_rates[2],
    vehicle_age <= depreciation_age_limits[3] ~ depreciation_rates[3],
    vehicle_age <= depreciation_age_limits[4] ~ depreciation_rates[4],
    TRUE ~ depreciation_rates[5]
  )
}

# Vehicles acquired after Year 1 are typically newer than the initial stock.
generate_vehicles <- function(purchases, starting_id, initial_stock = FALSE) {
  if (nrow(purchases) == 0L) return(tibble())

  vehicles <- purchases |> uncount(vehicles_to_add, .id = "purchase_number")
  n_vehicles <- nrow(vehicles)

  vehicles |>
    mutate(
      vehicle_id = sprintf("V%08d", starting_id + seq_len(n_vehicles)),
      body_type = sample(body_types, size = n_vehicles, replace = TRUE, prob = body_probabilities),
      vehicle_age = if (initial_stock) {
        pmin(initial_age_cap, as.integer(round(rgamma(n_vehicles, initial_age_shape, scale = initial_age_scale))))
      } else {
        pmin(purchase_age_cap, as.integer(round(rgamma(n_vehicles, purchase_age_shape, scale = purchase_age_scale))))
      },
      performance_score = runif(n_vehicles) + unname(body_performance_effect[body_type]),
      performance_class = case_when(
        performance_score < performance_cutoffs[1] ~ "low",
        performance_score < performance_cutoffs[2] ~ "standard",
        TRUE ~ "high"
      ),
      base_new_value = unname(body_base_values[body_type]),
      income_multiplier = pmin(pmax((median_household_income / reference_income)^income_power,
                                   income_factor_bounds[1]), income_factor_bounds[2]),
      performance_multiplier = unname(performance_value_factors[performance_class]),
      new_vehicle_value = base_new_value * income_multiplier * performance_multiplier *
        rlnorm(n_vehicles, 0, new_value_log_sd),
      vehicle_value = round(pmax(minimum_vehicle_value, new_vehicle_value * exp(-age_value_decay * vehicle_age))),
      safety_score = safety_intercept - safety_age_effect * vehicle_age + rnorm(n_vehicles, 0, safety_sd),
      safety_class = case_when(
        safety_score < safety_cutoffs[1] ~ "low",
        safety_score < safety_cutoffs[2] ~ "standard",
        TRUE ~ "high"
      ),
      vehicle_use = sample(use_types, size = n_vehicles, replace = TRUE, prob = use_probabilities),
      expected_mileage = case_when(
        vehicle_use == "pleasure" ~ pleasure_mileage,
        vehicle_use == "commute" ~ commute_mileage_base + commute_mileage_per_minute * mean_commute_time,
        vehicle_use == "business" ~ business_mileage
      ),
      baseline_mileage = pmin(baseline_mileage_bounds[2],
        pmax(baseline_mileage_bounds[1], expected_mileage * rlnorm(n_vehicles, 0, baseline_mileage_log_sd))),
      repair_complexity = pmin(pmax(
        repair_parameters[["intercept"]] +
          repair_parameters[["large_body"]] * (body_type %in% c("suv", "pickup")) +
          repair_parameters[["high_performance"]] * (performance_class == "high") +
          rnorm(n_vehicles, 0, repair_parameters[["sd"]]), 0), 1),
      parts_cost_level = pmin(pmax(
        parts_parameters[["intercept"]] +
          parts_parameters[["value_effect"]] * log(new_vehicle_value / parts_parameters[["reference_value"]]) +
          rnorm(n_vehicles, 0, parts_parameters[["sd"]]), 0), 1),
      occupant_protection = pmin(pmax(
        unname(protection_means[safety_class]) + rnorm(n_vehicles, 0, protection_sd), 0), 1),
      vehicle_condition = pmin(pmax(
        condition_parameters[["intercept"]] - condition_parameters[["age_effect"]] * vehicle_age +
          rnorm(n_vehicles, 0, condition_parameters[["sd"]]), 0), 1),
      acquisition_year = policy_year
    ) |>
    select(vehicle_id, account_id, acquisition_year, vehicle_age, vehicle_value,
           body_type, baseline_mileage, vehicle_use, performance_class, safety_class,
           repair_complexity, parts_cost_level, occupant_protection, vehicle_condition)
}

# 3. Simulate vehicle ownership, renewal and replacement.
# Preserve the original sequence of random draws and row ordering.
set.seed(seed)
vehicle_history <- vector("list", n_years)
active_vehicles <- tibble()
last_vehicle_id <- 0L

for (year in seq_len(n_years)) {
  current_households <- filter(household_years, policy_year == year)

  if (year == 1L) {
    purchases <- current_households |>
      mutate(vehicles_to_add = pmap_int(
        list(driver_count, pct_no_vehicle, pct_1_vehicle, pct_2_vehicle, pct_3_vehicle, pct_4plus_vehicle),
        sample_vehicle_count)) |>
      filter(vehicles_to_add > 0L)

    active_vehicles <- generate_vehicles(purchases, last_vehicle_id, initial_stock = TRUE)
    last_vehicle_id <- last_vehicle_id + nrow(active_vehicles)
  } else {
    # Remove inactive and driverless households, then select replacements.
    active_vehicles <- active_vehicles |>
      semi_join(filter(current_households, driver_count > 0), by = "account_id") |>
      mutate(replace_ind = runif(n()) < replacement_probability(vehicle_age))

    replacement_counts <- active_vehicles |>
      filter(replace_ind) |>
      count(account_id, name = "replacement_count")

    active_vehicles <- active_vehicles |>
      filter(!replace_ind) |>
      mutate(
        vehicle_value = round(pmax(minimum_vehicle_value, vehicle_value * (1 - depreciation_rate(vehicle_age)))),
        vehicle_age = vehicle_age + 1L,
        vehicle_condition = pmax(0, vehicle_condition -
                                  runif(n(), annual_condition_decline[1], annual_condition_decline[2]))
      ) |>
      select(-replace_ind)

    retained_counts <- count(active_vehicles, account_id, name = "retained_count")
    previous_households <- household_years |>
      filter(policy_year == year - 1L) |>
      select(account_id, previous_driver_count = driver_count)

    # Driver additions and departures can change the household vehicle count.
    vehicle_requirements <- current_households |>
      left_join(previous_households, by = "account_id") |>
      left_join(retained_counts, by = "account_id") |>
      left_join(replacement_counts, by = "account_id") |>
      mutate(
        new_account_ind = is.na(previous_driver_count),
        previous_driver_count = replace_na(previous_driver_count, 0L),
        retained_count = replace_na(retained_count, 0L),
        replacement_count = replace_na(replacement_count, 0L),
        previous_vehicle_count = retained_count + replacement_count,
        driver_change = driver_count - previous_driver_count,
        additional_vehicles = rbinom(n(), size = pmax(driver_change, 0L), prob = p_add_vehicle),
        reduced_vehicles = rbinom(n(), size = pmax(-driver_change, 0L), prob = p_remove_vehicle),
        target_vehicle_count = case_when(
          driver_count == 0L ~ 0L,
          TRUE ~ pmin(max_vehicles, pmax(0L, previous_vehicle_count + additional_vehicles - reduced_vehicles))
        )
      )

    initial_count_rows <- which(vehicle_requirements$driver_count > 0L &
      (vehicle_requirements$new_account_ind | vehicle_requirements$previous_driver_count == 0L))
    if (length(initial_count_rows) > 0L) {
      initial_households <- vehicle_requirements[initial_count_rows, ]
      vehicle_requirements$target_vehicle_count[initial_count_rows] <- pmap_int(
        list(initial_households$driver_count, initial_households$pct_no_vehicle,
             initial_households$pct_1_vehicle, initial_households$pct_2_vehicle,
             initial_households$pct_3_vehicle, initial_households$pct_4plus_vehicle),
        sample_vehicle_count)
    }

    # Keep the youngest retained vehicles when the household reduces its count.
    active_vehicles <- active_vehicles |>
      left_join(select(vehicle_requirements, account_id, target_vehicle_count), by = "account_id") |>
      group_by(account_id) |>
      arrange(vehicle_age, vehicle_id, .by_group = TRUE) |>
      filter(row_number() <= target_vehicle_count) |>
      ungroup() |>
      select(-target_vehicle_count)

    retained_counts <- count(active_vehicles, account_id, name = "final_retained_count")
    purchases <- vehicle_requirements |>
      left_join(retained_counts, by = "account_id") |>
      mutate(final_retained_count = replace_na(final_retained_count, 0L),
             vehicles_to_add = pmax(0L, target_vehicle_count - final_retained_count)) |>
      filter(vehicles_to_add > 0L)

    new_vehicles <- generate_vehicles(purchases, last_vehicle_id)
    last_vehicle_id <- last_vehicle_id + nrow(new_vehicles)
    active_vehicles <- bind_rows(active_vehicles, new_vehicles)
  }

  # Annual mileage varies; vehicle identifiers and acquisition years persist.
  vehicle_history[[year]] <- active_vehicles |>
    left_join(select(current_households, account_id, policy_id, policy_year, zcta), by = "account_id") |>
    mutate(
      annual_mileage = as.integer(round(pmin(annual_mileage_bounds[2],
        pmax(annual_mileage_bounds[1], baseline_mileage * rlnorm(n(), 0, annual_mileage_log_sd))))),
      zip_code = zcta
    ) |>
    select(vehicle_id, account_id, policy_id, policy_year, acquisition_year,
           vehicle_age, vehicle_value, body_type, annual_mileage, vehicle_use,
           performance_class, safety_class, zip_code, repair_complexity,
           parts_cost_level, occupant_protection, vehicle_condition)
}

vehicles <- bind_rows(vehicle_history) |> arrange(policy_year, account_id, vehicle_id)

# 4. Validate the vehicle population and renewal history.
vehicles_per_policy <- household_years |>
  select(policy_id, policy_year, driver_count) |>
  left_join(count(vehicles, policy_id, name = "vehicle_count"), by = "policy_id") |>
  mutate(vehicle_count = replace_na(vehicle_count, 0L))

latent_fields <- c("repair_complexity", "parts_cost_level", "occupant_protection", "vehicle_condition")
latent_values <- as.matrix(vehicles[latent_fields])
renewals <- vehicles |>
  arrange(vehicle_id, policy_year) |>
  group_by(vehicle_id) |>
  mutate(previous_year = lag(policy_year), previous_age = lag(vehicle_age),
         previous_value = lag(vehicle_value), previous_condition = lag(vehicle_condition),
         previous_account = lag(account_id), previous_acquisition = lag(acquisition_year),
         previous_body = lag(body_type), previous_use = lag(vehicle_use),
         previous_performance = lag(performance_class), previous_safety = lag(safety_class),
         previous_repair = lag(repair_complexity), previous_parts = lag(parts_cost_level),
         previous_protection = lag(occupant_protection)) |>
  ungroup() |>
  filter(!is.na(previous_year))

actual_counts <- c(
  nrow(vehicles), n_distinct(vehicles$vehicle_id),
  sum(duplicated(vehicles[c("vehicle_id", "policy_year")])),
  sum(is.na(vehicles)),
  nrow(anti_join(vehicles, policy_terms, by = c("policy_id", "account_id", "policy_year"))),
  sum(vehicles_per_policy$driver_count == 0 & vehicles_per_policy$vehicle_count > 0),
  sum(vehicles_per_policy$vehicle_count > max_vehicles),
  sum(vehicles$vehicle_age < 0 | vehicles$vehicle_value < minimum_vehicle_value, na.rm = TRUE),
  sum(!between(vehicles$annual_mileage, annual_mileage_bounds[1], annual_mileage_bounds[2])),
  sum(!is.finite(latent_values) | latent_values < 0 | latent_values > 1),
  sum(vehicles$acquisition_year > vehicles$policy_year),
  sum(renewals$policy_year != renewals$previous_year + 1L |
        renewals$vehicle_age != renewals$previous_age + 1L |
        renewals$vehicle_value > renewals$previous_value |
        renewals$vehicle_condition > renewals$previous_condition),
  sum(renewals$account_id != renewals$previous_account |
        renewals$acquisition_year != renewals$previous_acquisition |
        renewals$body_type != renewals$previous_body |
        renewals$vehicle_use != renewals$previous_use |
        renewals$performance_class != renewals$previous_performance |
        renewals$safety_class != renewals$previous_safety |
        renewals$repair_complexity != renewals$previous_repair |
        renewals$parts_cost_level != renewals$previous_parts |
        renewals$occupant_protection != renewals$previous_protection),
  nrow(anti_join(vehicles, select(accounts, account_id, zip_code = zcta), by = c("account_id", "zip_code")))
)
expected_counts <- c(sum(vapply(vehicle_history, nrow, integer(1))), last_vehicle_id, rep(0, 12))
checks <- tibble(
  step = "08_generate_vehicles",
  check = c("Vehicle-policy-term records", "Distinct vehicle IDs", "Duplicate vehicle-policy-year keys",
            "Missing vehicle attributes", "Vehicle terms without matching policy",
            "Driverless policies with vehicles", "Policies exceeding maximum vehicle count",
            "Invalid vehicle age or value", "Mileage outside bounds", "Invalid latent trait values",
            "Acquisition after policy year", "Invalid renewal progression",
            "Changed persistent vehicle attributes", "Vehicle ZIP inconsistent with account"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("Annual histories reconcile to final table", "Every generated vehicle has a unique ID",
              "One row per vehicle-year", "Complete vehicle information", "Valid parent policy and account",
              "Only licensed households have vehicles", "Vehicle count within modeled support",
              "Nonnegative age and value floor", "Mileage follows simulation bounds",
              "Latent vehicle characteristics range from zero to one", "Acquisition must precede or coincide with term",
              "Retained vehicles age and depreciate without gaps", "Persistent vehicle features remain stable",
              "Garaging ZIP agrees with household geography")
)

# 5. Retain descriptive benchmarks for comparison with the original simulation.
annual <- vehicles |>
  group_by(policy_year) |>
  summarise(vehicles = n(), mean_age = mean(vehicle_age), mean_value = mean(vehicle_value),
            mean_mileage = mean(annual_mileage), .groups = "drop") |>
  left_join(vehicles_per_policy |>
              group_by(policy_year) |>
              summarise(mean_vehicles = mean(vehicle_count), zero_vehicle_pct = mean(vehicle_count == 0),
                        vehicles_per_driver = sum(vehicle_count) / sum(driver_count), .groups = "drop"),
            by = "policy_year")

prior_count <- c(332521, 335985, 338996, 341887, 344260)
prior_age <- c(11.7, 11.2, 10.8, 10.5, 10.2)
prior_value <- c(16332, 17219, 17793, 18178, 18435)
prior_mileage <- c(10701, 10698, 10699, 10700, 10697)
prior_zero <- c(9.78, 9.51, 9.34, 9.26, 9.25)

diagnostics <- bind_rows(
  tibble(check = "Total vehicle terms", expected = "Prior run: 1693649",
         actual = sprintf("%.0f", nrow(vehicles))),
  tibble(check = "Unique vehicles", expected = "Prior run: 496767",
         actual = sprintf("%.0f", n_distinct(vehicles$vehicle_id))),
  tibble(check = paste("Vehicles, Year", annual$policy_year),
         expected = paste("Prior run:", prior_count[annual$policy_year]),
         actual = sprintf("%.0f", annual$vehicles)),
  tibble(check = paste("Mean age, Year", annual$policy_year),
         expected = sprintf("Prior run: %.1f", prior_age[annual$policy_year]),
         actual = sprintf("%.1f", annual$mean_age)),
  tibble(check = paste("Mean value, Year", annual$policy_year),
         expected = paste("Prior run:", prior_value[annual$policy_year]),
         actual = sprintf("%.0f", annual$mean_value)),
  tibble(check = paste("Mean mileage, Year", annual$policy_year),
         expected = paste("Prior run:", prior_mileage[annual$policy_year]),
         actual = sprintf("%.0f", annual$mean_mileage)),
  tibble(check = paste("Zero-vehicle policies, Year", annual$policy_year),
         expected = sprintf("Prior run: %.2f%%", prior_zero[annual$policy_year]),
         actual = sprintf("%.2f%%", 100 * annual$zero_vehicle_pct)),
  tibble(check = paste("Vehicles per policy, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.2f", annual$mean_vehicles)),
  tibble(check = paste("Vehicles per driver, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.3f", annual$vehicles_per_driver))
)

year1_vehicles <- filter(vehicles, policy_year == 1L)
year1_vehicle_counts <- vehicles_per_policy |>
  filter(policy_year == 1L) |>
  count(vehicle_count)
prior_household_counts <- c(19556, 69883, 78616, 23996, 6595, 1122, 196, 36)
year1_age_counts <- year1_vehicles |>
  mutate(age_band = cut(vehicle_age, breaks = c(-Inf, 2, 5, 10, 15, 20, Inf),
                        labels = c("0-2", "3-5", "6-10", "11-15", "16-20", "21+"))) |>
  count(age_band)
prior_age_counts <- c("0-2" = 21961, "3-5" = 55449, "6-10" = 95607,
                      "11-15" = 69334, "16-20" = 41997, "21+" = 48173)
diagnostics <- bind_rows(diagnostics,
  tibble(check = paste("Year 1 policies with", year1_vehicle_counts$vehicle_count, "vehicles"),
         expected = paste("Prior run:", prior_household_counts[year1_vehicle_counts$vehicle_count + 1L]),
         actual = sprintf("%.0f", year1_vehicle_counts$n)),
  tibble(check = paste("Year 1 vehicle age", year1_age_counts$age_band),
         expected = paste("Prior run:", prior_age_counts[as.character(year1_age_counts$age_band)]),
         actual = sprintf("%.0f", year1_age_counts$n))
)
for (field in c("body_type", "vehicle_use", "performance_class", "safety_class")) {
  distribution <- count(year1_vehicles, .data[[field]], name = "vehicles")
  diagnostics <- bind_rows(diagnostics, tibble(
    check = paste("Year 1", field, distribution[[field]]),
    expected = "Descriptive", actual = sprintf("%.2f%%", 100 * distribution$vehicles / sum(distribution$vehicles))
  ))
}

for (year in seq_len(n_years)[-1]) {
  previous_ids <- vehicles$vehicle_id[vehicles$policy_year == year - 1L]
  current_ids <- vehicles$vehicle_id[vehicles$policy_year == year]
  diagnostics <- bind_rows(diagnostics, tibble(
    check = paste(c("Vehicles added, Year", "Vehicles removed, Year", "Vehicles retained, Year"), year),
    expected = "Descriptive",
    actual = sprintf("%.0f", c(length(setdiff(current_ids, previous_ids)),
                               length(setdiff(previous_ids, current_ids)),
                               length(intersect(previous_ids, current_ids))))
  ))
}

diagnostics <- diagnostics |>
  mutate(step = "08_generate_vehicles", status = "INFO",
         purpose = "Review vehicle mix and changes over time against the original portfolio") |>
  select(step, check, expected, actual, status, purpose)
checks <- bind_rows(checks, diagnostics)

if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "08_generate_vehicles"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "08_generate_vehicles.R", "FAIL", "Review validation.csv.")
  stop("Vehicle validation failed. Review ", validation_file)
}

# 6. Save one longitudinal vehicle table.
saveRDS(vehicles, output_file)
record_step(run, "08_generate_vehicles.R", "PASS")
message("Vehicles saved: ", output_file)
message("Validation: ", validation_file)
