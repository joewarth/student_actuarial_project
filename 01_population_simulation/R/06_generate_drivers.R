# Generate annual licensed driver records from persistent household members.

library(dplyr)
library(tidyr)
library(readr)

source("workflow.R")
source("01_population_simulation/R/driver_licensing.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["drivers"]]
n_years <- run$parameters$policy_years
minimum_driver_age <- min(licensing_schedule$minimum_age)
child_departure_age <- 22L
child_departure_probability <- 0.25
high_trait_shape <- c(5, 2)
low_trait_shape <- c(2, 5)
intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")
output_file <- file.path(intermediate_dir, "drivers.rds")

# 1. Read the household member and policy term tables.
members <- readRDS(file.path(intermediate_dir, "household_members.rds"))
policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds"))
married_accounts <- members$account_id[members$relationship == "spouse"]

# 2. Assign persistent licensing, departure and latent driving characteristics.
# Draw characteristics for every member in the original order, including children
# who may not yet be old enough to drive.
set.seed(seed)
members <- members |>
  mutate(
    marital_status = if_else(
      relationship == "spouse" |
        (relationship == "householder" & account_id %in% married_accounts),
      "married", "not_married"
    ),
    driver_id = sub("^M", "D", member_id),
    licensing_draw = runif(n()),
    departure_draw = runif(n()),
    driving_skill = rbeta(n(), high_trait_shape[1], high_trait_shape[2]),
    risk_taking = rbeta(n(), low_trait_shape[1], low_trait_shape[2]),
    attention_level = rbeta(n(), high_trait_shape[1], high_trait_shape[2]),
    night_driving_propensity = rbeta(n(), low_trait_shape[1], low_trait_shape[2])
  )

# 3. Expand members into their active policy years and determine eligibility.
# One fixed licensing draw allows entry at age 16+ and declining eligibility
# at older ages. Some children leave the roster when they reach age 22.
member_years <- members |>
  mutate(active_years = as.integer(exit_year - entry_year + 1L)) |>
  uncount(active_years, .id = "year_number") |>
  mutate(
    policy_year = entry_year + year_number - 1L,
    driver_age = age_at_entry + policy_year - entry_year,
    p_licensed = licensing_probability(driver_age),
    licensed_ind = licensing_draw < p_licensed,
    departed_ind = relationship == "child" & age_at_entry < child_departure_age &
      driver_age >= child_departure_age & departure_draw < child_departure_probability,
    active_driver_ind = licensed_ind & !departed_ind
  )

drivers <- member_years |>
  filter(active_driver_ind) |>
  left_join(select(policy_terms, policy_id, account_id, policy_year),
            by = c("account_id", "policy_year"), relationship = "many-to-one") |>
  select(driver_id, member_id, account_id, policy_id, policy_year, driver_age,
         marital_status, driving_skill, risk_taking, attention_level,
         night_driving_propensity) |>
  arrange(policy_year, account_id, driver_id)

# 4. Validate eligible driver records and persistent characteristics.
expected_terms <- sum(member_years$active_driver_ind)
duplicate_driver_years <- sum(duplicated(drivers[c("driver_id", "policy_year")]))
missing_values <- sum(is.na(drivers))
underage <- sum(drivers$driver_age < minimum_driver_age, na.rm = TRUE)
invalid_links <- nrow(anti_join(drivers, policy_terms, by = c("account_id", "policy_id", "policy_year")))
trait_fields <- c("driving_skill", "risk_taking", "attention_level", "night_driving_propensity")
trait_values <- as.matrix(drivers[trait_fields])
invalid_traits <- sum(!is.finite(trait_values) | trait_values < 0 | trait_values > 1)
incorrect_driver_ids <- sum(drivers$driver_id != sub("^M", "D", drivers$member_id), na.rm = TRUE)

history_check <- drivers |>
  select(driver_id, member_id, account_id, policy_year, driver_age, all_of(trait_fields)) |>
  left_join(
    select(members, member_id, account_id, age_at_entry, entry_year, exit_year, all_of(trait_fields)),
    by = c("member_id", "account_id"), suffix = c("", "_persistent"),
    relationship = "many-to-one"
  )
invalid_years <- sum(is.na(history_check$entry_year) |
                       history_check$policy_year < history_check$entry_year |
                       history_check$policy_year > history_check$exit_year |
                       history_check$driver_age != history_check$age_at_entry +
                         history_check$policy_year - history_check$entry_year)
changed_traits <- sum(vapply(trait_fields, function(field) {
  sum(history_check[[field]] != history_check[[paste0(field, "_persistent")]], na.rm = TRUE)
}, numeric(1)))

expected_counts <- c(expected_terms, rep(0, 8))
actual_counts <- c(nrow(drivers), duplicate_driver_years, missing_values, underage,
                   invalid_links, invalid_traits, incorrect_driver_ids, invalid_years,
                   changed_traits)
checks <- tibble(
  step = "06_generate_drivers",
  check = c("Eligible driver-policy-term records", "Duplicate driver-policy-year keys",
            "Missing driver attributes", "Drivers under minimum age",
            "Driver terms without matching policy", "Invalid latent trait values",
            "Driver IDs inconsistent with member", "Driver records with incorrect age or years",
            "Changed persistent driver traits"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("Every eligible person-year is retained", "One record per driver-year",
              "Complete driver information", "No driver under the licensing age",
              "Every driver is linked to the correct policy term",
              "Beta-distributed traits range from zero to one",
              "Stable person-level driver ID", "Driver age advances within account lifetime",
              "Latent characteristics remain fixed across renewals")
)

# 5. Review annual roster size and driverless policies against the original run.
# Driverless policies are intentionally retained in the full household population.
drivers_per_policy <- policy_terms |>
  select(policy_id, policy_year) |>
  left_join(count(drivers, policy_id, name = "driver_count"), by = "policy_id") |>
  mutate(driver_count = replace_na(driver_count, 0L))

annual <- drivers_per_policy |>
  group_by(policy_year) |>
  summarise(drivers = sum(driver_count), mean_drivers = mean(driver_count),
            zero_driver_pct = mean(driver_count == 0), .groups = "drop") |>
  left_join(
    drivers |> group_by(policy_year) |> summarise(mean_age = mean(driver_age), .groups = "drop"),
    by = "policy_year"
  )

# Prior counts are descriptive benchmarks, not a requirement for a new simulation.
prior_driver_counts <- c(340608, 344834, 348571, 352072, 355118)
prior_zero_rates <- c(4.72, 4.43, 4.27, 4.18, 4.17)
prior_mean_ages <- c(47.5, 48.1, 48.8, 49.4, 50.0)

diagnostics <- bind_rows(
  tibble(check = "Distinct drivers", expected = "Prior run: 361272",
         actual = sprintf("%.0f", n_distinct(drivers$driver_id))),
  tibble(check = paste("Drivers, Year", annual$policy_year),
         expected = paste("Prior run:", prior_driver_counts[annual$policy_year]),
         actual = sprintf("%.0f", annual$drivers)),
  tibble(check = paste("Mean driver age, Year", annual$policy_year),
         expected = paste("Prior run:", prior_mean_ages[annual$policy_year]),
         actual = sprintf("%.1f", annual$mean_age)),
  tibble(check = paste("Driverless policies, Year", annual$policy_year),
         expected = sprintf("Prior run: %.2f%%", prior_zero_rates[annual$policy_year]),
         actual = sprintf("%.2f%%", 100 * annual$zero_driver_pct)),
  tibble(check = paste("Mean drivers per policy, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.2f", annual$mean_drivers))
) |>
  mutate(step = "06_generate_drivers", status = "INFO",
         purpose = "Review longitudinal driver composition") |>
  select(step, check, expected, actual, status, purpose)

checks <- bind_rows(checks, diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "06_generate_drivers"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "06_generate_drivers.R", "FAIL", "Review validation.csv.")
  stop("Driver validation failed. Review ", validation_file)
}

# 6. Save the driver population for violation and vehicle generation.
saveRDS(drivers, output_file)
record_step(run, "06_generate_drivers.R", "PASS")
message("Drivers saved: ", output_file)
message("Validation: ", validation_file)
