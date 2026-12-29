# Generate private household income, employment and ownership by policy year.

library(dplyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["household_characteristics"]]
n_years <- run$parameters$policy_years
initial_retirement_age_breaks <- c(55, 60, 65, 70, 75)
initial_retirement_rates <- c(0, 0.05, 0.20, 0.60, 0.85, 0.95)
nonparticipation_age_breaks <- c(25, 55, 65)
nonparticipation_rates <- c(0.20, 0.08, 0.12, 0.10)
size_income_factors <- c(0.65, 1.05, 1.15, 1.25, 1.30)
employment_income_factors <- c(employed = 1.15, retired = 0.80,
                               unemployed = 0.55, not_in_labor_force = 0.65)
income_age_breaks <- c(25, 35, 45, 65)
age_income_factors <- c(0.65, 0.85, 1.00, 1.15, 1.00)
initial_income_log_sd <- 0.55
income_bounds <- c(5000, 1500000)
ownership_probability_bounds <- c(0.01, 0.99)
ownership_age_adjustments <- c(-1.50, -0.75, -0.25, 0.25, 0.50)
ownership_income_effect <- 0.80
retirement_age_breaks <- c(60, 65, 70, 75)
retirement_rates <- c(0, 0.03, 0.15, 0.25, 0.40)
p_job_loss <- 0.025
p_job_finding <- 0.45
p_home_purchase <- 0.025
maximum_purchase_probability <- 0.10
minimum_purchase_age <- 25L
job_loss_income_factor <- 0.65
job_finding_income_factor <- 1.50
retirement_income_factor <- 0.75
annual_income_growth <- 0.03
annual_income_sd <- 0.05
minimum_tract_households <- 20L

intermediate_dir <- file.path(run$directory, "intermediate")
output_file <- file.path(intermediate_dir, "household_characteristics.rds")
validation_file <- file.path(run$directory, "validation.csv")

# 1. Assemble household-level inputs, including tract income and ownership rates.
accounts <- readRDS(file.path(intermediate_dir, "accounts.rds"))
households <- readRDS(file.path(intermediate_dir, "households.rds"))
members <- readRDS(file.path(intermediate_dir, "household_members.rds"))
policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds"))
geography <- readRDS(file.path(intermediate_dir, "ohio_geography.rds")) |>
  sf::st_drop_geometry()

householders <- members |>
  filter(relationship == "householder") |>
  select(account_id, householder_age_at_entry = age_at_entry)

household_data <- households |>
  left_join(householders, by = "account_id") |>
  left_join(select(accounts, account_id, tract_geoid), by = "account_id") |>
  left_join(select(geography, tract_geoid, median_household_income,
                   unemployment_rate, owner_occupancy_rate), by = "tract_geoid")

# 2. Generate entry characteristics for all households.
# Employment represents the householder. Initial status draws occur in the
# original order, including accounts entering the market in later years.
set.seed(seed)
initial_characteristics <- household_data |>
  mutate(
    p_retired = initial_retirement_rates[findInterval(householder_age_at_entry, initial_retirement_age_breaks) + 1L],
    p_outside_labor_force = nonparticipation_rates[findInterval(householder_age_at_entry, nonparticipation_age_breaks) + 1L],
    retired_ind = runif(n()) < p_retired,
    outside_labor_force_ind = runif(n()) < p_outside_labor_force,
    unemployed_ind = runif(n()) < unemployment_rate,
    employment_status = case_when(
      retired_ind ~ "retired",
      outside_labor_force_ind ~ "not_in_labor_force",
      unemployed_ind ~ "unemployed",
      TRUE ~ "employed"
    ),
    household_size_multiplier = size_income_factors[pmin(household_size, 5L)],
    employment_multiplier = unname(employment_income_factors[employment_status]),
    age_multiplier = age_income_factors[findInterval(householder_age_at_entry, income_age_breaks) + 1L],
    household_income = round(pmin(income_bounds[2], pmax(income_bounds[1],
      median_household_income * household_size_multiplier * employment_multiplier *
        age_multiplier * rlnorm(n(), meanlog = 0, sdlog = initial_income_log_sd)))),
    base_owner_probability = pmin(pmax(owner_occupancy_rate, ownership_probability_bounds[1]),
                                  ownership_probability_bounds[2]),
    relative_income = log(household_income / median_household_income),
    ownership_age_adjustment = ownership_age_adjustments[findInterval(householder_age_at_entry, income_age_breaks) + 1L],
    ownership_log_odds = qlogis(base_owner_probability) +
      ownership_income_effect * relative_income + ownership_age_adjustment,
    p_homeowner = plogis(ownership_log_odds),
    home_ownership = as.integer(runif(n()) < p_homeowner)
  ) |>
  select(account_id, entry_year, exit_year, householder_age_at_entry,
         median_household_income, household_income, employment_status, home_ownership)

# 3. Evolve employment, income and homeownership for each active household.
# Retirement and homeownership are absorbing states within the simulation.
household_history <- vector("list", n_years)
active_households <- tibble()

for (year in seq_len(n_years)) {
  if (year > 1L) {
    active_households <- active_households |>
      filter(exit_year >= year) |>
      mutate(
        householder_age = householder_age_at_entry + year - entry_year,
        previous_employment_status = employment_status,
        p_retirement = retirement_rates[findInterval(householder_age, retirement_age_breaks) + 1L],
        retirement_draw = runif(n()),
        employment_draw = runif(n()),
        employment_status = case_when(
          previous_employment_status == "retired" ~ "retired",
          retirement_draw < p_retirement ~ "retired",
          previous_employment_status == "employed" & employment_draw < p_job_loss ~ "unemployed",
          previous_employment_status == "unemployed" & employment_draw < p_job_finding ~ "employed",
          TRUE ~ previous_employment_status
        ),
        employment_income_adjustment = case_when(
          previous_employment_status == "employed" & employment_status == "unemployed" ~ job_loss_income_factor,
          previous_employment_status == "unemployed" & employment_status == "employed" ~ job_finding_income_factor,
          previous_employment_status == "employed" & employment_status == "retired" ~ retirement_income_factor,
          TRUE ~ 1.00
        ),
        income_growth = rnorm(n(), mean = annual_income_growth, sd = annual_income_sd),
        household_income = round(pmin(income_bounds[2], pmax(income_bounds[1],
          household_income * (1 + income_growth) * employment_income_adjustment))),
        p_purchase_home = pmin(maximum_purchase_probability,
                               p_home_purchase * sqrt(household_income / median_household_income)),
        home_ownership = as.integer(home_ownership == 1L |
          (home_ownership == 0L & employment_status == "employed" &
             householder_age >= minimum_purchase_age & runif(n()) < p_purchase_home))
      ) |>
      select(all_of(names(initial_characteristics)))
  }

  new_households <- filter(initial_characteristics, entry_year == year)
  active_households <- bind_rows(active_households, new_households)

  household_history[[year]] <- active_households |>
    mutate(policy_year = year) |>
    select(account_id, policy_year, household_income, employment_status, home_ownership)
}

household_characteristics <- bind_rows(household_history) |>
  arrange(policy_year, account_id)

# 4. Validate the table against the full policy population.
renewals <- household_characteristics |>
  arrange(account_id, policy_year) |>
  group_by(account_id) |>
  mutate(previous_employment_status = lag(employment_status),
         previous_home_ownership = lag(home_ownership),
         previous_year = lag(policy_year)) |>
  ungroup() |>
  filter(!is.na(previous_year))

actual_counts <- c(
  nrow(household_characteristics),
  n_distinct(household_characteristics$account_id),
  sum(duplicated(household_characteristics[c("account_id", "policy_year")])),
  nrow(anti_join(policy_terms, household_characteristics, by = c("account_id", "policy_year"))),
  nrow(anti_join(household_characteristics, policy_terms, by = c("account_id", "policy_year"))),
  sum(is.na(household_characteristics)),
  sum(household_characteristics$household_income < income_bounds[1] |
        household_characteristics$household_income > income_bounds[2], na.rm = TRUE),
  sum(!household_characteristics$home_ownership %in% c(0L, 1L)),
  sum(!household_characteristics$employment_status %in% names(employment_income_factors)),
  sum(renewals$previous_employment_status == "retired" & renewals$employment_status != "retired"),
  sum(renewals$previous_home_ownership == 1L & renewals$home_ownership != 1L),
  sum(renewals$policy_year != renewals$previous_year + 1L)
)
expected_counts <- c(nrow(policy_terms), n_distinct(accounts$account_id), rep(0, 10))
checks <- tibble(
  step = "09_generate_household_characteristics",
  check = c("Household-year records", "Distinct household accounts",
            "Duplicate account-policy-year keys", "Missing household-year records",
            "Extra household-year records", "Missing household attributes",
            "Household income outside bounds", "Invalid homeownership indicators",
            "Invalid employment status", "Retired householders returning to work",
            "Homeowners returning to renting", "Household-year history gaps"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("One row per active policy term", "Every active account is represented",
              "Unique account-policy-year key", "All policy years have household characteristics",
              "No records outside account lifetime", "Complete household information",
              "Household income follows simulation bounds", "Ownership is a binary indicator",
              "Employment status is one of four valid categories", "Retirement is absorbing",
              "Homeownership is absorbing", "Account histories remain continuous")
)

# 5. Review socioeconomic characteristics and compare with the original run.
annual <- household_characteristics |>
  group_by(policy_year) |>
  summarise(households = n(), mean_income = mean(household_income),
            median_income = median(household_income), homeownership_rate = mean(home_ownership),
            .groups = "drop")

prior_households <- c(200000, 200301, 200607, 200921, 201235)
prior_mean_income <- c(93142, 95503, 97997, 100618, 103390)
prior_median_income <- c(67872, 69617, 71352, 73175, 75172)
prior_ownership <- c(0.644, 0.649, 0.654, 0.660, 0.665)
diagnostics <- bind_rows(
  tibble(check = paste("Households, Year", annual$policy_year),
         expected = paste("Prior run:", prior_households[annual$policy_year]),
         actual = sprintf("%.0f", annual$households)),
  tibble(check = paste("Mean household income, Year", annual$policy_year),
         expected = paste("Prior run:", prior_mean_income[annual$policy_year]),
         actual = sprintf("%.0f", annual$mean_income)),
  tibble(check = paste("Median household income, Year", annual$policy_year),
         expected = paste("Prior run:", prior_median_income[annual$policy_year]),
         actual = sprintf("%.0f", annual$median_income)),
  tibble(check = paste("Homeownership rate, Year", annual$policy_year),
         expected = sprintf("Prior run: %.3f", prior_ownership[annual$policy_year]),
         actual = sprintf("%.3f", annual$homeownership_rate))
)

year1 <- filter(household_characteristics, policy_year == 1L)
income_distribution <- year1 |>
  mutate(income_band = cut(household_income,
                           breaks = c(0, 25000, 50000, 75000, 100000, 150000, 200000, Inf),
                           labels = c("Under $25k", "$25k-$50k", "$50k-$75k", "$75k-$100k",
                                      "$100k-$150k", "$150k-$200k", "$200k+"), right = FALSE)) |>
  count(income_band)
prior_income_counts <- c(23867, 47371, 38489, 26799, 30691, 14751, 18032)

employment <- household_characteristics |>
  count(policy_year, employment_status) |>
  group_by(policy_year) |>
  mutate(proportion = n / sum(n)) |>
  ungroup()

prior_employment <- tibble(
  policy_year = rep(1:5, each = 4),
  employment_status = rep(c("employed", "not_in_labor_force", "retired", "unemployed"), 5),
  prior_n = c(136626, 5888, 50410, 7076,
               135376, 5271, 52529, 7125,
               134099, 4654, 54647, 7207,
               132718, 4130, 56782, 7291,
               131526, 3660, 58773, 7276)
)
employment <- left_join(employment, prior_employment, by = c("policy_year", "employment_status"))

geographic_income_check <- year1 |>
  left_join(select(accounts, account_id, tract_geoid), by = "account_id") |>
  group_by(tract_geoid) |>
  summarise(simulated_median_income = median(household_income), households = n(), .groups = "drop") |>
  filter(households >= minimum_tract_households) |>
  left_join(select(geography, tract_geoid, median_household_income), by = "tract_geoid")
income_correlation <- cor(geographic_income_check$simulated_median_income,
                          geographic_income_check$median_household_income)

diagnostics <- bind_rows(diagnostics,
  tibble(check = paste("Year 1 income:", income_distribution$income_band),
         expected = paste("Prior run:", prior_income_counts[as.integer(income_distribution$income_band)]),
         actual = sprintf("%.0f", income_distribution$n)),
  tibble(check = paste("Year", employment$policy_year, employment$employment_status),
         expected = paste("Prior run:", employment$prior_n), actual = sprintf("%.0f", employment$n)),
  tibble(check = "Correlation with ACS tract median income", expected = "Prior run: 0.9651",
         actual = sprintf("%.4f", income_correlation))
) |>
  mutate(step = "09_generate_household_characteristics", status = "INFO",
         purpose = "Review socioeconomic distributions and geographic relationships against the original simulation") |>
  select(step, check, expected, actual, status, purpose)
checks <- bind_rows(checks, diagnostics)

if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "09_generate_household_characteristics"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "09_generate_household_characteristics.R", "FAIL", "Review validation.csv.")
  stop("Household characteristics validation failed. Review ", validation_file)
}

# 6. Save the private household-year information for policy and loss simulation.
saveRDS(household_characteristics, output_file)
record_step(run, "09_generate_household_characteristics.R", "PASS")
message("Household characteristics saved: ", output_file)
message("Validation: ", validation_file)
