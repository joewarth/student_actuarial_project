# Generate the persistent five-year Ohio account population.
# Year 1 follows ACS household weights; subsequent county growth follows Census estimates.

library(dplyr)
library(tidyr)
library(readr)
library(sf)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
n_accounts <- run$parameters$initial_accounts
n_years <- run$parameters$policy_years
state_fips <- as.integer(run$parameters$state_fips)
seed_initial <- run$parameters$seeds[["accounts"]]
seed_evolution <- run$parameters$seeds[["account_evolution"]]
expected_counties <- 88L
county_source_snapshot <- "" # Optional previously archived county_population_inputs.rds.
county_population_url <- paste0(
  "https://www2.census.gov/programs-surveys/popest/",
  "datasets/2020-2025/counties/totals/co-est2025-alldata.csv"
)

geography_file <- file.path(run$directory, "intermediate", "ohio_geography.rds")
source_file <- file.path(run$directory, "source_data", "county_population_inputs.rds")
output_file <- file.path(run$directory, "intermediate", "accounts.rds")
validation_file <- file.path(run$directory, "validation.csv")
tolerance <- 1e-8

# Save checks in the run's single technical validation table.
save_checks <- function(checks) {
  if (file.exists(validation_file)) {
    prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
    checks <- bind_rows(filter(prior, step != "02_generate_accounts"), checks)
  }
  write_csv(checks, validation_file)
}

# 1. Read geography and preserve the Census county population estimates.
geography <- readRDS(geography_file) |> st_drop_geometry()

if (!file.exists(source_file)) {
  if (nzchar(county_source_snapshot)) {
    if (!file.copy(county_source_snapshot, source_file)) stop("Could not copy county estimates.")
  } else {
    county_estimates <- read_csv(county_population_url, show_col_types = FALSE) |>
      mutate(SUMLEV = as.integer(SUMLEV), STATE = as.integer(STATE),
             COUNTY = as.integer(COUNTY)) |>
      filter(STATE == state_fips, SUMLEV == 50L, COUNTY > 0) |>
      select(SUMLEV, STATE, COUNTY, CTYNAME, POPESTIMATE2020, POPESTIMATE2025)
    saveRDS(list(state_fips = state_fips, acquired_on = Sys.Date(),
                 source_url = county_population_url, estimates = county_estimates),
            source_file)
  }
}

county_inputs <- readRDS(source_file)
stopifnot(identical(county_inputs$state_fips, state_fips))

county_growth <- county_inputs$estimates |>
  transmute(county_fips = sprintf("%03d", COUNTY),
            county_name = CTYNAME, population_2020 = POPESTIMATE2020,
            population_2025 = POPESTIMATE2025,
            annual_growth_rate = (population_2025 / population_2020)^(1 / 5) - 1)

missing_counties <- sum(!unique(geography$county_fips) %in% county_growth$county_fips)
invalid_growth <- sum(!is.finite(county_growth$annual_growth_rate) |
                        county_growth$population_2020 <= 0 |
                        county_growth$population_2025 <= 0, na.rm = TRUE)
weight_sum <- sum(geography$tract_sampling_weight)

input_checks <- tibble(
  step = "02_generate_accounts",
  check = c("County estimates", "Duplicate county keys", "Geography counties without estimates",
            "Invalid county growth rates", "Missing or negative sampling weights",
            "Sum of geography sampling weights"),
  expected = c(as.character(expected_counties), "0", "0", "0", "0", "1 (within 1e-8)"),
  actual = as.character(c(nrow(county_growth), sum(duplicated(county_growth$county_fips)),
                          missing_counties, invalid_growth,
                          sum(!is.finite(geography$tract_sampling_weight) |
                                geography$tract_sampling_weight < 0),
                          weight_sum)),
  status = if_else(c(nrow(county_growth) == expected_counties,
                      !anyDuplicated(county_growth$county_fips),
                      missing_counties == 0, invalid_growth == 0,
                      all(is.finite(geography$tract_sampling_weight) &
                            geography$tract_sampling_weight >= 0),
                      is.finite(weight_sum) && abs(weight_sum - 1) <= tolerance),
                   "PASS", "FAIL"),
  purpose = c("Complete Ohio county coverage", "One growth rate per county",
              "Every eligible tract has a county growth assumption",
              "Finite growth based on positive populations",
              "Valid account sampling probabilities", "Valid probability distribution")
)

if (any(input_checks$status == "FAIL")) {
  save_checks(input_checks)
  record_step(run, "02_generate_accounts.R", "FAIL", "Review validation.csv.")
  stop("Account inputs failed validation. Review ", validation_file)
}

# 2. Generate the initial household population.
set.seed(seed_initial)
sampled_rows <- sample(seq_len(nrow(geography)), size = n_accounts,
                       replace = TRUE, prob = geography$tract_sampling_weight)
accounts <- tibble(
  account_id = sprintf("A%07d", seq_len(n_accounts)),
  entry_year = 1L, exit_year = as.numeric(n_years),
  tract_geoid = geography$tract_geoid[sampled_rows],
  zcta = geography$zcta[sampled_rows],
  county_fips = geography$county_fips[sampled_rows]
)

# Baseline geography comparison before adding or removing any accounts.
tract_counts <- accounts |>
  count(tract_geoid, name = "actual") |>
  right_join(select(geography, tract_geoid, tract_sampling_weight), by = "tract_geoid") |>
  mutate(actual = replace_na(actual, 0L), expected = n_accounts * tract_sampling_weight)
tract_correlation <- cor(tract_counts$actual, tract_counts$expected)

# The original evolution script reset its random seed separately.
set.seed(seed_evolution)
county_base <- accounts |>
  count(county_fips, name = "year1_accounts") |>
  left_join(county_growth, by = "county_fips")

tract_weights <- geography |>
  select(county_fips, tract_geoid, zcta, households) |>
  group_by(county_fips) |>
  mutate(county_tract_weight = households / sum(households)) |>
  ungroup()

# 3. Evolve the population using each county's compounded growth rate.
next_account_number <- nrow(accounts) + 1L

if (n_years > 1L) for (year in 2:n_years) {
  prior_counts <- accounts |>
    filter(entry_year <= year - 1L, exit_year >= year - 1L) |>
    count(county_fips, name = "current_accounts")

  changes <- county_base |>
    transmute(county_fips,
              target_accounts = round(year1_accounts * (1 + annual_growth_rate)^(year - 1L))) |>
    left_join(prior_counts, by = "county_fips") |>
    mutate(account_change = target_accounts - replace_na(current_accounts, 0L))

  # Shrinking counties: households leave at the end of the preceding year.
  shrinking <- filter(changes, account_change < 0)
  for (i in seq_len(nrow(shrinking))) {
    county <- shrinking$county_fips[i]
    eligible_accounts <- accounts |>
      filter(county_fips == county, entry_year <= year - 1L, exit_year >= year) |>
      pull(account_id)
    exiting <- sample(eligible_accounts, size = abs(shrinking$account_change[i]),
                      replace = FALSE)
    accounts$exit_year[accounts$account_id %in% exiting] <- year - 1L
  }

  # Growing counties: add households, retaining their sampled tract throughout.
  growing <- filter(changes, account_change > 0)
  new_accounts <- vector("list", nrow(growing))
  for (i in seq_len(nrow(growing))) {
    county <- growing$county_fips[i]
    n_new <- growing$account_change[i]
    county_tracts <- filter(tract_weights, county_fips == county)
    sampled <- sample(seq_len(nrow(county_tracts)), size = n_new,
                      replace = TRUE, prob = county_tracts$county_tract_weight)

    new_accounts[[i]] <- tibble(
      account_id = sprintf("A%07d", seq(from = next_account_number, length.out = n_new)),
      entry_year = year, exit_year = as.numeric(n_years),
      tract_geoid = county_tracts$tract_geoid[sampled],
      zcta = county_tracts$zcta[sampled], county_fips = county
    )
    next_account_number <- next_account_number + n_new
  }
  if (length(new_accounts)) accounts <- bind_rows(accounts, bind_rows(new_accounts))
}

# 4. Reconcile active account counts to the independently calculated county targets.
county_validation <- bind_rows(lapply(seq_len(n_years), function(year) {
  actual <- accounts |>
    filter(entry_year <= year, exit_year >= year) |>
    count(county_fips, name = "actual")

  county_base |>
    transmute(county_fips,
              expected = round(year1_accounts * (1 + annual_growth_rate)^(year - 1L))) |>
    full_join(actual, by = "county_fips") |>
    mutate(policy_year = year, actual = replace_na(actual, 0L),
           expected = replace_na(expected, 0L))
}))

population_by_year <- county_validation |>
  group_by(policy_year) |>
  summarise(expected = sum(expected), actual = sum(actual), .groups = "drop")

max_count_difference <- max(abs(county_validation$actual - county_validation$expected))
duplicate_ids <- sum(duplicated(accounts$account_id))
missing_attributes <- sum(is.na(accounts))
bad_terms <- sum(!is.finite(accounts$entry_year) | !is.finite(accounts$exit_year) |
                   accounts$entry_year < 1L | accounts$exit_year > n_years |
                   accounts$entry_year > accounts$exit_year)
unmatched_geography <- nrow(anti_join(accounts, geography,
                                     by = c("tract_geoid", "zcta", "county_fips")))

structural_checks <- tibble(
  step = "02_generate_accounts",
  check = c("Initial household count", "Duplicate account IDs", "Missing account attributes",
            "Invalid entry or exit years", "Accounts with invalid geography",
            "Maximum county-year count difference"),
  expected = c(as.character(n_accounts), rep("0", 5)),
  actual = as.character(c(sum(accounts$entry_year == 1L), duplicate_ids,
                          missing_attributes, bad_terms, unmatched_geography,
                          max_count_difference)),
  status = if_else(c(sum(accounts$entry_year == 1L) == n_accounts, duplicate_ids == 0,
                      missing_attributes == 0, bad_terms == 0,
                      unmatched_geography == 0, max_count_difference == 0), "PASS", "FAIL"),
  purpose = c("Requested Year 1 population", "One record per persistent account",
              "Complete account data", "Accounts exist only in the specified policy years",
              "Retained tract, ZIP and county agree", "Growth and shrinkage reconcile by county")
)

year_checks <- population_by_year |>
  mutate(status = if_else(expected == actual, "PASS", "FAIL")) |>
  transmute(
    step = "02_generate_accounts",
    check = paste("Active accounts, Year", policy_year),
    expected = sprintf("%.0f", expected),
    actual = sprintf("%.0f", actual),
    status = status,
    purpose = "Statewide active population equals county targets"
  )

diagnostics <- tibble(
  step = "02_generate_accounts",
  check = c("Year 1 tract correlation", "Unique accounts across all years",
            "Accounts entering after Year 1", "Accounts exiting before final year"),
  expected = c("Prior run: approximately 0.9576", rep("Descriptive", 3)),
  actual = as.character(c(round(tract_correlation, 4), nrow(accounts),
                          sum(accounts$entry_year > 1L), sum(accounts$exit_year < n_years))),
  status = "INFO",
  purpose = c("Agreement with ACS household sampling weights",
              "Size of the persistent account table", "Gross market entry", "Gross market exit")
)

checks <- bind_rows(input_checks, structural_checks, year_checks, diagnostics)
save_checks(checks)
if (any(checks$status == "FAIL")) {
  record_step(run, "02_generate_accounts.R", "FAIL", "Review validation.csv.")
  stop("Account validation failed. Review ", validation_file)
}

# 5. Save the persistent account population for policy term generation.
saveRDS(accounts, output_file)
record_step(run, "02_generate_accounts.R", "PASS",
            paste("County estimates:", basename(source_file)))
message("Accounts saved: ", output_file)
message("Validation: ", validation_file)
