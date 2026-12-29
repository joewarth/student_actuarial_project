# Generate persistent household members, relationships and ages at entry.

library(dplyr)
library(tidyr)
library(readr)
library(tidycensus)
library(sf)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
state <- run$parameters$state
acs_year <- run$parameters$acs_year
seed <- run$parameters$seeds[["household_members"]]
archived_snapshot <- "" # Optional archived family_structure_inputs.rds.
source_file <- file.path(run$directory, "source_data", "family_structure_inputs.rds")
intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")

# ACS B11001: family structure.
family_vars <- c(married_couple = "B11001_003", other_family_male = "B11001_005",
                 other_family_female = "B11001_006")

# Original demographic calibration.
senior_size_multiplier <- c(1.40, 1.25, 0.70, 0.40, 0.30) # Sizes 1, 2, 3, 4, 5+
senior_scale <- 1.35
max_senior_probability <- 0.75
senior_mean_age <- 73
senior_age_sd <- 7
shared_age_shift <- -3
shared_min_mean <- 25
other_age_shift <- 2
other_min_mean <- 30
adult_age_sd <- 12
minimum_adult_age <- 18L
maximum_age <- 95L
child_probability <- 0.85
spouse_age_sd <- 4
child_generation_gap <- 22:38
nonrelative_age_sd <- 10
other_relative_age_sd <- 20

# 1. Read population tables and preserve the ACS family structure estimates.
accounts <- readRDS(file.path(intermediate_dir, "accounts.rds"))
households <- readRDS(file.path(intermediate_dir, "households.rds"))
geography <- readRDS(file.path(intermediate_dir, "ohio_geography.rds")) |>
  st_drop_geometry()

if (!file.exists(source_file)) {
  if (nzchar(archived_snapshot)) {
    if (!file.copy(archived_snapshot, source_file)) stop("Could not copy archived family estimates.")
  } else {
    estimates <- get_acs(geography = "tract", variables = family_vars,
                         state = state, survey = "acs5", year = acs_year,
                         geometry = FALSE, cache_table = TRUE)
    saveRDS(list(state = state, acs_year = acs_year, acquired_on = Sys.Date(),
                 estimates = estimates), source_file)
  }
}
inputs <- readRDS(source_file)
stopifnot(identical(inputs$state, state), identical(inputs$acs_year, acs_year))

family_structure <- inputs$estimates |>
  select(GEOID, variable, estimate) |>
  mutate(estimate = pmax(estimate, 0)) |>
  pivot_wider(names_from = variable, values_from = estimate, values_fill = 0) |>
  rename(tract_geoid = GEOID) |>
  mutate(family_total = married_couple + other_family_male + other_family_female,
         p_married_couple = if_else(family_total > 0, married_couple / family_total, NA_real_))

statewide_p_married <- sum(family_structure$married_couple) / sum(family_structure$family_total)
stopifnot(is.finite(statewide_p_married), statewide_p_married >= 0, statewide_p_married <= 1)

# 2. Generate the household subtype and householder age.
# Retain the original order of random draws, including draws for all households.
set.seed(seed)
household_structure <- households |>
  left_join(select(accounts, account_id, tract_geoid), by = "account_id") |>
  left_join(select(geography, tract_geoid, median_age, pct_65_plus), by = "tract_geoid") |>
  left_join(select(family_structure, tract_geoid, p_married_couple), by = "tract_geoid") |>
  mutate(
    p_married_couple = replace_na(p_married_couple, statewide_p_married),
    marriage_draw = runif(n()),
    household_subtype = case_when(
      household_type == "nonfamily" & household_size == 1L ~ "living_alone",
      household_type == "nonfamily" & household_size > 1L ~ "shared_nonfamily",
      household_type == "family" & marriage_draw < p_married_couple ~ "married_couple",
      household_type == "family" ~ "other_family"
    ),
    p_senior_householder = pmin(
      pct_65_plus * senior_scale * senior_size_multiplier[pmin(household_size, 5L)],
      max_senior_probability
    ),
    senior_householder = runif(n()) < p_senior_householder,
    senior_age = round(rnorm(n(), senior_mean_age, senior_age_sd)),
    shared_age = round(rnorm(n(), pmax(median_age + shared_age_shift, shared_min_mean), adult_age_sd)),
    other_age = round(rnorm(n(), pmax(median_age + other_age_shift, other_min_mean), adult_age_sd)),
    householder_age = case_when(
      senior_householder ~ senior_age,
      household_subtype == "shared_nonfamily" ~ shared_age,
      TRUE ~ other_age
    ),
    householder_age = pmin(pmax(householder_age, minimum_adult_age), maximum_age)
  )

# 3. Expand households, assign relationships, and simulate member ages.
members <- household_structure |>
  select(account_id, entry_year, exit_year, household_type, household_subtype,
         household_size, householder_age) |>
  uncount(household_size, .id = "member_number") |>
  mutate(
    relationship_random = runif(n()),
    relationship = case_when(
      member_number == 1L ~ "householder",
      household_subtype == "married_couple" & member_number == 2L ~ "spouse",
      household_type == "family" & relationship_random < child_probability ~ "child",
      household_type == "family" ~ "other_relative",
      household_type == "nonfamily" ~ "nonrelative"
    ),
    # Draw each relationship's age adjustment for every member, as before.
    spouse_age_difference = round(rnorm(n(), 0, spouse_age_sd)),
    generation_gap = sample(child_generation_gap, n(), replace = TRUE),
    nonrelative_age_difference = round(rnorm(n(), 0, nonrelative_age_sd)),
    other_relative_age_difference = round(rnorm(n(), 0, other_relative_age_sd)),
    age_at_entry = case_when(
      relationship == "householder" ~ householder_age,
      relationship == "spouse" ~ householder_age + spouse_age_difference,
      relationship == "child" ~ householder_age - generation_gap,
      relationship == "nonrelative" ~ householder_age + nonrelative_age_difference,
      relationship == "other_relative" ~ householder_age + other_relative_age_difference
    ),
    age_at_entry = if_else(relationship %in% c("householder", "spouse", "nonrelative"),
                           pmax(age_at_entry, minimum_adult_age), pmax(age_at_entry, 0)),
    age_at_entry = as.integer(pmin(age_at_entry, maximum_age))
  ) |>
  arrange(account_id, member_number) |>
  mutate(member_id = sprintf("M%07d", row_number())) |>
  select(member_id, account_id, member_number, relationship, age_at_entry,
         entry_year, exit_year)

# 4. Validate membership, relationship structure and ages.
household_check <- household_structure |>
  transmute(account_id, expected_members = household_size,
            expected_spouses = as.integer(household_subtype == "married_couple"),
            expected_entry = entry_year, expected_exit = exit_year) |>
  full_join(
    members |>
      group_by(account_id) |>
      summarise(actual_members = n(), householders = sum(relationship == "householder"),
                actual_spouses = sum(relationship == "spouse"),
                first_entry = min(entry_year), last_entry = max(entry_year),
                first_exit = min(exit_year), last_exit = max(exit_year), .groups = "drop"),
    by = "account_id"
  )

# A missing household is an error, not an omitted comparison.
bad_member_counts <- sum(is.na(household_check$actual_members) |
                           is.na(household_check$expected_members) |
                           household_check$actual_members != household_check$expected_members)
bad_householders <- sum(is.na(household_check$householders) | household_check$householders != 1L)
bad_spouses <- sum(is.na(household_check$actual_spouses) |
                     is.na(household_check$expected_spouses) |
                     household_check$actual_spouses != household_check$expected_spouses)
bad_years <- sum(is.na(household_check$first_entry) | is.na(household_check$expected_entry) |
                   is.na(household_check$first_exit) | is.na(household_check$expected_exit) |
                   household_check$first_entry != household_check$expected_entry |
                   household_check$last_entry != household_check$expected_entry |
                   household_check$first_exit != household_check$expected_exit |
                   household_check$last_exit != household_check$expected_exit)
bad_ages <- sum(is.na(members$age_at_entry) | members$age_at_entry < 0L |
                  members$age_at_entry > maximum_age |
                  (members$relationship %in% c("householder", "spouse", "nonrelative") &
                     members$age_at_entry < minimum_adult_age))
duplicate_ids <- sum(duplicated(members$member_id))
duplicate_member_keys <- sum(duplicated(members[c("account_id", "member_number")]))
missing_values <- sum(is.na(members))

expected_counts <- c(sum(households$household_size), nrow(households), rep(0, 8))
actual_counts <- c(nrow(members), n_distinct(members$account_id), duplicate_ids,
                   duplicate_member_keys, missing_values, bad_member_counts,
                   bad_householders, bad_spouses, bad_years, bad_ages)

checks <- tibble(
  step = "05_generate_household_members",
  check = c("Total household members", "Households represented", "Duplicate member IDs",
            "Duplicate household-member keys", "Missing member attributes",
            "Households with incorrect member count", "Households without one householder",
            "Households with incorrect spouse count", "Households with incorrect member years",
            "Members with invalid ages"),
  expected = sprintf("%.0f", expected_counts),
  actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("Member count reconciles to simulated household sizes", "All accounts represented",
              "One unique identifier per person", "One record per member position",
              "Complete demographic attributes", "Each household has its sampled size",
              "Exactly one householder", "Exactly one spouse for married households, none otherwise",
              "Members persist across their household's active years",
              "Ages 0-95; householder, spouse and nonrelative are adults")
)

# Compare the calibrated demographic distributions to the original run.
relationships <- c("child", "householder", "nonrelative", "other_relative", "spouse")
age_breaks <- c(0, 11, 16, 21, 30, 50, 65, Inf)
age_labels <- c("0-10", "11-15", "16-20", "21-29", "30-49", "50-64", "65+")
relationship_counts <- table(factor(members$relationship, levels = relationships))
age_counts <- table(cut(members$age_at_entry, breaks = age_breaks,
                        labels = age_labels, right = FALSE))

diagnostics <- tibble(
  step = "05_generate_household_members",
  check = c(paste("Relationship:", relationships), paste("Age band:", age_labels),
            "Members age 11+", "Members age 16+", "Percent under 18", "Percent age 65+",
            "Mean age"),
  expected = c(paste("Prior run:", c(146311, 202264, 16645, 26100, 80443,
                                     62163, 18648, 31503, 52923, 147741, 72658, 86127,
                                     409600, 390952)),
               "Prior run: 18.7%", "Prior run: 18.3%", "Prior run: 39.63"),
  actual = c(sprintf("%.0f", c(relationship_counts, age_counts,
                               sum(members$age_at_entry >= 11, na.rm = TRUE),
                               sum(members$age_at_entry >= 16, na.rm = TRUE))),
             sprintf("%.1f%%", 100 * mean(members$age_at_entry < 18, na.rm = TRUE)),
             sprintf("%.1f%%", 100 * mean(members$age_at_entry >= 65, na.rm = TRUE)),
             sprintf("%.2f", mean(members$age_at_entry, na.rm = TRUE))),
  status = "INFO",
  purpose = "Compare demographic mix with the original validated simulation"
)

checks <- bind_rows(checks, diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "05_generate_household_members"), checks),
            validation_file)
} else {
  write_csv(checks, validation_file)
}

if (any(checks$status == "FAIL")) {
  record_step(run, "05_generate_household_members.R", "FAIL", "Review validation.csv.")
  stop("Household member validation failed. Review ", validation_file)
}

# 5. Save persistent member records for driver generation.
saveRDS(members, file.path(intermediate_dir, "household_members.rds"))
record_step(run, "05_generate_household_members.R", "PASS",
            paste("ACS", acs_year, "| source:", basename(source_file)))
message("Household members saved: ", file.path(intermediate_dir, "household_members.rds"))
message("Validation: ", validation_file)
