# Sample one persistent household type and size per synthetic account.

library(dplyr)
library(tidyr)
library(readr)
library(tidycensus)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
state <- run$parameters$state
acs_year <- run$parameters$acs_year
seed <- run$parameters$seeds[["households"]]
archived_snapshot <- "" # Optional archived household_size_inputs.rds.
source_file <- file.path(run$directory, "source_data", "household_size_inputs.rds")
accounts_file <- file.path(run$directory, "intermediate", "accounts.rds")
output_file <- file.path(run$directory, "intermediate", "households.rds")
validation_file <- file.path(run$directory, "validation.csv")

# ACS B11016: household type by household size; 7+ persons are represented as 7.
household_vars <- c(
  family_2 = "B11016_003", family_3 = "B11016_004", family_4 = "B11016_005",
  family_5 = "B11016_006", family_6 = "B11016_007", family_7plus = "B11016_008",
  nonfamily_1 = "B11016_010", nonfamily_2 = "B11016_011",
  nonfamily_3 = "B11016_012", nonfamily_4 = "B11016_013",
  nonfamily_5 = "B11016_014", nonfamily_6 = "B11016_015",
  nonfamily_7plus = "B11016_016"
)

# 1. Read the account population and preserve the ACS estimates.
accounts <- readRDS(accounts_file)
stopifnot(nrow(accounts) > 0L, !anyDuplicated(accounts$account_id),
          !anyNA(accounts$tract_geoid))

if (!file.exists(source_file)) {
  if (nzchar(archived_snapshot)) {
    if (!file.copy(archived_snapshot, source_file)) stop("Could not copy archived household data.")
  } else {
    estimates <- get_acs(geography = "tract", variables = household_vars,
                         state = state, survey = "acs5", year = acs_year,
                         geometry = FALSE, cache_table = TRUE)
    saveRDS(list(state = state, acs_year = acs_year, acquired_on = Sys.Date(),
                 estimates = estimates), source_file)
  }
}
inputs <- readRDS(source_file)
stopifnot(identical(inputs$state, state), identical(inputs$acs_year, acs_year))

# 2. Prepare sampling distributions, preserving the original ACS category order.
category_type <- function(category) if_else(startsWith(category, "family_"), "family", "nonfamily")
category_size <- function(category) as.integer(sub("7plus", "7", sub(".*_", "", category)))

acs_households <- inputs$estimates |>
  select(GEOID, variable, estimate) |>
  mutate(estimate = pmax(estimate, 0)) |>
  pivot_wider(names_from = variable, values_from = estimate, values_fill = 0) |>
  rename(tract_geoid = GEOID) |>
  pivot_longer(cols = -tract_geoid, names_to = "household_category", values_to = "households") |>
  mutate(household_type = category_type(household_category),
         household_size = category_size(household_category)) |>
  group_by(tract_geoid) |>
  mutate(probability = households / sum(households)) |>
  ungroup()

# Use statewide proportions when a tract has no usable household distribution.
statewide <- acs_households |>
  group_by(household_category, household_type, household_size) |>
  summarise(households = sum(households, na.rm = TRUE), .groups = "drop") |>
  mutate(probability = households / sum(households))

valid_tracts <- acs_households |>
  group_by(tract_geoid) |>
  summarise(usable = all(is.finite(probability)) & sum(probability) > 0,
            .groups = "drop") |>
  filter(usable) |>
  pull(tract_geoid)

# Split once rather than filtering the complete ACS table for every account.
# Retain one draw per account in the same account order as the original script.
valid_distributions <- filter(acs_households, tract_geoid %in% valid_tracts)
tract_distributions <- split(valid_distributions, valid_distributions$tract_geoid)

stopifnot(all(is.finite(statewide$probability)),
          all(statewide$probability >= 0), sum(statewide$probability) > 0)

set.seed(seed)
sample_category <- function(tract) {
  dist <- tract_distributions[[tract]]
  if (is.null(dist)) dist <- statewide
  sample(dist$household_category, size = 1L, prob = dist$probability)
}

# 3. Sample the household category and retain the persistent household table.
households <- accounts |>
  transmute(account_id, entry_year, exit_year,
            household_category = vapply(tract_geoid, sample_category, character(1), USE.NAMES = FALSE),
            household_type = category_type(household_category),
            household_size = category_size(household_category)) |>
  select(-household_category)

# 4. Validate relationships, eligible household sizes and portfolio composition.
missing_accounts <- sum(!accounts$account_id %in% households$account_id)
unexpected_accounts <- sum(!households$account_id %in% accounts$account_id)
duplicate_accounts <- sum(duplicated(households$account_id))
missing_values <- sum(is.na(households))
invalid_categories <- sum(
  !households$household_type %in% c("family", "nonfamily") |
    households$household_size < 1L | households$household_size > 7L |
    (households$household_type == "family" & households$household_size < 2L),
  na.rm = TRUE
)
incorrect_years <- sum(households$entry_year != accounts$entry_year |
                         households$exit_year != accounts$exit_year, na.rm = TRUE)

checks <- tibble(
  step = "04_generate_households",
  check = c("Household records", "Duplicate account keys", "Accounts without a household",
            "Unexpected household accounts", "Missing household attributes",
            "Invalid type-size combinations", "Incorrect entry or exit years"),
  expected = sprintf("%.0f", c(nrow(accounts), rep(0, 6))),
  actual = sprintf("%.0f", c(nrow(households), duplicate_accounts, missing_accounts,
                            unexpected_accounts, missing_values, invalid_categories,
                            incorrect_years)),
  status = if_else(c(nrow(households) == nrow(accounts), duplicate_accounts == 0,
                      missing_accounts == 0, unexpected_accounts == 0,
                      missing_values == 0, invalid_categories == 0,
                      incorrect_years == 0), "PASS", "FAIL"),
  purpose = c("One household per persistent account", "Unique household account key",
              "All accounts represented", "All households reference known accounts",
              "Complete household information", "Valid ACS household categories",
              "Household persists over the account's lifetime")
)

# These are descriptive comparisons with the previously validated simulation,
# not hard pass/fail thresholds for a new synthetic population.
prior_size_counts <- c(64559, 69750, 28560, 23035, 10409, 3818, 2133)
size_counts <- tabulate(households$household_size, nbins = 7L)

diagnostics <- tibble(
  step = "04_generate_households",
  check = c("Family households", "Nonfamily households",
            paste("Household size", 1:7), "Average household size",
            "Accounts using statewide fallback"),
  expected = c("Prior run: 123965", "Prior run: 78299",
               paste("Prior run:", prior_size_counts), "Prior run: 2.332",
               "Descriptive"),
  actual = c(sprintf("%.0f", c(sum(households$household_type == "family", na.rm = TRUE),
                               sum(households$household_type == "nonfamily", na.rm = TRUE),
                               size_counts)),
             sprintf("%.3f", mean(households$household_size, na.rm = TRUE)),
             sprintf("%.0f", sum(!accounts$tract_geoid %in% valid_tracts))),
  status = "INFO",
  purpose = c(rep("Compare household type mix with previous simulation", 2),
              rep("Compare household size mix with previous simulation", 7),
              "Overall household composition",
              "Identifies accounts assigned the statewide rather than tract distribution")
)

checks <- bind_rows(checks, diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "04_generate_households"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}

if (any(checks$status == "FAIL")) {
  record_step(run, "04_generate_households.R", "FAIL", "Review validation.csv.")
  stop("Household validation failed. Review ", validation_file)
}

# 5. Save the household population for household-member generation.
saveRDS(households, output_file)
record_step(run, "04_generate_households.R", "PASS",
            paste("ACS", acs_year, "| source:", basename(source_file)))
message("Households saved: ", output_file)
message("Validation: ", validation_file)
