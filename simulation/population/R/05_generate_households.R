# =============================================================================
# 05_generate_households.R
#
# Generate persistent household characteristics for each synthetic account.
#
# Household type and household size are sampled from tract-level ACS
# distributions using table B11016: Household Type by Household Size.
#
# Input:
#   simulation/population/data/output/accounts.rds
#
# Output:
#   simulation/population/data/output/households.rds
#
# Grain:
#   One row per account / household.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(tidycensus)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

set.seed(20261223)

ACS_YEAR <- 2024


accounts_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "accounts.rds"
)

output_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "households.rds"
)

dir.create(
  dirname(output_file),
  recursive = TRUE,
  showWarnings = FALSE
)


# =============================================================================
# 1. Read accounts
# =============================================================================

accounts <- readRDS(
  accounts_file
)


stopifnot(
  nrow(accounts) > 0,
  n_distinct(accounts$account_id) == nrow(accounts),
  !any(is.na(accounts$tract_geoid))
)


# =============================================================================
# 2. Pull tract-level ACS household-size distributions
#
# ACS B11016:
#   Household Type by Household Size
#
# Family households:
#   2, 3, 4, 5, 6, 7+ persons
#
# Nonfamily households:
#   1, 2, 3, 4, 5, 6, 7+ persons
# =============================================================================

household_vars <- c(

  # Family households
  family_2 = "B11016_003",
  family_3 = "B11016_004",
  family_4 = "B11016_005",
  family_5 = "B11016_006",
  family_6 = "B11016_007",
  family_7plus = "B11016_008",

  # Nonfamily households
  nonfamily_1 = "B11016_010",
  nonfamily_2 = "B11016_011",
  nonfamily_3 = "B11016_012",
  nonfamily_4 = "B11016_013",
  nonfamily_5 = "B11016_014",
  nonfamily_6 = "B11016_015",
  nonfamily_7plus = "B11016_016"
)


acs_households <- get_acs(
  geography = "tract",
  variables = household_vars,
  state = "OH",
  survey = "acs5",
  year = ACS_YEAR,
  geometry = FALSE,
  cache_table = TRUE
) |>

  select(
    GEOID,
    variable,
    estimate
  ) |>

  mutate(
    estimate = pmax(
      estimate,
      0
    )
  ) |>

  pivot_wider(
    names_from = variable,
    values_from = estimate,
    values_fill = 0
  ) |>

  rename(
    tract_geoid = GEOID
  )


# =============================================================================
# 3. Convert ACS counts to sampling probabilities
# =============================================================================

acs_households_long <- acs_households |>

  pivot_longer(
    cols = -tract_geoid,
    names_to = "household_category",
    values_to = "households"
  ) |>

  mutate(

    household_type = if_else(
      str_starts(
        household_category,
        "family_"
      ),
      "family",
      "nonfamily"
    ),

    household_size = case_when(
      str_detect(household_category, "_1$") ~ 1L,
      str_detect(household_category, "_2$") ~ 2L,
      str_detect(household_category, "_3$") ~ 3L,
      str_detect(household_category, "_4$") ~ 4L,
      str_detect(household_category, "_5$") ~ 5L,
      str_detect(household_category, "_6$") ~ 6L,
      str_detect(household_category, "7plus$") ~ 7L,
      TRUE ~ NA_integer_
    )
  ) |>

  group_by(
    tract_geoid
  ) |>

  mutate(
    probability = households / sum(households)
  ) |>

  ungroup()


# =============================================================================
# 4. Handle any tracts with unusable ACS household distributions
#
# For sparse tracts where B11016 does not produce a usable distribution,
# fall back to the statewide Ohio distribution.
# =============================================================================

statewide_distribution <- acs_households_long |>

  group_by(
    household_category,
    household_type,
    household_size
  ) |>

  summarise(
    households = sum(
      households,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>

  mutate(
    probability =
      households /
      sum(households)
  )


valid_tracts <- acs_households_long |>

  group_by(
    tract_geoid
  ) |>

  summarise(
    total_households = sum(
      households,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>

  filter(
    total_households > 0
  ) |>

  pull(
    tract_geoid
  )


# =============================================================================
# 5. Sample one household category for each account
# =============================================================================

sample_household_category <- function(tract) {

  if (tract %in% valid_tracts) {

    dist <- acs_households_long |>
      filter(
        tract_geoid == tract
      )

  } else {

    dist <- statewide_distribution
  }

  sample(
    dist$household_category,
    size = 1,
    prob = dist$probability
  )
}


households <- accounts |>

  select(
    account_id,
    entry_year,
    exit_year,
    tract_geoid
  ) |>

  mutate(
    household_category = map_chr(
      tract_geoid,
      sample_household_category
    )
  ) |>

  mutate(

    household_type = if_else(
      str_starts(
        household_category,
        "family_"
      ),
      "family",
      "nonfamily"
    ),

    household_size = case_when(
      str_detect(household_category, "_1$") ~ 1L,
      str_detect(household_category, "_2$") ~ 2L,
      str_detect(household_category, "_3$") ~ 3L,
      str_detect(household_category, "_4$") ~ 4L,
      str_detect(household_category, "_5$") ~ 5L,
      str_detect(household_category, "_6$") ~ 6L,
      str_detect(household_category, "7plus$") ~ 7L,
      TRUE ~ NA_integer_
    )
  ) |>

  select(
    account_id,
    entry_year,
    exit_year,
    household_type,
    household_size
  )


# =============================================================================
# 6. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("HOUSEHOLD VALIDATION\n")
cat("============================================================\n")


cat(
  "Total households:",
  format(
    nrow(households),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Unique accounts:",
  format(
    n_distinct(households$account_id),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Missing household types:",
  sum(is.na(households$household_type)),
  "\n"
)


cat(
  "Missing household sizes:",
  sum(is.na(households$household_size)),
  "\n"
)


cat(
  "\nHousehold type distribution:\n"
)

print(
  households |>
    count(
      household_type
    ) |>
    mutate(
      pct = n / sum(n)
    )
)


cat(
  "\nHousehold size distribution:\n"
)

print(
  households |>
    count(
      household_size
    ) |>
    mutate(
      pct = n / sum(n)
    )
)


cat(
  "\nAverage household size:",
  round(
    mean(households$household_size),
    3
  ),
  "\n"
)


cat(
  "Accounts missing household records:",
  sum(
    !accounts$account_id %in%
      households$account_id
  ),
  "\n"
)


cat("============================================================\n\n")


# =============================================================================
# 7. Save
# =============================================================================

saveRDS(
  households,
  output_file
)


cat(
  "Saved:\n",
  output_file,
  "\n"
)