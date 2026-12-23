# =============================================================================
# 06_generate_household_members.R
#
# Generate persistent people within each synthetic household.
#
# Household structure is based on:
#   - household type and size generated in 05_generate_households.R
#   - tract-level ACS family structure from B11001
#   - tract median age from ohio_geography.rds
#
# Input:
#   simulation/population/data/output/accounts.rds
#   simulation/population/data/output/households.rds
#   simulation/population/data/processed/ohio_geography.rds
#
# Output:
#   simulation/population/data/output/household_members.rds
#
# Grain:
#   One row per persistent person within an account.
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

households_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "households.rds"
)

geography_file <- here(
  "simulation",
  "population",
  "data",
  "processed",
  "ohio_geography.rds"
)

output_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "household_members.rds"
)


# =============================================================================
# 1. Read data
# =============================================================================

accounts <- readRDS(
  accounts_file
)

households <- readRDS(
  households_file
)

geography <- readRDS(
  geography_file
) |>
  sf::st_drop_geometry()


# =============================================================================
# 2. Pull ACS family structure
#
# B11001:
#   _003 = Married-couple family
#   _005 = Male householder, no spouse present
#   _006 = Female householder, no spouse present
#
# We only need the probability that a family household is married-couple.
# Nonfamily structure is already implied by household size:
#   size 1  -> living alone
#   size >1 -> shared nonfamily household
# =============================================================================

family_vars <- c(
  married_couple = "B11001_003",
  other_family_male = "B11001_005",
  other_family_female = "B11001_006"
)


family_structure <- get_acs(
  geography = "tract",
  variables = family_vars,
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
  ) |>

  mutate(

    family_total =
      married_couple +
      other_family_male +
      other_family_female,

    p_married_couple = if_else(
      family_total > 0,
      married_couple / family_total,
      NA_real_
    )
  )


# Statewide fallback for sparse tracts
statewide_p_married <- family_structure |>
  summarise(
    married = sum(married_couple),
    total = sum(family_total)
  ) |>
  summarise(
    p = married / total
  ) |>
  pull(p)


# =============================================================================
# 3. Build household-level structure
# =============================================================================

household_structure <- households |>

  left_join(
    accounts |>
      select(
        account_id,
        tract_geoid
      ),
    by = "account_id"
  ) |>

  left_join(
    geography |>
      select(
        tract_geoid,
        median_age,
        pct_65_plus
      ),
    by = "tract_geoid"
  ) |>

  left_join(
    family_structure |>
      select(
        tract_geoid,
        p_married_couple
      ),
    by = "tract_geoid"
  ) |>

  mutate(

    p_married_couple = replace_na(
      p_married_couple,
      statewide_p_married
    ),

    household_subtype = case_when(

      household_type == "nonfamily" &
        household_size == 1 ~
        "living_alone",

      household_type == "nonfamily" &
        household_size > 1 ~
        "shared_nonfamily",

      household_type == "family" &
        runif(n()) < p_married_couple ~
        "married_couple",

      household_type == "family" ~
        "other_family"

    )
  )


## =============================================================================
# 4. Generate householder age
#
# Use tract age characteristics to create a realistic mix of working-age and
# senior-headed households.
# =============================================================================

household_structure <- household_structure |>

  mutate(

    # Senior households are more common in tracts with larger 65+ populations.
    #
    # Scale upward slightly because householders are more likely to be older
    # than a randomly selected resident.
    senior_household_multiplier = case_when(
      household_size == 1 ~ 1.40,
      household_size == 2 ~ 1.25,
      household_size == 3 ~ 0.70,
      household_size == 4 ~ 0.40,
      household_size >= 5 ~ 0.30
    ),

    p_senior_householder = pmin(
      pct_65_plus * 1.35 * senior_household_multiplier,
      0.75
    ),

    senior_householder =
      runif(n()) <
      p_senior_householder,

    householder_age = case_when(

      senior_householder ~
        round(
          rnorm(
            n(),
            mean = 73,
            sd = 7
          )
        ),

      household_subtype == "shared_nonfamily" ~
        round(
          rnorm(
            n(),
            mean = pmax(median_age - 3, 25),
            sd = 12
          )
        ),

      TRUE ~
        round(
          rnorm(
            n(),
            mean = pmax(median_age + 2, 30),
            sd = 12
          )
        )
    ),

    householder_age = pmax(
      householder_age,
      18
    ),

    householder_age = pmin(
      householder_age,
      95
    )
  )


# =============================================================================
# 5. Expand households into individual members
# =============================================================================

members <- household_structure |>

  select(
    account_id,
    entry_year,
    exit_year,
    household_type,
    household_subtype,
    household_size,
    householder_age
  ) |>

  uncount(
    household_size,
    .id = "member_number"
  )


# =============================================================================
# 6. Assign relationships
# =============================================================================

members <- members |>

  mutate(

    relationship_random = runif(n()),

    relationship = case_when(

      # Every household has exactly one householder
      member_number == 1 ~
        "householder",

      # Second member of married-couple household is spouse
      household_subtype == "married_couple" &
        member_number == 2 ~
        "spouse",

      # Remaining family members are mostly children,
      # with some other relatives
      household_type == "family" &
        relationship_random < 0.85 ~
        "child",

      household_type == "family" ~
        "other_relative",

      # Additional members of nonfamily households are unrelated
      household_type == "nonfamily" ~
        "nonrelative",

      TRUE ~
        NA_character_
    )
  )


# =============================================================================
# 7. Generate member ages
#
# Ages are generated conditionally on the householder age so that members
# within a household have a realistic age relationship.
# =============================================================================

n_members <- nrow(members)


members <- members |>

  mutate(

    # Random variables used by the relationship-specific age rules
    spouse_age_difference =
      round(rnorm(n_members, 0, 4)),

    child_generation_gap =
      sample(
        22:38,
        n_members,
        replace = TRUE
      ),

    nonrelative_age_difference =
      round(rnorm(n_members, 0, 10)),

    other_relative_age_difference =
      round(rnorm(n_members, 0, 20)),

    age_at_entry = case_when(

      relationship == "householder" ~
        householder_age,

      relationship == "spouse" ~
        householder_age +
        spouse_age_difference,

      relationship == "child" ~
        householder_age -
        child_generation_gap,

      relationship == "nonrelative" ~
        householder_age +
        nonrelative_age_difference,

      relationship == "other_relative" ~
        householder_age +
        other_relative_age_difference

    ),

    # Children cannot have negative ages
    age_at_entry = if_else(
      relationship == "child",
      pmax(age_at_entry, 0),
      age_at_entry
    ),

    # Spouses and unrelated household members are adults
    age_at_entry = if_else(
      relationship %in% c(
        "spouse",
        "nonrelative"
      ),
      pmax(age_at_entry, 18),
      age_at_entry
    ),

    # Other relatives may be children or adults, but cannot have negative ages
    age_at_entry = if_else(
      relationship == "other_relative",
      pmax(age_at_entry, 0),
      age_at_entry
    ),

    # Cap very old simulated ages
    age_at_entry = pmin(
      age_at_entry,
      95
    ),

    age_at_entry = as.integer(
      age_at_entry
    )
  )

cat(
  "Members with impossible ages:",
  sum(
    members$age_at_entry < 0 |
    members$age_at_entry > 95
  ),
  "\n"
)

# =============================================================================
# 8. Create persistent member IDs
# =============================================================================

members <- members |>

  arrange(
    account_id,
    member_number
  ) |>

  mutate(
    member_id = sprintf(
      "M%07d",
      row_number()
    )
  ) |>

  select(
    member_id,
    account_id,
    member_number,
    relationship,
    age_at_entry,
    entry_year,
    exit_year
  )


# =============================================================================
# 9. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("HOUSEHOLD MEMBER VALIDATION\n")
cat("============================================================\n")


cat(
  "Total members:",
  format(
    nrow(members),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Unique member IDs:",
  format(
    n_distinct(members$member_id),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Households represented:",
  format(
    n_distinct(members$account_id),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Missing relationships:",
  sum(is.na(members$relationship)),
  "\n"
)


cat(
  "Missing ages:",
  sum(is.na(members$age_at_entry)),
  "\n"
)

cat(
  "\nAge-band distribution:\n"
)

print(
  members |>
    mutate(
      age_band = case_when(
        age_at_entry < 11 ~ "0-10",
        age_at_entry < 16 ~ "11-15",
        age_at_entry < 21 ~ "16-20",
        age_at_entry < 30 ~ "21-29",
        age_at_entry < 50 ~ "30-49",
        age_at_entry < 65 ~ "50-64",
        TRUE ~ "65+"
      )
    ) |>
    count(age_band) |>
    mutate(
      pct = n / sum(n)
    )
)

cat(
  "\nPercent under 18:",
  round(
    mean(members$age_at_entry < 18) * 100,
    1
  ),
  "%\n"
)

cat(
  "Percent age 65+:",
  round(
    mean(members$age_at_entry >= 65) * 100,
    1
  ),
  "%\n"
)



# -----------------------------------------------------------------------------
# Relationship distribution
# -----------------------------------------------------------------------------

cat(
  "\nRelationship distribution:\n"
)

print(
  members |>
    count(
      relationship
    ) |>
    mutate(
      pct = n / sum(n)
    )
)


# -----------------------------------------------------------------------------
# Age distribution
# -----------------------------------------------------------------------------

cat(
  "\nAge summary at household entry:\n"
)

print(
  summary(
    members$age_at_entry
  )
)


cat(
  "\nMembers age 11+ at household entry:",
  format(
    sum(members$age_at_entry >= 11),
    big.mark = ","
  ),
  "\n"
)


cat(
  "Members age 16+ at household entry:",
  format(
    sum(members$age_at_entry >= 16),
    big.mark = ","
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Verify household size
# -----------------------------------------------------------------------------

household_size_check <- members |>

  count(
    account_id,
    name = "generated_members"
  ) |>

  left_join(
    households |>
      select(
        account_id,
        household_size
      ),
    by = "account_id"
  ) |>

  mutate(
    difference =
      generated_members -
      household_size
  )


cat(
  "\nHouseholds with incorrect member count:",
  sum(
    household_size_check$difference != 0
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Exactly one householder per account
# -----------------------------------------------------------------------------

householder_check <- members |>

  group_by(
    account_id
  ) |>

  summarise(
    householders = sum(
      relationship == "householder"
    ),
    .groups = "drop"
  )


cat(
  "Households without exactly one householder:",
  sum(
    householder_check$householders != 1
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# Married-couple households have exactly one spouse
# -----------------------------------------------------------------------------

married_accounts <- household_structure |>

  filter(
    household_subtype == "married_couple"
  ) |>

  pull(
    account_id
  )


spouse_check <- members |>

  filter(
    account_id %in% married_accounts
  ) |>

  group_by(
    account_id
  ) |>

  summarise(
    spouses = sum(
      relationship == "spouse"
    ),
    .groups = "drop"
  )


cat(
  "Married-couple households without exactly one spouse:",
  sum(
    spouse_check$spouses != 1
  ),
  "\n"
)


cat("============================================================\n\n")


# =============================================================================
# 10. Save
# =============================================================================

saveRDS(
  members,
  output_file
)


cat(
  "Saved:\n",
  output_file,
  "\n"
)