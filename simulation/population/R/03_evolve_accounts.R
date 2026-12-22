# =============================================================================
# 03_evolve_accounts.R
#
# Evolve the synthetic Ohio household/account population from Year 1
# through Year 5.
#
# Population growth/shrinkage is driven by recent real Ohio county
# population trends from the Census Population Estimates Program.
#
# Inputs:
#   simulation/population/data/processed/ohio_geography.rds
#   simulation/population/data/output/accounts_year1.rds
#
# Output:
#   simulation/population/data/output/accounts.rds
#
# Grain:
#   One row per persistent synthetic account.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(sf)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

set.seed(20261222)

N_YEARS <- 5

geography_file <- here(
  "simulation",
  "population",
  "data",
  "processed",
  "ohio_geography.rds"
)

year1_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "accounts_year1.rds"
)

output_file <- here(
  "simulation",
  "population",
  "data",
  "output",
  "accounts.rds"
)

dir.create(
  dirname(output_file),
  recursive = TRUE,
  showWarnings = FALSE
)


# =============================================================================
# 1. Read inputs
# =============================================================================

ohio_geography <- readRDS(
  geography_file
) |>
  st_drop_geometry()


accounts_year1 <- readRDS(
  year1_file
) |>
  left_join(
    ohio_geography |>
      select(
        tract_geoid,
        county_fips
      ),
    by = "tract_geoid"
  )


# =============================================================================
# 2. Read latest Census county population estimates
#
# Vintage 2025 provides a consistent 2020-2025 county population series.
# =============================================================================

county_population_url <- paste0(
  "https://www2.census.gov/programs-surveys/popest/",
  "datasets/2020-2025/counties/totals/",
  "co-est2025-alldata.csv"
)


county_growth_raw <- read_csv(
  county_population_url,
  show_col_types = FALSE
)

county_growth <- county_growth_raw |>
  mutate(
    SUMLEV = as.integer(SUMLEV),
    STATE = as.integer(STATE),
    COUNTY = as.integer(COUNTY)
  ) |>
  filter(
    STATE == 39L,
    SUMLEV == 50L,
    COUNTY > 0
  ) |>
  transmute(
    county_fips = sprintf(
      "%03d",
      COUNTY
    ),

    county_name = CTYNAME,

    population_2020 = POPESTIMATE2020,
    population_2025 = POPESTIMATE2025,

    annual_growth_rate =
      (population_2025 / population_2020)^(1 / 5) - 1
  )

print(
  county_growth |>
    select(
      county_fips,
      county_name,
      population_2020,
      population_2025,
      annual_growth_rate
    )
)

cat(
  "\nOhio counties found:",
  nrow(county_growth),
  "\n"
)

stopifnot(
  nrow(county_growth) == 88,
  all(!is.na(county_growth$annual_growth_rate))
)

# =============================================================================
# 3. Validate county growth data
# =============================================================================

stopifnot(
  nrow(county_growth) == 88,
  all(!is.na(county_growth$annual_growth_rate))
)


cat("\n")
cat("============================================================\n")
cat("OHIO COUNTY POPULATION GROWTH\n")
cat("============================================================\n")

cat(
  "Counties:",
  nrow(county_growth),
  "\n"
)

cat(
  "Minimum annual growth:",
  scales::percent(
    min(county_growth$annual_growth_rate),
    accuracy = 0.01
  ),
  "\n"
)

cat(
  "Median annual growth:",
  scales::percent(
    median(county_growth$annual_growth_rate),
    accuracy = 0.01
  ),
  "\n"
)

cat(
  "Maximum annual growth:",
  scales::percent(
    max(county_growth$annual_growth_rate),
    accuracy = 0.01
  ),
  "\n"
)

cat("============================================================\n\n")


# =============================================================================
# 4. Create initial persistent Account table
# =============================================================================

accounts <- accounts_year1 |>
  mutate(
    entry_year = 1L,
    exit_year = N_YEARS
  ) |>
  select(
    account_id,
    entry_year,
    exit_year,
    tract_geoid,
    zcta,
    county_fips
  )


# =============================================================================
# 5. Determine Year 1 synthetic account count by county
#
# Future county targets are based on these Year 1 counts and the county's
# annual population growth rate.
# =============================================================================

county_base <- accounts |>
  count(
    county_fips,
    name = "year1_accounts"
  ) |>
  left_join(
    county_growth,
    by = "county_fips"
  )


# =============================================================================
# 6. Prepare tract sampling distributions within each county
# =============================================================================

tract_weights <- ohio_geography |>
  select(
    county_fips,
    tract_geoid,
    zcta,
    households
  ) |>
  group_by(county_fips) |>
  mutate(
    county_tract_weight =
      households / sum(households)
  ) |>
  ungroup()


# =============================================================================
# 7. Evolve population through Years 2-5
# =============================================================================

next_account_number <- nrow(accounts) + 1L


for (year in 2:N_YEARS) {

  cat(
    "\nGenerating population for Year",
    year,
    "...\n"
  )


  # ---------------------------------------------------------------------------
  # Desired county population for this synthetic year
  # ---------------------------------------------------------------------------

  county_targets <- county_base |>
    mutate(
      target_accounts = round(
        year1_accounts *
          (1 + annual_growth_rate)^(year - 1)
      )
    )


  # ---------------------------------------------------------------------------
  # Current active population immediately before this year's changes
  # ---------------------------------------------------------------------------

  current_counts <- accounts |>
    filter(
      entry_year <= year - 1,
      exit_year >= year - 1
    ) |>
    count(
      county_fips,
      name = "current_accounts"
    )


  county_changes <- county_targets |>
    select(
      county_fips,
      target_accounts
    ) |>
    left_join(
      current_counts,
      by = "county_fips"
    ) |>
    mutate(
      current_accounts =
        replace_na(current_accounts, 0L),

      account_change =
        target_accounts - current_accounts
    )


  # ===========================================================================
  # 7a. Shrinking counties
  #
  # Randomly select existing households to leave the Ohio population.
  # ===========================================================================

  shrinking_counties <- county_changes |>
    filter(account_change < 0)


  if (nrow(shrinking_counties) > 0) {

    for (i in seq_len(nrow(shrinking_counties))) {

      county <- shrinking_counties$county_fips[i]

      n_exit <- abs(
        shrinking_counties$account_change[i]
      )


      eligible_accounts <- accounts |>
        filter(
          county_fips == county,
          entry_year <= year - 1,
          exit_year >= year
        ) |>
        pull(account_id)


      exiting_accounts <- sample(
        eligible_accounts,
        size = n_exit,
        replace = FALSE
      )


      accounts <- accounts |>
        mutate(
          exit_year = if_else(
            account_id %in% exiting_accounts,
            year - 1L,
            exit_year
          )
        )
    }
  }


  # ===========================================================================
  # 7b. Growing counties
  #
  # Generate new households and assign them to tracts according to the ACS
  # household distribution within that county.
  # ===========================================================================

  growing_counties <- county_changes |>
    filter(account_change > 0)


  if (nrow(growing_counties) > 0) {

    new_accounts_list <- vector(
      "list",
      nrow(growing_counties)
    )


    for (i in seq_len(nrow(growing_counties))) {

      county <- growing_counties$county_fips[i]

      n_new <- growing_counties$account_change[i]


      county_tracts <- tract_weights |>
        filter(
          county_fips == county
        )


      sampled_rows <- sample(
        seq_len(nrow(county_tracts)),
        size = n_new,
        replace = TRUE,
        prob = county_tracts$county_tract_weight
      )


      new_ids <- sprintf(
        "A%07d",
        seq(
          from = next_account_number,
          length.out = n_new
        )
      )


      next_account_number <-
        next_account_number + n_new


      new_accounts_list[[i]] <- tibble(

        account_id = new_ids,

        entry_year = year,

        exit_year = N_YEARS,

        tract_geoid =
          county_tracts$tract_geoid[
            sampled_rows
          ],

        zcta =
          county_tracts$zcta[
            sampled_rows
          ],

        county_fips = county
      )
    }


    accounts <- bind_rows(
      accounts,
      bind_rows(new_accounts_list)
    )
  }
}


# =============================================================================
# 8. Validate active population by year
# =============================================================================

population_by_year <- map_dfr(
  1:N_YEARS,
  function(year) {

    accounts |>
      filter(
        entry_year <= year,
        exit_year >= year
      ) |>
      summarize(
        policy_year = year,
        active_accounts = n()
      )
  }
)


cat("\n")
cat("============================================================\n")
cat("SYNTHETIC POPULATION BY YEAR\n")
cat("============================================================\n")

print(
  population_by_year
)

cat("============================================================\n\n")


# =============================================================================
# 9. Validate county targets
# =============================================================================

county_validation <- map_dfr(
  1:N_YEARS,
  function(year) {

    accounts |>
      filter(
        entry_year <= year,
        exit_year >= year
      ) |>
      count(
        county_fips,
        name = "actual_accounts"
      ) |>
      left_join(
        county_base |>
          transmute(
            county_fips,
            expected_accounts = round(
              year1_accounts *
                (1 + annual_growth_rate)^(year - 1)
            )
          ),
        by = "county_fips"
      ) |>
      mutate(
        policy_year = year
      )
  }
)


county_validation_summary <- county_validation |>
  summarize(
    max_absolute_difference =
      max(
        abs(
          actual_accounts -
            expected_accounts
        )
      )
  )


print(
  county_validation_summary
)


# =============================================================================
# 10. Account persistence diagnostics
# =============================================================================

cat(
  "\nTotal unique accounts ever generated:",
  format(
    nrow(accounts),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Accounts entering after Year 1:",
  format(
    sum(accounts$entry_year > 1),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Accounts exiting before Year 5:",
  format(
    sum(accounts$exit_year < N_YEARS),
    big.mark = ","
  ),
  "\n"
)


# =============================================================================
# 11. Save
# =============================================================================

saveRDS(
  accounts,
  output_file
)


cat(
  "\nSaved:\n",
  output_file,
  "\n"
)