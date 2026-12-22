# =============================================================================
# 02_generate_accounts.R
#
# Generate the Year 1 synthetic account population.
#
# Input:
#   simulation/population/data/processed/ohio_geography.rds
#
# Output:
#   simulation/population/data/output/accounts_year1.rds
#
# Grain:
#   One row per synthetic household/account.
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

N_ACCOUNTS <- 200000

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
  "accounts_year1.rds"
)

dir.create(
  dirname(output_file),
  recursive = TRUE,
  showWarnings = FALSE
)


# =============================================================================
# 1. Read geographic population
# =============================================================================

ohio_geography <- readRDS(
  geography_file
) |>
  st_drop_geometry()


# =============================================================================
# 2. Validate sampling weights
# =============================================================================

stopifnot(
  nrow(ohio_geography) > 0,
  all(!is.na(ohio_geography$tract_sampling_weight)),
  all(ohio_geography$tract_sampling_weight >= 0)
)

weight_sum <- sum(
  ohio_geography$tract_sampling_weight
)

if (!isTRUE(all.equal(weight_sum, 1, tolerance = 1e-8))) {
  stop(
    paste(
      "tract_sampling_weight does not sum to 1.",
      "Current sum:",
      weight_sum
    )
  )
}


# =============================================================================
# 3. Sample Year 1 account locations
#
# Each account represents one household.
#
# Tracts are selected with probability proportional to the ACS household
# count for that tract.
# =============================================================================

sampled_tract_rows <- sample(
  x = seq_len(nrow(ohio_geography)),
  size = N_ACCOUNTS,
  replace = TRUE,
  prob = ohio_geography$tract_sampling_weight
)


accounts_year1 <- tibble(

  account_id = sprintf(
    "A%07d",
    seq_len(N_ACCOUNTS)
  ),

  entry_year = 1L,

  tract_geoid =
    ohio_geography$tract_geoid[
      sampled_tract_rows
    ],

  zcta =
    ohio_geography$zcta[
      sampled_tract_rows
    ]
)


# =============================================================================
# 4. Basic validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("YEAR 1 ACCOUNT VALIDATION\n")
cat("============================================================\n")

cat(
  "Accounts generated:",
  format(
    nrow(accounts_year1),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Unique account IDs:",
  format(
    n_distinct(accounts_year1$account_id),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Distinct Census tracts represented:",
  n_distinct(accounts_year1$tract_geoid),
  "\n"
)

cat(
  "Distinct ZCTAs represented:",
  n_distinct(accounts_year1$zcta),
  "\n"
)

cat(
  "Missing tract GEOIDs:",
  sum(is.na(accounts_year1$tract_geoid)),
  "\n"
)

cat(
  "Missing ZCTAs:",
  sum(is.na(accounts_year1$zcta)),
  "\n"
)

zcta_validation <- accounts_year1 |>
  count(
    zcta,
    name = "simulated_accounts"
  ) |>
  left_join(
    ohio_geography |>
      sf::st_drop_geometry() |>
      group_by(zcta) |>
      summarize(
        households = sum(households),
        .groups = "drop"
      ),
    by = "zcta"
  ) |>
  mutate(
    expected_share =
      households / sum(households),

    simulated_share =
      simulated_accounts / sum(simulated_accounts)
  )

cor(
  zcta_validation$expected_share,
  zcta_validation$simulated_share
)

cat("============================================================\n\n")


# =============================================================================
# 5. Compare simulated geographic distribution with ACS household distribution
# =============================================================================

tract_validation <- accounts_year1 |>
  count(
    tract_geoid,
    name = "simulated_accounts"
  ) |>
  right_join(
    ohio_geography |>
      select(
        tract_geoid,
        households,
        tract_sampling_weight
      ),
    by = "tract_geoid"
  ) |>
  mutate(
    simulated_accounts = replace_na(
      simulated_accounts,
      0L
    ),

    simulated_share =
      simulated_accounts /
      sum(simulated_accounts),

    expected_accounts =
      N_ACCOUNTS *
      tract_sampling_weight
  )


cat(
  "Correlation between expected and simulated tract account counts:",
  cor(
    tract_validation$expected_accounts,
    tract_validation$simulated_accounts
  ),
  "\n\n"
)


# =============================================================================
# 6. Show largest simulated tracts
# =============================================================================

largest_tracts <- tract_validation |>
  arrange(
    desc(simulated_accounts)
  ) |>
  slice_head(
    n = 10
  )

print(
  largest_tracts
)


# =============================================================================
# 7. Save
# =============================================================================

saveRDS(
  accounts_year1,
  output_file
)

cat(
  "\nSaved:\n",
  output_file,
  "\n"
)