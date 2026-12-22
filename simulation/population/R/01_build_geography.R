# =============================================================================
# 01_build_geography.R
#
# Build the geographic foundation for the synthetic Ohio auto population.
#
# Output:
#   simulation/population/data/processed/ohio_geography.rds
#
# Grain:
#   One row per Ohio Census tract.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(tidycensus)
library(tigris)
library(sf)
library(here)

options(tigris_use_cache = TRUE)

# If needed:
# census_api_key("YOUR_API_KEY", install = TRUE)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

STATE <- "OH"
ACS_YEAR <- 2024

output_file <- here(
  "simulation",
  "population",
  "data",
  "processed",
  "ohio_geography.rds"
)

dir.create(
  dirname(output_file),
  recursive = TRUE,
  showWarnings = FALSE
)


# -----------------------------------------------------------------------------
# Helper functions
# -----------------------------------------------------------------------------

safe_rate <- function(numerator, denominator) {
  if_else(
    !is.na(denominator) & denominator > 0,
    numerator / denominator,
    NA_real_
  )
}


clean_acs <- function(x) {
  # ACS sometimes uses negative sentinel values for unavailable estimates.
  if_else(x < 0, NA_real_, x)
}


sum_or_na <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    sum(x, na.rm = TRUE)
  }
}


# =============================================================================
# 1. Core tract-level ACS characteristics
# =============================================================================

acs_variables <- c(

  # Population / households
  households                = "B11016_001",
  population                = "B01003_001",

  # Income / economic characteristics
  median_household_income   = "B19013_001",

  poverty_universe          = "B17001_001",
  poverty_below             = "B17001_002",

  civilian_labor_force      = "B23025_003",
  unemployed                = "B23025_005",

  # Age
  median_age                = "B01002_001",

  # Housing
  occupied_housing_units    = "B25003_001",
  owner_occupied            = "B25003_002",
  avg_household_size        = "B25010_001",

  # Vehicles available
  vehicle_households        = "B08201_001",
  no_vehicle                = "B08201_002",
  one_vehicle               = "B08201_003",
  two_vehicle               = "B08201_004",
  three_vehicle             = "B08201_005",
  four_plus_vehicle         = "B08201_006",

  # Means of transportation to work
  workers                   = "B08301_001",
  drive_alone               = "B08301_003",
  carpool                   = "B08301_004",
  public_transit            = "B08301_010",
  work_from_home            = "B08301_021",

  # Commute duration
  aggregate_commute_minutes = "B08013_001",
  commute_time_workers      = "B08303_001"
)


acs_lookup <- tibble(
  variable = unname(acs_variables),
  feature = names(acs_variables)
)


acs_core <- get_acs(
  geography = "tract",
  variables = unname(acs_variables),
  state = STATE,
  year = ACS_YEAR,
  survey = "acs5",
  geometry = FALSE,
  cache_table = TRUE
) |>
  select(
    GEOID,
    variable,
    estimate
  ) |>
  left_join(
    acs_lookup,
    by = "variable"
  ) |>
  mutate(
    estimate = clean_acs(estimate)
  ) |>
  select(
    tract_geoid = GEOID,
    feature,
    estimate
  ) |>
  pivot_wider(
    names_from = feature,
    values_from = estimate
  )


# =============================================================================
# 2. Age structure
#
# Build:
#   pct_under_25
#   pct_65_plus
# =============================================================================

male_under_25 <- paste0(
  "B01001_",
  sprintf("%03d", 3:10)
)

female_under_25 <- paste0(
  "B01001_",
  sprintf("%03d", 27:34)
)

male_65_plus <- paste0(
  "B01001_",
  sprintf("%03d", 20:25)
)

female_65_plus <- paste0(
  "B01001_",
  sprintf("%03d", 44:49)
)


age_variables <- c(
  male_under_25,
  female_under_25,
  male_65_plus,
  female_65_plus
)


acs_age <- get_acs(
  geography = "tract",
  variables = age_variables,
  state = STATE,
  year = ACS_YEAR,
  survey = "acs5",
  geometry = FALSE,
  cache_table = TRUE
) |>
  select(
    GEOID,
    variable,
    estimate
  ) |>
  mutate(
    estimate = clean_acs(estimate)
  )


age_summary <- acs_age |>
  group_by(GEOID) |>
  summarize(

    population_under_25 = sum_or_na(
      estimate[
        variable %in% c(
          male_under_25,
          female_under_25
        )
      ]
    ),

    population_65_plus = sum_or_na(
      estimate[
        variable %in% c(
          male_65_plus,
          female_65_plus
        )
      ]
    ),

    .groups = "drop"
  ) |>
  rename(
    tract_geoid = GEOID
  )


# =============================================================================
# 3. Ohio tract geometry
# =============================================================================

ohio_tract_geometry <- tracts(
  state = STATE,
  year = ACS_YEAR,
  cb = FALSE,
  class = "sf"
) |>
  transmute(
    tract_geoid = GEOID,
    county_fips = COUNTYFP,
    tract_name = NAMELSAD,

    # TIGER land area is square meters.
    land_area_sqmi =
      as.numeric(ALAND) / 2,589,988.110336,

    geometry
  )


# -----------------------------------------------------------------------------
# Representative latitude / longitude
#
# Use a point guaranteed to fall inside the tract rather than a geographic
# centroid that could potentially fall outside an irregular polygon.
# -----------------------------------------------------------------------------

tract_points <- ohio_tract_geometry |>
  st_transform(5070) |>
  st_point_on_surface() |>
  st_transform(4326)


coordinates <- st_coordinates(tract_points)


ohio_tract_geometry <- ohio_tract_geometry |>
  mutate(
    longitude = coordinates[, 1],
    latitude = coordinates[, 2]
  )


# =============================================================================
# 4. Attach a student-visible ZCTA
#
# Tracts and ZCTAs do not nest perfectly.
#
# Assign each tract to the ZCTA containing the largest amount of the
# tract's land area.
# =============================================================================

zcta_relationship_url <- paste0(
  "https://www2.census.gov/geo/docs/maps-data/data/rel2020/",
  "zcta520/tab20_zcta520_tract20_natl.txt"
)


tract_zcta <- read_delim(
  zcta_relationship_url,
  delim = "|",
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
) |>

  # Ohio tract GEOIDs begin with Ohio's state FIPS: 39.
  filter(
    str_starts(GEOID_TRACT_20, "39"),
    !is.na(GEOID_ZCTA5_20),
    GEOID_ZCTA5_20 != ""
  ) |>

  mutate(
    overlap_land_area =
      as.numeric(AREALAND_PART)
  ) |>

  group_by(GEOID_TRACT_20) |>

  slice_max(
    order_by = overlap_land_area,
    n = 1,
    with_ties = FALSE
  ) |>

  ungroup() |>

  transmute(
    tract_geoid = GEOID_TRACT_20,
    zcta = GEOID_ZCTA5_20
  )


# =============================================================================
# 5. Build final geographic table
# =============================================================================

ohio_geography <- ohio_tract_geometry |>

  left_join(
    acs_core,
    by = "tract_geoid"
  ) |>

  left_join(
    age_summary,
    by = "tract_geoid"
  ) |>

  left_join(
    tract_zcta,
    by = "tract_geoid"
  ) |>

  mutate(

    # -------------------------------------------------------------------------
    # Urbanicity
    # -------------------------------------------------------------------------

    population_density = safe_rate(
      population,
      land_area_sqmi
    ),


    # -------------------------------------------------------------------------
    # Socioeconomic characteristics
    # -------------------------------------------------------------------------

    poverty_rate = safe_rate(
      poverty_below,
      poverty_universe
    ),

    unemployment_rate = safe_rate(
      unemployed,
      civilian_labor_force
    ),

    owner_occupancy_rate = safe_rate(
      owner_occupied,
      occupied_housing_units
    ),


    # -------------------------------------------------------------------------
    # Population age structure
    # -------------------------------------------------------------------------

    pct_under_25 = safe_rate(
      population_under_25,
      population
    ),

    pct_65_plus = safe_rate(
      population_65_plus,
      population
    ),


    # -------------------------------------------------------------------------
    # Vehicle availability
    # -------------------------------------------------------------------------

    pct_no_vehicle = safe_rate(
      no_vehicle,
      vehicle_households
    ),

    pct_1_vehicle = safe_rate(
      one_vehicle,
      vehicle_households
    ),

    pct_2_vehicle = safe_rate(
      two_vehicle,
      vehicle_households
    ),

    pct_3_vehicle = safe_rate(
      three_vehicle,
      vehicle_households
    ),

    pct_4plus_vehicle = safe_rate(
      four_plus_vehicle,
      vehicle_households
    ),


    # -------------------------------------------------------------------------
    # Commuting
    # -------------------------------------------------------------------------

    drive_alone_rate = safe_rate(
      drive_alone,
      workers
    ),

    carpool_rate = safe_rate(
      carpool,
      workers
    ),

    public_transit_rate = safe_rate(
      public_transit,
      workers
    ),

    work_from_home_rate = safe_rate(
      work_from_home,
      workers
    ),

    mean_commute_time = safe_rate(
      aggregate_commute_minutes,
      commute_time_workers
    ),


    # -------------------------------------------------------------------------
    # Sampling probability for synthetic Year 1 accounts
    #
    # Accounts represent households, so use household counts rather than
    # total population.
    # -------------------------------------------------------------------------

    tract_sampling_weight = case_when(
      !is.na(households) & households > 0 ~
        households / sum(households, na.rm = TRUE),

      TRUE ~ 0
    )
  ) |>

  # Keep the final table reasonably clean.
  select(
    tract_geoid,
    zcta,
    county_fips,
    tract_name,

    households,
    population,

    latitude,
    longitude,
    land_area_sqmi,
    population_density,

    median_household_income,
    poverty_rate,
    unemployment_rate,

    median_age,
    pct_under_25,
    pct_65_plus,

    owner_occupancy_rate,
    avg_household_size,

    pct_no_vehicle,
    pct_1_vehicle,
    pct_2_vehicle,
    pct_3_vehicle,
    pct_4plus_vehicle,

    drive_alone_rate,
    carpool_rate,
    public_transit_rate,
    work_from_home_rate,
    mean_commute_time,

    tract_sampling_weight,

    geometry
  )


# =============================================================================
# 6. Basic validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("OHIO GEOGRAPHY VALIDATION\n")
cat("============================================================\n")

cat(
  "Number of Ohio tracts:",
  nrow(ohio_geography),
  "\n"
)

cat(
  "Total households:",
  format(
    sum(
      ohio_geography$households,
      na.rm = TRUE
    ),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Total population:",
  format(
    sum(
      ohio_geography$population,
      na.rm = TRUE
    ),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Sampling weights sum:",
  sum(
    ohio_geography$tract_sampling_weight,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Missing ZCTAs:",
  sum(
    is.na(ohio_geography$zcta)
  ),
  "\n"
)

cat(
  "Populated tracts missing a ZCTA:",
  ohio_geography |>
    st_drop_geometry() |>
    filter(
      households > 0,
      is.na(zcta)
    ) |>
    nrow(),
  "\n"
)

cat(
  "Missing median household income:",
  sum(
    is.na(
      ohio_geography$median_household_income
    )
  ),
  "\n"
)

cat("============================================================\n\n")


# =============================================================================
# 7. Remove missing feature values
# =============================================================================
ohio_geography <- ohio_geography |>
  filter(
    households > 0,
    !is.na(zcta)
  )

impute_geography <- function(data, variable) {

  data |>
    group_by(zcta) |>
    mutate(
      "{variable}" := if_else(
        is.na(.data[[variable]]),
        median(.data[[variable]], na.rm = TRUE),
        .data[[variable]]
      )
    ) |>
    ungroup() |>

    group_by(county_fips) |>
    mutate(
      "{variable}" := if_else(
        is.na(.data[[variable]]),
        median(.data[[variable]], na.rm = TRUE),
        .data[[variable]]
      )
    ) |>
    ungroup() |>

    mutate(
      "{variable}" := if_else(
        is.na(.data[[variable]]),
        median(.data[[variable]], na.rm = TRUE),
        .data[[variable]]
      )
    )
}

ohio_geography <- ohio_geography |>
  impute_geography("median_household_income") |>
  impute_geography("median_age") |>
  impute_geography("mean_commute_time")

ohio_geography <- ohio_geography |>
  mutate(
    tract_sampling_weight =
      households / sum(households)
  )


# -----------------------------------------------------------------------------
# Check vehicle-availability rates
# -----------------------------------------------------------------------------

vehicle_rate_check <- ohio_geography |>
  st_drop_geometry() |>
  mutate(
    vehicle_rate_sum =
      pct_no_vehicle +
      pct_1_vehicle +
      pct_2_vehicle +
      pct_3_vehicle +
      pct_4plus_vehicle
  ) |>
  summarize(
    min = min(
      vehicle_rate_sum,
      na.rm = TRUE
    ),
    median = median(
      vehicle_rate_sum,
      na.rm = TRUE
    ),
    max = max(
      vehicle_rate_sum,
      na.rm = TRUE
    )
  )

print(vehicle_rate_check)

# =============================================================================
# 8. Save
# =============================================================================

saveRDS(
  ohio_geography,
  output_file
)

cat(
  "\nSaved:\n",
  output_file,
  "\n"
)