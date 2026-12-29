# Build the Ohio tract-level geography used throughout the synthetic population.

library(dplyr)
library(tidyr)
library(readr)
library(tidycensus)
library(tigris)
library(sf)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
state <- run$parameters$state
state_fips <- run$parameters$state_fips
acs_year <- run$parameters$acs_year
archived_snapshot <- run$parameters$geography_source_snapshot
source_dir <- file.path(run$directory, "source_data")
intermediate_dir <- file.path(run$directory, "intermediate")
source_file <- file.path(source_dir, "geography_inputs.rds")
output_file <- file.path(intermediate_dir, "ohio_geography.rds")
validation_file <- file.path(run$directory, "validation.csv")
options(tigris_use_cache = TRUE)

# ACS variable codes: 2020–2024 ACS five-year estimates.
acs_variables <- c(
  households = "B11016_001", population = "B01003_001",
  median_household_income = "B19013_001",
  poverty_universe = "B17001_001", poverty_below = "B17001_002",
  civilian_labor_force = "B23025_003", unemployed = "B23025_005",
  median_age = "B01002_001",
  occupied_housing_units = "B25003_001", owner_occupied = "B25003_002",
  avg_household_size = "B25010_001",
  vehicle_households = "B08201_001", no_vehicle = "B08201_002",
  one_vehicle = "B08201_003", two_vehicle = "B08201_004",
  three_vehicle = "B08201_005", four_plus_vehicle = "B08201_006",
  workers = "B08301_001", drive_alone = "B08301_003",
  carpool = "B08301_004", public_transit = "B08301_010",
  work_from_home = "B08301_021",
  aggregate_commute_minutes = "B08013_001",
  commute_time_workers = "B08303_001"
)
under_25 <- paste0("B01001_", sprintf("%03d", c(3:10, 27:34)))
age_65_plus <- paste0("B01001_", sprintf("%03d", c(20:25, 44:49)))
relationship_url <- paste0(
  "https://www2.census.gov/geo/docs/maps-data/data/rel2020/",
  "zcta520/tab20_zcta520_tract20_natl.txt"
)
impute_fields <- c("median_household_income", "median_age", "mean_commute_time")
weight_tolerance <- 1e-8

# 1. Preserve the external source data. Reuse the run's snapshot on reruns.
dir.create(source_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(intermediate_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(source_file)) {
  if (nzchar(archived_snapshot)) {
    if (!file.copy(archived_snapshot, source_file)) stop("Could not copy archived geography inputs.")
  } else {
    inputs <- list(
      state = state, acs_year = acs_year, acquired_on = Sys.Date(),
      relationship_url = relationship_url,
      acs_core = get_acs(geography = "tract", variables = unname(acs_variables),
                         state = state, year = acs_year, survey = "acs5",
                         geometry = FALSE, cache_table = TRUE),
      acs_age = get_acs(geography = "tract", variables = c(under_25, age_65_plus),
                        state = state, year = acs_year, survey = "acs5",
                        geometry = FALSE, cache_table = TRUE),
      tracts = tracts(state = state, year = acs_year, cb = FALSE, class = "sf"),
      relationships = read_delim(relationship_url, delim = "|",
                                 col_types = cols(.default = col_character())) |>
        filter(startsWith(GEOID_TRACT_20, state_fips))
    )
    saveRDS(inputs, source_file)
  }
}
inputs <- readRDS(source_file)
stopifnot(identical(inputs$state, state), identical(inputs$acs_year, acs_year))

# 2. Prepare tract-level Census characteristics.
# Negative ACS sentinel estimates represent unavailable data.
clean_estimate <- function(x) if_else(x < 0, NA_real_, x)
sum_available <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
rate <- function(numerator, denominator) {
  if_else(!is.na(denominator) & denominator > 0,
          numerator / denominator, NA_real_)
}

acs_core <- inputs$acs_core |>
  select(GEOID, variable, estimate) |>
  mutate(feature = names(acs_variables)[match(variable, acs_variables)],
         estimate = clean_estimate(estimate)) |>
  select(tract_geoid = GEOID, feature, estimate) |>
  pivot_wider(names_from = feature, values_from = estimate)

acs_age <- inputs$acs_age |>
  mutate(estimate = clean_estimate(estimate)) |>
  group_by(tract_geoid = GEOID) |>
  summarise(
    population_under_25 = sum_available(estimate[variable %in% under_25]),
    population_65_plus = sum_available(estimate[variable %in% age_65_plus]),
    .groups = "drop"
  )

# 3. Attach geographic coordinates and the dominant land-area ZCTA.
tract_geo <- inputs$tracts |>
  transmute(tract_geoid = GEOID, county_fips = COUNTYFP, tract_name = NAMELSAD,
            land_area_sqmi = as.numeric(ALAND) / 2589988.110336, geometry)
points <- tract_geo |>
  st_transform(5070) |>
  st_point_on_surface() |>
  st_transform(4326) |>
  st_coordinates()

tract_geo <- tract_geo |>
  mutate(longitude = points[, 1], latitude = points[, 2])

tract_zcta <- inputs$relationships |>
  filter(!is.na(GEOID_ZCTA5_20), GEOID_ZCTA5_20 != "") |>
  mutate(overlap_land_area = as.numeric(AREALAND_PART)) |>
  group_by(GEOID_TRACT_20) |>
  slice_max(overlap_land_area, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(tract_geoid = GEOID_TRACT_20, zcta = GEOID_ZCTA5_20)

# 4. Derive geographic predictors and household-based sampling weights.
geography <- tract_geo |>
  left_join(acs_core, by = "tract_geoid") |>
  left_join(acs_age, by = "tract_geoid") |>
  left_join(tract_zcta, by = "tract_geoid") |>
  mutate(
    population_density = rate(population, land_area_sqmi),
    poverty_rate = rate(poverty_below, poverty_universe),
    unemployment_rate = rate(unemployed, civilian_labor_force),
    owner_occupancy_rate = rate(owner_occupied, occupied_housing_units),
    pct_under_25 = rate(population_under_25, population),
    pct_65_plus = rate(population_65_plus, population),
    pct_no_vehicle = rate(no_vehicle, vehicle_households),
    pct_1_vehicle = rate(one_vehicle, vehicle_households),
    pct_2_vehicle = rate(two_vehicle, vehicle_households),
    pct_3_vehicle = rate(three_vehicle, vehicle_households),
    pct_4plus_vehicle = rate(four_plus_vehicle, vehicle_households),
    drive_alone_rate = rate(drive_alone, workers),
    carpool_rate = rate(carpool, workers),
    public_transit_rate = rate(public_transit, workers),
    work_from_home_rate = rate(work_from_home, workers),
    mean_commute_time = rate(aggregate_commute_minutes, commute_time_workers)
  )

missing_zcta <- sum(geography$households > 0 & is.na(geography$zcta), na.rm = TRUE)

# As in the original simulation, exclude tracts with no households.
# Fill missing estimates with ZCTA, county, then statewide medians.
impute_median <- function(x) if_else(is.na(x), median(x, na.rm = TRUE), x)

ohio_geography <- geography |>
  filter(households > 0, !is.na(zcta)) |>
  group_by(zcta) |>
  mutate(across(all_of(impute_fields), impute_median)) |>
  ungroup() |>
  group_by(county_fips) |>
  mutate(across(all_of(impute_fields), impute_median)) |>
  ungroup() |>
  mutate(across(all_of(impute_fields), impute_median),
         tract_sampling_weight = households / sum(households)) |>
  select(
    tract_geoid, zcta, county_fips, tract_name, households, population,
    latitude, longitude, land_area_sqmi, population_density,
    median_household_income, poverty_rate, unemployment_rate,
    median_age, pct_under_25, pct_65_plus, owner_occupancy_rate,
    avg_household_size, pct_no_vehicle, pct_1_vehicle, pct_2_vehicle,
    pct_3_vehicle, pct_4plus_vehicle, drive_alone_rate, carpool_rate,
    public_transit_rate, work_from_home_rate, mean_commute_time,
    tract_sampling_weight, geometry
  )

# 5. Validate the data that will feed account generation.
data <- st_drop_geometry(ohio_geography)
vehicle_share <- rowSums(data[c("pct_no_vehicle", "pct_1_vehicle",
                               "pct_2_vehicle", "pct_3_vehicle", "pct_4plus_vehicle")])
weight_sum <- sum(data$tract_sampling_weight)
bad_vehicle_shares <- sum(!is.finite(vehicle_share) | abs(vehicle_share - 1) > weight_tolerance)
bad_weights <- sum(!is.finite(data$tract_sampling_weight) | data$tract_sampling_weight <= 0)
duplicates <- sum(duplicated(data$tract_geoid))
missing_fields <- sum(is.na(data))

validation <- tibble(
  step = "01_build_geography",
  check = c("Eligible tracts", "Duplicate tract keys", "Populated tracts without ZCTA",
            "Missing final attributes", "Nonpositive or invalid sampling weights",
            "Sum of sampling weights", "Tracts with invalid vehicle share totals",
            "Total households", "Total population", "Distinct ZCTAs"),
  expected = c("> 0", "0", "0", "0", "0", "1 (within 1e-8)", "0",
               "Compare to prior source", "Compare to prior source", "Descriptive"),
  actual = as.character(c(nrow(data), duplicates, missing_zcta, missing_fields,
                          bad_weights, weight_sum, bad_vehicle_shares,
                          sum(data$households), sum(data$population),
                          n_distinct(data$zcta))),
  status = c(if_else(c(nrow(data) > 0, duplicates == 0, missing_zcta == 0,
                       missing_fields == 0, bad_weights == 0,
                       is.finite(weight_sum) && abs(weight_sum - 1) <= weight_tolerance,
                       bad_vehicle_shares == 0), "PASS", "FAIL"),
             "INFO", "INFO", "INFO"),
  purpose = c("Nonempty insurable-household geography",
              "One row per tract", "No eligible households silently omitted",
              "Complete simulation input", "Every retained tract can be sampled",
              "Valid probability distribution", "Vehicle-ownership categories exhaust households",
              "Account sampling and source reconciliation",
              "Population and demographic source reconciliation",
              "Geographic coverage")
)

# Keep one technical validation table per run; replace this step's rows on rerun.
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  validation <- bind_rows(filter(prior, step != "01_build_geography"), validation)
}
write_csv(validation, validation_file)

passed <- !any(validation$status[validation$step == "01_build_geography"] == "FAIL")
if (!passed) {
  record_step(run, "01_build_geography.R", "FAIL", "Review validation.csv.")
  stop("Geography validation failed. Review ", validation_file)
}

# 6. Save the derived dataset for the next population script.
saveRDS(ohio_geography, output_file)
record_step(run, "01_build_geography.R", "PASS",
            paste("ACS", acs_year, "| source:", basename(source_file)))
message("Geography saved: ", output_file)
message("Validation: ", validation_file)
