# =============================================================================
# 08_generate_vehicles.R
#
# Generate the longitudinal vehicle population.
#
# Inputs:
#   accounts.rds
#   policy_terms.rds
#   drivers.rds
#   ohio_geography.rds
#
# Output:
#   vehicles.rds
#
# Grain:
#   One row per vehicle per policy term.
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

library(tidyverse)
library(here)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

set.seed(20261223)

N_YEARS <- 5L
MAX_VEHICLES <- 7L

P_ADD_VEHICLE <- 0.65
P_REMOVE_VEHICLE <- 0.50

output_dir <- here(
  "simulation", "population", "data", "output"
)

processed_dir <- here(
  "simulation", "population", "data", "processed"
)


# =============================================================================
# 1. Read data
# =============================================================================

accounts <- readRDS(
  file.path(output_dir, "accounts.rds")
)

policy_terms <- readRDS(
  file.path(output_dir, "policy_terms.rds")
)

drivers <- readRDS(
  file.path(output_dir, "drivers.rds")
)

geography <- readRDS(
  file.path(processed_dir, "ohio_geography.rds")
) |>
  sf::st_drop_geometry()


# =============================================================================
# 2. Construct household-year vehicle sampling data
# =============================================================================

driver_counts <- drivers |>
  count(
    policy_id,
    name = "driver_count"
  )


household_years <- policy_terms |>

  select(
    policy_id,
    account_id,
    policy_year
  ) |>

  left_join(
    driver_counts,
    by = "policy_id"
  ) |>

  mutate(
    driver_count = replace_na(driver_count, 0L)
  ) |>

  left_join(
    accounts |>
      select(
        account_id,
        tract_geoid,
        zcta
      ),
    by = "account_id"
  ) |>

  left_join(
    geography |>
      select(
        tract_geoid,
        median_household_income,
        population_density,
        mean_commute_time,
        pct_no_vehicle,
        pct_1_vehicle,
        pct_2_vehicle,
        pct_3_vehicle,
        pct_4plus_vehicle
      ),
    by = "tract_geoid"
  )


# =============================================================================
# 3. Define vehicle count sampling function
#
# Start with tract-level ACS vehicle availability probabilities.
#
# Adjust the probabilities based on the household's driver count.
# =============================================================================

sample_vehicle_count <- function(
    driver_count,
    p0,
    p1,
    p2,
    p3,
    p4plus
) {

  if (driver_count == 0L) {
    return(0L)
  }

  possible_counts <- 0:MAX_VEHICLES

  probabilities <- c(
    p0,
    p1,
    p2,
    p3,
    p4plus * 0.75,
    p4plus * 0.18,
    p4plus * 0.05,
    p4plus * 0.02
  )

  # Prefer vehicle counts near the number of licensed drivers,
  # while retaining the tract-level ACS distribution.
  driver_adjustment <- exp(
    -0.45 * abs(possible_counts - driver_count)
  )

  probabilities <- probabilities * driver_adjustment

  sample(
    possible_counts,
    size = 1,
    prob = probabilities
  )
}


# =============================================================================
# 4. Define vehicle replacement probability
#
# Older vehicles are more likely to be replaced.
# =============================================================================

replacement_probability <- function(vehicle_age) {

  case_when(
    vehicle_age <= 2  ~ 0.025,
    vehicle_age <= 5  ~ 0.050,
    vehicle_age <= 10 ~ 0.080,
    vehicle_age <= 15 ~ 0.120,
    vehicle_age <= 20 ~ 0.180,
    TRUE              ~ 0.250
  )
}


# =============================================================================
# 5. Define vehicle depreciation
# =============================================================================

depreciation_rate <- function(vehicle_age) {

  case_when(
    vehicle_age == 0 ~ 0.20,
    vehicle_age <= 3 ~ 0.12,
    vehicle_age <= 7 ~ 0.09,
    vehicle_age <= 12 ~ 0.06,
    TRUE ~ 0.04
  )
}


# =============================================================================
# 6. Define new vehicle generation function
#
# "New" means new to the household, not necessarily factory-new.
#
# Initial portfolio vehicles are sampled from an older distribution
# than subsequently purchased vehicles.
# =============================================================================

generate_vehicles <- function(
    purchases,
    starting_id,
    initial_stock = FALSE
) {

  if (nrow(purchases) == 0L) {
    return(tibble())
  }

  vehicles <- purchases |>

    uncount(
      vehicles_to_add,
      .id = "purchase_number"
    )

  n_vehicles <- nrow(vehicles)

  vehicles <- vehicles |>

    mutate(

      vehicle_id = sprintf(
        "V%08d",
        starting_id + seq_len(n_vehicles)
      ),

      # -----------------------------------------------------------------------
      # Body type
      # -----------------------------------------------------------------------

      body_type = sample(
        c(
          "sedan",
          "suv",
          "pickup",
          "minivan",
          "coupe",
          "hatchback"
        ),
        size = n_vehicles,
        replace = TRUE,
        prob = c(
          0.29,
          0.39,
          0.18,
          0.06,
          0.03,
          0.05
        )
      ),

      # -----------------------------------------------------------------------
      # Vehicle age
      # -----------------------------------------------------------------------

      vehicle_age = if (initial_stock) {

        pmin(
          30L,
          as.integer(
            round(
              rgamma(
                n_vehicles,
                shape = 2,
                scale = 6
              )
            )
          )
        )

      } else {

        pmin(
          20L,
          as.integer(
            round(
              rgamma(
                n_vehicles,
                shape = 1.5,
                scale = 3
              )
            )
          )
        )
      },

      # -----------------------------------------------------------------------
      # Performance class
      # -----------------------------------------------------------------------

      performance_score =
        runif(n_vehicles) +

        case_when(
          body_type == "coupe" ~ 0.35,
          body_type == "pickup" ~ 0.15,
          body_type == "suv" ~ 0.05,
          body_type == "minivan" ~ -0.15,
          TRUE ~ 0
        ),

      performance_class = case_when(
        performance_score < 0.30 ~ "low",
        performance_score < 0.80 ~ "standard",
        TRUE ~ "high"
      ),

      # -----------------------------------------------------------------------
      # Vehicle value
      # -----------------------------------------------------------------------

      base_new_value = case_when(
        body_type == "sedan" ~ 30000,
        body_type == "suv" ~ 42000,
        body_type == "pickup" ~ 48000,
        body_type == "minivan" ~ 40000,
        body_type == "coupe" ~ 42000,
        body_type == "hatchback" ~ 26000
      ),

      income_multiplier = pmin(
        pmax(
          (median_household_income / 75000)^0.25,
          0.70
        ),
        1.50
      ),

      performance_multiplier = case_when(
        performance_class == "low" ~ 0.85,
        performance_class == "standard" ~ 1.00,
        performance_class == "high" ~ 1.30
      ),

      new_vehicle_value =
        base_new_value *
        income_multiplier *
        performance_multiplier *
        rlnorm(n_vehicles, 0, 0.25),

      vehicle_value = round(
        pmax(
          1000,
          new_vehicle_value * exp(-0.10 * vehicle_age)
        )
      ),

      # -----------------------------------------------------------------------
      # Safety class
      # -----------------------------------------------------------------------

      safety_score =
        0.85 -
        0.025 * vehicle_age +
        rnorm(n_vehicles, 0, 0.15),

      safety_class = case_when(
        safety_score < 0.35 ~ "low",
        safety_score < 0.70 ~ "standard",
        TRUE ~ "high"
      ),

      # -----------------------------------------------------------------------
      # Vehicle use
      # -----------------------------------------------------------------------

      vehicle_use = sample(
        c("pleasure", "commute", "business"),
        size = n_vehicles,
        replace = TRUE,
        prob = c(0.30, 0.65, 0.05)
      ),

      # -----------------------------------------------------------------------
      # Annual mileage
      # -----------------------------------------------------------------------

      expected_mileage = case_when(

        vehicle_use == "pleasure" ~ 6500,

        vehicle_use == "commute" ~
          7000 + 180 * mean_commute_time,

        vehicle_use == "business" ~ 18000
      ),

      baseline_mileage = pmin(
        40000,
        pmax(
          1000,
          expected_mileage *
            rlnorm(n_vehicles, 0, 0.30)
        )
      ),

      # -----------------------------------------------------------------------
      # Simulation-only characteristics
      # -----------------------------------------------------------------------

      repair_complexity = pmin(
        pmax(
          0.40 +
            0.10 * (body_type %in% c("suv", "pickup")) +
            0.15 * (performance_class == "high") +
            rnorm(n_vehicles, 0, 0.15),
          0
        ),
        1
      ),

      parts_cost_level = pmin(
        pmax(
          0.45 +
            0.15 * log(new_vehicle_value / 35000) +
            rnorm(n_vehicles, 0, 0.15),
          0
        ),
        1
      ),

      occupant_protection = pmin(
        pmax(
          case_when(
            safety_class == "low" ~ 0.30,
            safety_class == "standard" ~ 0.60,
            safety_class == "high" ~ 0.85
          ) +
            rnorm(n_vehicles, 0, 0.10),
          0
        ),
        1
      ),

      vehicle_condition = pmin(
        pmax(
          0.95 -
            0.020 * vehicle_age +
            rnorm(n_vehicles, 0, 0.10),
          0
        ),
        1
      ),

      acquisition_year = policy_year
    ) |>

    select(
      vehicle_id,
      account_id,
      acquisition_year,
      vehicle_age,
      vehicle_value,
      body_type,
      baseline_mileage,
      vehicle_use,
      performance_class,
      safety_class,
      repair_complexity,
      parts_cost_level,
      occupant_protection,
      vehicle_condition
    )

  return(vehicles)
}


# =============================================================================
# 7. Generate longitudinal vehicle population
# =============================================================================

vehicle_history <- vector(
  mode = "list",
  length = N_YEARS
)

active_vehicles <- tibble()

last_vehicle_id <- 0L


for (year in seq_len(N_YEARS)) {

  cat("\nGenerating vehicles for Policy Year", year, "\n")

  current_households <- household_years |>
    filter(policy_year == year)


  # ---------------------------------------------------------------------------
  # 7a. Establish initial vehicle counts
  # ---------------------------------------------------------------------------

  if (year == 1L) {

    purchases <- current_households |>

      mutate(

        vehicles_to_add = pmap_int(

          list(
            driver_count,
            pct_no_vehicle,
            pct_1_vehicle,
            pct_2_vehicle,
            pct_3_vehicle,
            pct_4plus_vehicle
          ),

          sample_vehicle_count
        )
      ) |>

      filter(vehicles_to_add > 0L)


    active_vehicles <- generate_vehicles(
      purchases = purchases,
      starting_id = last_vehicle_id,
      initial_stock = TRUE
    )

    last_vehicle_id <-
      last_vehicle_id + nrow(active_vehicles)

  } else {


    # -------------------------------------------------------------------------
    # 7b. Remove vehicles belonging to inactive or zero-driver households
    # -------------------------------------------------------------------------

    active_vehicles <- active_vehicles |>

      semi_join(

        current_households |>
          filter(driver_count > 0),

        by = "account_id"
      )


    # -------------------------------------------------------------------------
    # 7c. Determine replacements
    # -------------------------------------------------------------------------

    active_vehicles <- active_vehicles |>

      mutate(

        replace_ind =
          runif(n()) <
          replacement_probability(vehicle_age)
      )


    replacement_counts <- active_vehicles |>

      filter(replace_ind) |>

      count(
        account_id,
        name = "replacement_count"
      )


    # -------------------------------------------------------------------------
    # 7d. Retain and age existing vehicles
    # -------------------------------------------------------------------------

    active_vehicles <- active_vehicles |>

      filter(!replace_ind) |>

      mutate(

        vehicle_value = round(
          pmax(
            1000,
            vehicle_value *
              (1 - depreciation_rate(vehicle_age))
          )
        ),

        vehicle_age = vehicle_age + 1L,

        vehicle_condition = pmax(
          0,
          vehicle_condition -
            runif(n(), 0.005, 0.035)
        )
      ) |>

      select(-replace_ind)


    # -------------------------------------------------------------------------
    # 7e. Determine household vehicle requirements
    # -------------------------------------------------------------------------

    retained_counts <- active_vehicles |>

      count(
        account_id,
        name = "retained_count"
      )


    previous_households <- household_years |>

      filter(policy_year == year - 1L) |>

      select(
        account_id,
        previous_driver_count = driver_count
      )


    vehicle_requirements <- current_households |>

      left_join(
        previous_households,
        by = "account_id"
      ) |>

      left_join(
        retained_counts,
        by = "account_id"
      ) |>

      left_join(
        replacement_counts,
        by = "account_id"
      ) |>

      mutate(

        new_account_ind =
          is.na(previous_driver_count),

        previous_driver_count =
          replace_na(previous_driver_count, 0L),

        retained_count =
          replace_na(retained_count, 0L),

        replacement_count =
          replace_na(replacement_count, 0L),

        previous_vehicle_count =
          retained_count + replacement_count,

        driver_change =
          driver_count - previous_driver_count,

        additional_vehicles = rbinom(
          n(),
          size = pmax(driver_change, 0L),
          prob = P_ADD_VEHICLE
        ),

        reduced_vehicles = rbinom(
          n(),
          size = pmax(-driver_change, 0L),
          prob = P_REMOVE_VEHICLE
        ),

        target_vehicle_count = case_when(

          driver_count == 0L ~ 0L,

          TRUE ~ pmin(
            MAX_VEHICLES,
            pmax(
              0L,
              previous_vehicle_count +
                additional_vehicles -
                reduced_vehicles
            )
          )
        )
      )


    # New households and previously zero-driver households receive
    # an initial vehicle count.

    initial_count_rows <- which(

      vehicle_requirements$driver_count > 0L &

        (
          vehicle_requirements$new_account_ind |
          vehicle_requirements$previous_driver_count == 0L
        )
    )


    if (length(initial_count_rows) > 0L) {

      initial_households <-
        vehicle_requirements[initial_count_rows, ]


      vehicle_requirements$target_vehicle_count[
        initial_count_rows
      ] <- pmap_int(

        list(
          initial_households$driver_count,
          initial_households$pct_no_vehicle,
          initial_households$pct_1_vehicle,
          initial_households$pct_2_vehicle,
          initial_households$pct_3_vehicle,
          initial_households$pct_4plus_vehicle
        ),

        sample_vehicle_count
      )
    }


    # -------------------------------------------------------------------------
    # 7f. Remove excess retained vehicles
    #
    # When a household reduces its vehicle count, remove its oldest
    # vehicles first.
    # -------------------------------------------------------------------------

    active_vehicles <- active_vehicles |>

      left_join(

        vehicle_requirements |>
          select(
            account_id,
            target_vehicle_count
          ),

        by = "account_id"
      ) |>

      group_by(account_id) |>

      arrange(
        vehicle_age,
        vehicle_id,
        .by_group = TRUE
      ) |>

      filter(
        row_number() <= target_vehicle_count
      ) |>

      ungroup() |>

      select(-target_vehicle_count)


    # -------------------------------------------------------------------------
    # 7g. Purchase replacement and additional vehicles
    # -------------------------------------------------------------------------

    retained_counts <- active_vehicles |>

      count(
        account_id,
        name = "final_retained_count"
      )


    purchases <- vehicle_requirements |>

      left_join(
        retained_counts,
        by = "account_id"
      ) |>

      mutate(

        final_retained_count =
          replace_na(final_retained_count, 0L),

        vehicles_to_add = pmax(
          0L,
          target_vehicle_count -
            final_retained_count
        )
      ) |>

      filter(vehicles_to_add > 0L)


    new_vehicles <- generate_vehicles(
      purchases = purchases,
      starting_id = last_vehicle_id,
      initial_stock = FALSE
    )


    last_vehicle_id <-
      last_vehicle_id + nrow(new_vehicles)


    active_vehicles <- bind_rows(
      active_vehicles,
      new_vehicles
    )
  }


  # ---------------------------------------------------------------------------
  # 7h. Create annual vehicle-policy-term records
  # ---------------------------------------------------------------------------

  vehicle_history[[year]] <- active_vehicles |>

    left_join(

      current_households |>
        select(
          account_id,
          policy_id,
          policy_year,
          zcta
        ),

      by = "account_id"
    ) |>

    mutate(

      annual_mileage = as.integer(
        round(
          pmin(
            50000,
            pmax(
              500,
              baseline_mileage *
                rlnorm(n(), 0, 0.10)
            )
          )
        )
      ),

      zip_code = zcta
    ) |>

    select(
      vehicle_id,
      account_id,
      policy_id,
      policy_year,
      acquisition_year,

      # Observable vehicle characteristics
      vehicle_age,
      vehicle_value,
      body_type,
      annual_mileage,
      vehicle_use,
      performance_class,
      safety_class,
      zip_code,

      # Simulation-only vehicle characteristics
      repair_complexity,
      parts_cost_level,
      occupant_protection,
      vehicle_condition
    )


  cat(
    "Active vehicles:",
    format(nrow(active_vehicles), big.mark = ","),
    "\n"
  )
}


# =============================================================================
# 8. Combine policy years
# =============================================================================

vehicles <- bind_rows(vehicle_history) |>

  arrange(
    policy_year,
    account_id,
    vehicle_id
  )


# =============================================================================
# 9. Validation
# =============================================================================

cat("\n")
cat("============================================================\n")
cat("VEHICLE VALIDATION\n")
cat("============================================================\n")


cat(
  "Total vehicle-policy-term records:",
  format(nrow(vehicles), big.mark = ","),
  "\n"
)

cat(
  "Unique vehicles:",
  format(n_distinct(vehicles$vehicle_id), big.mark = ","),
  "\n"
)


# -----------------------------------------------------------------------------
# Vehicle population by year
# -----------------------------------------------------------------------------

cat("\nVehicle population by year:\n")

print(

  vehicles |>

    group_by(policy_year) |>

    summarise(
      vehicles = n(),
      mean_age = mean(vehicle_age),
      mean_value = mean(vehicle_value),
      mean_mileage = mean(annual_mileage),
      .groups = "drop"
    )
)


# -----------------------------------------------------------------------------
# Vehicles per household
# -----------------------------------------------------------------------------

vehicles_per_policy <- household_years |>

  select(
    policy_id,
    policy_year,
    driver_count
  ) |>

  left_join(

    vehicles |>
      count(
        policy_id,
        name = "vehicle_count"
      ),

    by = "policy_id"
  ) |>

  mutate(
    vehicle_count = replace_na(vehicle_count, 0L)
  )


cat("\nVehicles per household by year:\n")

print(

  vehicles_per_policy |>

    group_by(policy_year) |>

    summarise(
      mean_vehicles = mean(vehicle_count),
      zero_vehicle_pct = mean(vehicle_count == 0),
      vehicles_per_driver =
        sum(vehicle_count) / sum(driver_count),
      .groups = "drop"
    )
)


cat("\nYear 1 vehicle count distribution:\n")

print(

  vehicles_per_policy |>

    filter(policy_year == 1L) |>

    count(vehicle_count) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# Vehicle age distribution
# -----------------------------------------------------------------------------

cat("\nYear 1 vehicle age distribution:\n")

print(

  vehicles |>

    filter(policy_year == 1L) |>

    mutate(

      age_band = case_when(
        vehicle_age <= 2  ~ "0-2",
        vehicle_age <= 5  ~ "3-5",
        vehicle_age <= 10 ~ "6-10",
        vehicle_age <= 15 ~ "11-15",
        vehicle_age <= 20 ~ "16-20",
        TRUE ~ "21+"
      ),

      age_band = factor(
        age_band,
        levels = c(
          "0-2", "3-5", "6-10",
          "11-15", "16-20", "21+"
        )
      )
    ) |>

    count(age_band) |>

    mutate(pct = n / sum(n))
)


# -----------------------------------------------------------------------------
# Categorical distributions
# -----------------------------------------------------------------------------

for (variable in c(
  "body_type",
  "vehicle_use",
  "performance_class",
  "safety_class"
)) {

  cat("\nYear 1 distribution:", variable, "\n")

  print(

    vehicles |>

      filter(policy_year == 1L) |>

      count(.data[[variable]]) |>

      mutate(pct = n / sum(n))
  )
}


# -----------------------------------------------------------------------------
# Vehicle turnover
# -----------------------------------------------------------------------------

cat("\nAnnual vehicle turnover:\n")

for (year in 2:N_YEARS) {

  previous_ids <- vehicles |>

    filter(policy_year == year - 1L) |>

    pull(vehicle_id)


  current_ids <- vehicles |>

    filter(policy_year == year) |>

    pull(vehicle_id)


  cat(
    "Year", year,
    "| Added:", length(setdiff(current_ids, previous_ids)),
    "| Removed:", length(setdiff(previous_ids, current_ids)),
    "| Retained:", length(intersect(previous_ids, current_ids)),
    "\n"
  )
}


# -----------------------------------------------------------------------------
# Structural validation
# -----------------------------------------------------------------------------

duplicate_check <- vehicles |>

  count(
    vehicle_id,
    policy_year
  ) |>

  filter(n > 1L)


zero_driver_violations <- vehicles_per_policy |>

  filter(
    driver_count == 0L,
    vehicle_count > 0L
  )


cat(
  "\nDuplicate vehicle-policy-year combinations:",
  nrow(duplicate_check),
  "\n"
)

cat(
  "Missing policy IDs:",
  sum(is.na(vehicles$policy_id)),
  "\n"
)

cat(
  "Missing ZIP codes:",
  sum(is.na(vehicles$zip_code)),
  "\n"
)

cat(
  "Zero-driver households with vehicles:",
  nrow(zero_driver_violations),
  "\n"
)

cat(
  "Negative vehicle ages:",
  sum(vehicles$vehicle_age < 0),
  "\n"
)

cat(
  "Nonpositive vehicle values:",
  sum(vehicles$vehicle_value <= 0),
  "\n"
)

cat(
  "Total missing values:",
  sum(is.na(vehicles)),
  "\n"
)


stopifnot(
  nrow(duplicate_check) == 0L,
  nrow(zero_driver_violations) == 0L,
  !anyNA(vehicles),
  all(vehicles$vehicle_age >= 0),
  all(vehicles$vehicle_value > 0),
  all(vehicles$annual_mileage > 0)
)


cat("============================================================\n\n")


# =============================================================================
# 10. Save
# =============================================================================

saveRDS(
  vehicles,
  file.path(output_dir, "vehicles.rds")
)

cat(
  "Saved:\n",
  file.path(output_dir, "vehicles.rds"),
  "\n"
)