# Instructor only: simulate conditional claim frequency and dated claim events.

library(dplyr)
library(tidyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths

# Targets are probabilities of at least one claim, NOT mean claim counts.
# Small changes preserve the approximately 97% claim-free objective.
SEED <- run$parameters$seeds[["claim_frequency"]]
TARGET_CLAIM_PROBABILITY <- c(0.0290, 0.0295, 0.0300, 0.0305, 0.0310)
TARGET_NB_SHARE <- 0.30
MAX_CLAIMS <- 3L

# Instructor-adjustable strengths of the principal risk components.
DRIVER_STRENGTH <- 1.00
VEHICLE_STRENGTH <- 1.00
POLICY_STRENGTH <- 1.00
GEOGRAPHY_STRENGTH <- 1.00
INTERACTION_STRENGTH <- 1.00
TREND_STRENGTH <- 1.00
ACCOUNT_FRAILTY_SD <- 0.22
VEHICLE_FRAILTY_SD <- 0.18
TERM_FRAILTY_SD <- 0.12
SPATIAL_SD <- 0.20
TRACT_NOISE_SD <- 0.10

# Coefficients for the conditional log-frequency risk functions.
SCORE_BOUNDS <- c(-3, 3)
SPATIAL_RANGE_KM <- 35
SPATIAL_TREND_RANGE_KM <- 65
SPATIAL_TREND_SD <- 0.025
SEGMENT_TREND_SD <- 0.025
SPATIAL_CENTERS <- 60L
GEO <- c(poverty = 0.04, unemployment = 0.025, income = 0.025, owner = 0.020,
         young = 0.020, older = 0.015, median_age = 0.010, household_size = 0.015,
         commute = 0.065, solo = 0.025, carpool = 0.015, transit = 0.015,
         wfh = 0.035, availability = 0.020, no_vehicle = 0.010,
         density = 0.24, density_scale = 0.9)
DRIVER <- c(young = 0.85, young_center = 16, young_width = 11,
            older = 0.45, older_center = 77, older_width = 5,
            taking = 1.20, skill = 1.05, attention = 0.80, night = 0.60,
            interaction = 0.25, risk_threshold = 0.50, night_threshold = 0.40,
            mean_weight = 0.75, max_weight = 0.25)
VEHICLE <- c(mileage = 1.15, mileage_scale = 4000, mileage_reference = 10000,
             business = 0.18, pleasure = -0.08, new_age = 2, old_age = 18,
             new = 0.18, old = 0.12, high_performance = 0.14, low_performance = 0.08,
             low_safety = 0.10, high_safety = 0.06, condition = 0.22,
             condition_reference = 0.70, protection = 0.08, protection_reference = 0.60)
POLICY <- c(credit = 0.0022, credit_reference = 700, income = 0.06,
            income_reference = 75000, income_clip = 2, owner = 0.045,
            owner_reference = 0.65, retired = -0.05, unemployed = 0.03,
            not_in_labor_force = -0.025)
INTERACTION <- c(young_performance = 0.45, density_mileage = 0.16, young_night = 0.25)
TREND <- c(young = 0.035, high_performance = 0.018)
NB <- c(taking = 0.75, taking_scale = 0.16, young = 0.50, business = 0.45,
        density = 0.30, account = 0.50, base_size = 1.05,
        size_taking = 0.60, size_young = 0.40, size_business = 0.25,
        size_sd = 0.25, min_size = 0.30, max_size = 3.50)
CLAIM_FREE_TOLERANCE <- 0.005
CAP_RATE_TOLERANCE <- 0.001
CALIBRATION_TOLERANCE <- 1e-7

population_dir <- file.path(run$directory, "intermediate")
geography_file <- file.path(population_dir, "ohio_geography.rds")
output_dir <- population_dir
validation_file <- file.path(run$directory, "validation.csv")

clip <- function(x, lower, upper) pmin(pmax(x, lower), upper)

standardize <- function(x) {
  if (any(!is.finite(x))) stop("Cannot standardize non-finite values.")
  s <- sd(x)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  (x - mean(x)) / s
}

# 1. Load the existing population

accounts <- readRDS(file.path(population_dir, "accounts.rds")) |>
  select(account_id, tract_geoid)

policy_terms <- readRDS(file.path(population_dir, "policy_terms.rds")) |>
  select(policy_id, account_id, policy_year, calendar_year,
         effective_date, expiration_date)

drivers <- readRDS(file.path(population_dir, "drivers.rds")) |>
  select(driver_id, policy_id, account_id, policy_year, driver_age,
         driving_skill, risk_taking, attention_level, night_driving_propensity)

vehicles <- readRDS(file.path(population_dir, "vehicles.rds")) |>
  select(vehicle_id, policy_id, account_id, policy_year, vehicle_age,
         annual_mileage, vehicle_use, performance_class, safety_class,
         vehicle_condition, occupant_protection, body_type, zip_code)

policy_characteristics <- readRDS(file.path(population_dir, "policy_characteristics.rds")) |>
  select(policy_id, account_id, policy_year, credit_score)

household_characteristics <- readRDS(file.path(population_dir, "household_characteristics.rds")) |>
  select(account_id, policy_year, household_income, employment_status,
         home_ownership)

geography <- readRDS(geography_file) |>
  sf::st_drop_geometry() |>
  select(tract_geoid, longitude, latitude, population_density,
         median_household_income, poverty_rate, unemployment_rate,
         median_age, pct_under_25, pct_65_plus,
         owner_occupancy_rate, avg_household_size,
         pct_no_vehicle, pct_1_vehicle, pct_2_vehicle,
         pct_3_vehicle, pct_4plus_vehicle, drive_alone_rate,
         carpool_rate, public_transit_rate, work_from_home_rate,
         mean_commute_time) |>
  arrange(tract_geoid)

policy_years <- sort(unique(vehicles$policy_year))
stopifnot(
  identical(as.integer(policy_years), seq_along(TARGET_CLAIM_PROBABILITY)),
  !anyNA(accounts), !anyNA(policy_terms), !anyNA(drivers),
  !anyNA(vehicles), !anyNA(policy_characteristics),
  !anyNA(household_characteristics), !anyNA(geography),
  !anyDuplicated(accounts$account_id),
  !anyDuplicated(policy_terms$policy_id),
  !anyDuplicated(vehicles[c("vehicle_id", "policy_id")]),
  !anyDuplicated(drivers[c("driver_id", "policy_id")]),
  !anyDuplicated(geography$tract_geoid),
  all(vehicles$annual_mileage > 0),
  all(household_characteristics$household_income > 0),
  all(geography$population_density >= 0),
  all(policy_terms$expiration_date >= policy_terms$effective_date)
)

# 2. Persistent unobserved risk and geographic risk

# A persistent account effect creates dependence between vehicles and renewals.
# A persistent vehicle effect represents additional vehicle-specific risk.
set.seed(SEED)
account_effects <- accounts |>
  arrange(account_id) |>
  mutate(account_frailty = rnorm(n(), 0, ACCOUNT_FRAILTY_SD))

vehicle_effects <- vehicles |>
  distinct(vehicle_id) |>
  arrange(vehicle_id) |>
  mutate(vehicle_frailty = rnorm(n(), 0, VEHICLE_FRAILTY_SD))

# Construct smooth spatial fields using Gaussian radial basis functions.
# Approximate distances in kilometers are sufficient for synthetic Ohio risk.
# Independent tract noise provides local variation that the ZIP cannot reveal.
spatial_field <- function(longitude, latitude, range_km, n_centers = SPATIAL_CENTERS) {
  lat0 <- mean(latitude) * pi / 180
  x <- (longitude - mean(longitude)) * 111.32 * cos(lat0)
  y <- (latitude - mean(latitude)) * 111.32
  centers <- sample.int(length(x), min(n_centers, length(x)))
  distance_squared <- outer(x, x[centers], "-")^2 +
    outer(y, y[centers], "-")^2
  weights <- exp(-distance_squared / (2 * range_km^2))
  weights <- weights / sqrt(rowSums(weights^2))
  standardize(drop(weights %*% rnorm(length(centers))))
}

geography <- geography |>
  mutate(
    density_score = clip(standardize(log1p(population_density)), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    # Because ACS predictors are correlated, combine them into interpretable
    # contextual scores instead of assigning a large coefficient to each one.
    # These are synthetic associations, not empirical or causal estimates.
    income_score = clip(standardize(log1p(median_household_income)), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    poverty_score = clip(standardize(poverty_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    unemployment_score = clip(standardize(unemployment_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    owner_score = clip(standardize(owner_occupancy_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    socioeconomic_risk = GEO[["poverty"]] * poverty_score + GEO[["unemployment"]] * unemployment_score -
      GEO[["income"]] * income_score - GEO[["owner"]] * owner_score,

    median_age_score = clip(standardize(median_age), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    young_population_score = clip(standardize(pct_under_25), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    older_population_score = clip(standardize(pct_65_plus), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    household_size_score = clip(standardize(avg_household_size), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    demographic_risk = GEO[["young"]] * young_population_score +
      GEO[["older"]] * older_population_score - GEO[["median_age"]] * median_age_score +
      GEO[["household_size"]] * household_size_score,

    # The five vehicle-availability categories collectively describe the
    # local fleet. Treat 4+ as four for this approximate index.
    vehicle_availability = pct_1_vehicle + 2 * pct_2_vehicle +
      3 * pct_3_vehicle + 4 * pct_4plus_vehicle,
    availability_score = clip(standardize(vehicle_availability), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    no_vehicle_score = clip(standardize(pct_no_vehicle), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    commute_score = clip(standardize(mean_commute_time), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    solo_commute_score = clip(standardize(drive_alone_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    carpool_score = clip(standardize(carpool_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    transit_score = clip(standardize(public_transit_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    wfh_score = clip(standardize(work_from_home_rate), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    mobility_risk = GEO[["commute"]] * commute_score + GEO[["solo"]] * solo_commute_score +
      GEO[["carpool"]] * carpool_score - GEO[["transit"]] * transit_score - GEO[["wfh"]] * wfh_score +
      GEO[["availability"]] * availability_score - GEO[["no_vehicle"]] * no_vehicle_score,
    spatial_risk = SPATIAL_SD * spatial_field(longitude, latitude, range_km = SPATIAL_RANGE_KM),
    tract_noise = rnorm(n(), 0, TRACT_NOISE_SD),
    spatial_trend = SPATIAL_TREND_SD * spatial_field(longitude, latitude, range_km = SPATIAL_TREND_RANGE_KM),
    geography_risk = GEO[["density"]] * tanh(GEO[["density_scale"]] * density_score) +
      socioeconomic_risk + demographic_risk + mobility_risk +
      spatial_risk + tract_noise,
    density_band = case_when(
      population_density < 500 ~ "under 500",
      population_density < 2500 ~ "500-2499",
      TRUE ~ "2500+"
    )
  ) |>
  select(tract_geoid, density_score, density_band, geography_risk, spatial_trend)

# Differential annual trend by vehicle use and body type, with some segments
# improving and some deteriorating. This table is fixed across policy years.
segment_trends <- vehicles |>
  distinct(vehicle_use, body_type) |>
  arrange(vehicle_use, body_type) |>
  mutate(segment_trend = rnorm(n(), 0, SEGMENT_TREND_SD))

# 3. Driver risk relationships

# Model age at the individual driver level BEFORE summarizing the household.
# Teenagers/young drivers receive a strong, smooth effect; elderly drivers
# receive a smaller increase. Skill, attentiveness and behavior are hidden.
# No permanent driver-to-vehicle assignments are created.

summarize_driver_risk <- function(year) {
  drivers |>
    filter(policy_year == year) |>
    mutate(
      age_risk = DRIVER[["young"]] * exp(-((driver_age - DRIVER[["young_center"]]) / DRIVER[["young_width"]])^2) +
        DRIVER[["older"]] * plogis((driver_age - DRIVER[["older_center"]]) / DRIVER[["older_width"]]),
      behavior_risk =
        DRIVER[["taking"]] * (risk_taking - 2 / 7) -
        DRIVER[["skill"]] * (driving_skill - 5 / 7) -
        DRIVER[["attention"]] * (attention_level - 5 / 7) +
        DRIVER[["night"]] * (night_driving_propensity - 2 / 7) +
        DRIVER[["interaction"]] * (risk_taking > DRIVER[["risk_threshold"]] & night_driving_propensity > DRIVER[["night_threshold"]]),
      driver_relativity = exp(age_risk + behavior_risk)
    ) |>
    group_by(policy_id, account_id, policy_year) |>
    summarise(
      driver_count = n(),
      youngest_driver = min(driver_age),
      young_driver_share = mean(driver_age < 25),
      mean_risk_taking = mean(risk_taking),
      mean_night_driving = mean(night_driving_propensity),
      # Most of the risk reflects the pool of drivers, with modest additional
      # weight on the riskiest driver in the household.
      driver_risk = log(DRIVER[["mean_weight"]] * mean(driver_relativity) +
                          DRIVER[["max_weight"]] * max(driver_relativity)),
      .groups = "drop"
    )
}

# 4. Distribution helpers and calibration

# Both distributions use mu as the UNCAPPED conditional expected count.
# For NB, Var(N | mu, size) = mu + mu^2 / size.
# Smaller size gives more overdispersion. Conditioning on family and size,
# calibrate the intercept so the portfolio expected P(N >= 1) meets target.
# Capping a count at three does not change its probability of being positive.

prob_at_least <- function(k, mu, is_nb, size) {
  result <- numeric(length(mu))
  result[!is_nb] <- ppois(k - 1L, lambda = mu[!is_nb], lower.tail = FALSE)
  result[is_nb] <- pnbinom(k - 1L, size = size[is_nb], mu = mu[is_nb],
                          lower.tail = FALSE)
  result
}

calibrate_nb_share <- function(score) {
  intercept <- uniroot(
    function(a) mean(plogis(a + score)) - TARGET_NB_SHARE,
    interval = c(-20, 20), tol = 1e-10
  )$root
  plogis(intercept + score)
}

calibrate_frequency <- function(log_risk, is_nb, size, target) {
  uniroot(
    function(a) {
      mu <- exp(a + log_risk)
      mean(prob_at_least(1L, mu, is_nb, size)) - target
    },
    interval = c(-20, 5), tol = 1e-10
  )$root
}

# 5. Generate each policy year's vehicle-level risk and frequency

frequency_history <- vector("list", length(policy_years))
claim_history <- vector("list", length(policy_years))
annual_history <- vector("list", length(policy_years))
segment_history <- vector("list", length(policy_years))

summarize_segment <- function(data, variable) {
  data |>
    group_by(segment = as.character(.data[[variable]])) |>
    summarise(
      vehicle_terms = n(),
      claims = sum(claim_count),
      claim_free_pct = mean(claim_count == 0L),
      actual_frequency = mean(claim_count),
      expected_frequency = mean(expected_frequency),
      nb_share = mean(is_nb),
      .groups = "drop"
    ) |>
    mutate(variable = .env$variable, .before = segment)
}

for (year in policy_years) {

  # One row per vehicle-policy term. All joins preserve this grain.
  risk <- vehicles |>
    filter(policy_year == year) |>
    arrange(policy_id, vehicle_id) |>
    left_join(policy_terms,
              by = c("policy_id", "account_id", "policy_year"),
              relationship = "many-to-one") |>
    left_join(summarize_driver_risk(year),
              by = c("policy_id", "account_id", "policy_year"),
              relationship = "many-to-one") |>
    left_join(policy_characteristics,
              by = c("policy_id", "account_id", "policy_year"),
              relationship = "many-to-one") |>
    left_join(household_characteristics,
              by = c("account_id", "policy_year"), relationship = "many-to-one") |>
    left_join(account_effects, by = "account_id", relationship = "many-to-one") |>
    left_join(vehicle_effects, by = "vehicle_id", relationship = "many-to-one") |>
    left_join(geography, by = "tract_geoid", relationship = "many-to-one") |>
    left_join(segment_trends, by = c("vehicle_use", "body_type"),
              relationship = "many-to-one")

  stopifnot(nrow(risk) == sum(vehicles$policy_year == year), !anyNA(risk))

  risk <- risk |>
    mutate(
      # Mileage has a diminishing marginal impact: doubling mileage does
      # not automatically double the expected number of claims.
      mileage_risk = VEHICLE[["mileage"]] * (log1p(annual_mileage / VEHICLE[["mileage_scale"]]) - log1p(VEHICLE[["mileage_reference"]] / VEHICLE[["mileage_scale"]])),
      use_risk = case_when(
        vehicle_use == "business" ~ VEHICLE[["business"]],
        vehicle_use == "pleasure" ~ VEHICLE[["pleasure"]],
        TRUE ~ 0
      ),
      vehicle_risk = mileage_risk + use_risk +
        VEHICLE[["new"]] * (vehicle_age <= VEHICLE[["new_age"]]) + VEHICLE[["old"]] * (vehicle_age >= VEHICLE[["old_age"]]) +
        VEHICLE[["high_performance"]] * (performance_class == "high") -
        VEHICLE[["low_performance"]] * (performance_class == "low") +
        VEHICLE[["low_safety"]] * (safety_class == "low") - VEHICLE[["high_safety"]] * (safety_class == "high") +
        VEHICLE[["condition"]] * (VEHICLE[["condition_reference"]] - vehicle_condition) +
        # Slightly better protection reduces the chance that a crash leads
        # to a liability injury claim. Its principal use will be severity.
        VEHICLE[["protection"]] * (VEHICLE[["protection_reference"]] - occupant_protection),

      # Weak policy and latent socioeconomic effects. At fixed mileage,
      # household employment and ownership proxy for differences in use and
      # trip mix. These associations are synthetic, not causal estimates.
      employment_risk = case_when(
        employment_status == "retired" ~ POLICY[["retired"]],
        employment_status == "unemployed" ~ POLICY[["unemployed"]],
        employment_status == "not_in_labor_force" ~ POLICY[["not_in_labor_force"]],
        TRUE ~ 0
      ),
      policy_risk = POLICY[["credit"]] * (POLICY[["credit_reference"]] - credit_score) -
        POLICY[["income"]] * clip(log(household_income / POLICY[["income_reference"]]), -POLICY[["income_clip"]], POLICY[["income_clip"]]) +
        employment_risk - POLICY[["owner"]] * (home_ownership - POLICY[["owner_reference"]]),

      # The same characteristic need not have the same effect in every group.
      interaction_risk =
        INTERACTION[["young_performance"]] * sqrt(young_driver_share) * (performance_class == "high") +
        INTERACTION[["density_mileage"]] * tanh(density_score) * clip(mileage_risk, -1, 1.5) +
        INTERACTION[["young_night"]] * sqrt(young_driver_share) * mean_night_driving,

      # Riskier driver/vehicle combinations generally deteriorate slightly.
      # Other vehicle/tract segments can improve. Annual intercepts control
      # statewide frequency while this term changes relative risk over time.
      differential_trend = (year - 1L) * (
        TREND[["young"]] * young_driver_share +
        TREND[["high_performance"]] * (performance_class == "high") +
        spatial_trend + segment_trend
      ),
      term_frailty = rnorm(n(), 0, TERM_FRAILTY_SD),
      log_risk_raw = DRIVER_STRENGTH * driver_risk +
        VEHICLE_STRENGTH * vehicle_risk + POLICY_STRENGTH * policy_risk +
        GEOGRAPHY_STRENGTH * geography_risk +
        INTERACTION_STRENGTH * interaction_risk +
        TREND_STRENGTH * differential_trend +
        account_frailty + vehicle_frailty + term_frailty,
      # Guard against an implausibly extreme risk score. Report clipping.
      log_risk = clip(log_risk_raw, SCORE_BOUNDS[1], SCORE_BOUNDS[2]),

      # Randomly choose Poisson or NB per vehicle term. Risk-taking, age,
      # business use, traffic density and account frailty affect the chance
      # of membership. The overall mixture is approximately 70% / 30%.
      nb_score = NB[["taking"]] * (mean_risk_taking - 2 / 7) / NB[["taking_scale"]] +
        NB[["young"]] * young_driver_share + NB[["business"]] * (vehicle_use == "business") +
        NB[["density"]] * tanh(density_score) + NB[["account"]] * account_frailty,
      nb_probability = calibrate_nb_share(nb_score),
      is_nb = runif(n()) < nb_probability,

      # NB dispersion varies continuously across risk segments and terms.
      # The Poisson and NB means are calibrated on the same risk scale.
      nb_size = clip(exp(log(NB[["base_size"]]) -
                           NB[["size_taking"]] * (mean_risk_taking - 2 / 7) / NB[["taking_scale"]] -
                           NB[["size_young"]] * young_driver_share -
                           NB[["size_business"]] * (vehicle_use == "business") +
                           rnorm(n(), 0, NB[["size_sd"]])), NB[["min_size"]], NB[["max_size"]])
    )

  intercept <- calibrate_frequency(risk$log_risk, risk$is_nb, risk$nb_size,
                                   TARGET_CLAIM_PROBABILITY[year])
  risk$uncapped_expected_frequency <- exp(intercept + risk$log_risk)

  risk$expected_claim_probability <- prob_at_least(
    1L, risk$uncapped_expected_frequency, risk$is_nb, risk$nb_size
  )

  # E[min(N, 3)] = sum_{k=1}^3 P(N >= k).
  risk$expected_frequency <- Reduce(`+`, lapply(seq_len(MAX_CLAIMS), function(k) {
    prob_at_least(k, risk$uncapped_expected_frequency, risk$is_nb, risk$nb_size)
  }))

  raw_count <- integer(nrow(risk))
  poisson_index <- !risk$is_nb
  nb_index <- risk$is_nb
  raw_count[poisson_index] <- rpois(sum(poisson_index),
                                   risk$uncapped_expected_frequency[poisson_index])
  raw_count[nb_index] <- rnbinom(sum(nb_index), size = risk$nb_size[nb_index],
                                mu = risk$uncapped_expected_frequency[nb_index])

  risk <- risk |>
    mutate(
      uncapped_claim_count = raw_count,
      claim_count = as.integer(pmin(uncapped_claim_count, MAX_CLAIMS)),
      count_distribution = if_else(is_nb, "negative_binomial", "poisson"),
      driver_age_band = case_when(
        youngest_driver < 25 ~ "16-24",
        youngest_driver < 40 ~ "25-39",
        youngest_driver < 65 ~ "40-64",
        TRUE ~ "65+"
      ),
      mileage_band = case_when(
        annual_mileage < 5000 ~ "under 5000",
        annual_mileage < 10000 ~ "5000-9999",
        annual_mileage < 15000 ~ "10000-14999",
        TRUE ~ "15000+"
      ),
      credit_band = case_when(
        credit_score < 580 ~ "300-579",
        credit_score < 670 ~ "580-669",
        credit_score < 740 ~ "670-739",
        TRUE ~ "740-850"
      )
    )

  stopifnot(
    all(is.finite(risk$expected_frequency)),
    all(risk$expected_frequency > 0),
    all(risk$claim_count %in% seq.int(0L, MAX_CLAIMS)),
    abs(mean(risk$expected_claim_probability) - TARGET_CLAIM_PROBABILITY[year]) < CALIBRATION_TOLERANCE
  )

    # Expand positive counts to individual claim events
    # All terms initially have full-year exposure. Accident dates are uniform
  # over the inclusive policy term, conditional on the simulated count.
  # If a later simulated total loss removes a vehicle, reconcile subsequent
  # events and future vehicle records in the severity/exposure phase.
  
  events <- risk |>
    filter(claim_count > 0L) |>
    select(vehicle_id, policy_id, account_id, policy_year, calendar_year,
           effective_date, expiration_date, claim_count) |>
    uncount(claim_count, .id = "claim_sequence") |>
    mutate(accident_date = effective_date + as.integer(floor(
      runif(n()) * (as.integer(expiration_date - effective_date) + 1L)
    ))) |>
    arrange(policy_id, vehicle_id, accident_date, claim_sequence) |>
    group_by(policy_id, vehicle_id) |>
    mutate(claim_sequence = row_number()) |>
    ungroup() |>
    mutate(claim_id = sprintf("C%02d%07d", year, row_number()))

  stopifnot(
    nrow(events) == sum(risk$claim_count),
    !anyDuplicated(events$claim_id),
    all(events$accident_date >= events$effective_date),
    all(events$accident_date <= events$expiration_date)
  )

  event_check <- risk |>
    filter(claim_count > 0L) |>
    select(policy_id, vehicle_id, claim_count) |>
    left_join(count(events, policy_id, vehicle_id, name = "event_count"),
              by = c("policy_id", "vehicle_id"), relationship = "one-to-one")
  stopifnot(!anyNA(event_check$event_count),
            all(event_check$claim_count == event_check$event_count))

  claim_history[[year]] <- events |>
    select(claim_id, vehicle_id, policy_id, account_id, policy_year,
           calendar_year, claim_sequence, accident_date)

  # Instructor-only, including ground-truth frequency and distribution info.
  frequency_history[[year]] <- risk |>
    transmute(vehicle_id, policy_id, account_id, policy_year, calendar_year,
              claim_count, expected_frequency, expected_claim_probability,
              uncapped_expected_frequency, uncapped_claim_count,
              count_distribution, nb_size = if_else(is_nb, nb_size, NA_real_))

    # Diagnostics
  
  annual_history[[year]] <- risk |>
    summarise(
      policy_year = year,
      vehicle_terms = n(),
      total_claims = sum(claim_count),
      target_claim_free_pct = 1 - TARGET_CLAIM_PROBABILITY[year],
      expected_claim_free_pct = 1 - mean(expected_claim_probability),
      actual_claim_free_pct = mean(claim_count == 0L),
      one_claim_pct = mean(claim_count == 1L),
      two_claim_pct = mean(claim_count == 2L),
      three_claim_pct = mean(claim_count == 3L),
      actual_frequency = mean(claim_count),
      expected_frequency = mean(expected_frequency),
      nb_share = mean(is_nb),
      mean_nb_size = mean(nb_size[is_nb]),
      capped_vehicle_terms = sum(uncapped_claim_count > MAX_CLAIMS),
      suppressed_claims = sum(uncapped_claim_count - claim_count),
      max_claim_count = max(claim_count),
      risk_scores_clipped = sum(log_risk_raw != log_risk),
      baseline_frequency = exp(intercept)
    )

  segment_history[[year]] <- bind_rows(lapply(
    c("driver_age_band", "mileage_band", "credit_band", "body_type",
      "vehicle_use", "performance_class", "safety_class", "density_band",
      "employment_status", "home_ownership", "count_distribution"),
    function(variable) summarize_segment(risk, variable)
  )) |>
    mutate(policy_year = year, .before = variable)

  rm(risk, events, event_check, raw_count)
}


# 6. Combine and validate the frequency and claim-event tables.
vehicle_frequency <- bind_rows(frequency_history)
claim_events <- bind_rows(claim_history)
frequency_summary <- bind_rows(annual_history)
frequency_segments <- bind_rows(segment_history)

vehicle_keys <- c("vehicle_id", "policy_id", "account_id", "policy_year")
event_counts <- vehicle_frequency |>
  select(all_of(vehicle_keys), claim_count) |>
  left_join(count(claim_events, vehicle_id, policy_id, account_id, policy_year, name = "event_count"),
            by = vehicle_keys, relationship = "one-to-one") |>
  mutate(event_count = replace_na(event_count, 0L))
event_dates <- claim_events |>
  left_join(select(policy_terms, policy_id, account_id, policy_year, calendar_year,
                   effective_date, expiration_date),
            by = c("policy_id", "account_id", "policy_year", "calendar_year"),
            relationship = "many-to-one")
event_sequences <- claim_events |>
  group_by(vehicle_id, policy_id) |>
  arrange(accident_date, claim_sequence, .by_group = TRUE) |>
  summarise(invalid_sequence = any(claim_sequence != seq_len(n())), .groups = "drop")

actual_counts <- c(
  nrow(vehicle_frequency), nrow(claim_events),
  sum(duplicated(vehicle_frequency[c("vehicle_id", "policy_id")])),
  sum(duplicated(claim_events$claim_id)),
  nrow(anti_join(vehicles, vehicle_frequency, by = vehicle_keys)),
  nrow(anti_join(vehicle_frequency, vehicles, by = vehicle_keys)),
  nrow(anti_join(claim_events, vehicle_frequency, by = vehicle_keys)),
  sum(is.na(claim_events)),
  sum(is.na(vehicle_frequency[setdiff(names(vehicle_frequency), "nb_size")])),
  sum(!vehicle_frequency$claim_count %in% seq.int(0L, MAX_CLAIMS)),
  sum(vehicle_frequency$claim_count != pmin(vehicle_frequency$uncapped_claim_count, MAX_CLAIMS)),
  sum(!vehicle_frequency$count_distribution %in% c("poisson", "negative_binomial")),
  sum(!is.na(vehicle_frequency$nb_size[vehicle_frequency$count_distribution == "poisson"])),
  sum(!is.finite(vehicle_frequency$nb_size[vehicle_frequency$count_distribution == "negative_binomial"])),
  sum(!is.finite(vehicle_frequency$expected_frequency) | vehicle_frequency$expected_frequency <= 0),
  sum(!is.finite(vehicle_frequency$expected_claim_probability) |
        vehicle_frequency$expected_claim_probability <= 0 |
        vehicle_frequency$expected_claim_probability > 1),
  sum(event_counts$claim_count != event_counts$event_count),
  sum(is.na(event_dates$effective_date) | is.na(event_dates$expiration_date) |
        event_dates$accident_date < event_dates$effective_date |
        event_dates$accident_date > event_dates$expiration_date),
  sum(event_sequences$invalid_sequence),
  sum(abs(frequency_summary$expected_claim_free_pct -
          frequency_summary$target_claim_free_pct) >= CALIBRATION_TOLERANCE)
)
expected_counts <- c(nrow(vehicles), sum(vehicle_frequency$claim_count), rep(0, 18))
checks <- tibble(
  step = "11_simulate_claim_frequency",
  check = c("Frequency records", "Claim events", "Duplicate vehicle-term keys", "Duplicate claim IDs",
            "Missing vehicle terms", "Extra vehicle terms", "Claim events without a vehicle term",
            "Missing claim event attributes", "Missing frequency attributes (except NB size)",
            "Invalid claim counts", "Incorrect capped claim counts", "Invalid count distributions",
            "Poisson terms with NB size", "NB terms without finite size",
            "Invalid expected frequency", "Invalid expected claim probability",
            "Vehicle-term claim count reconciliation failures", "Accident dates outside policy terms",
            "Invalid within-term claim sequences", "Annual expected probability calibration failures"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("One frequency record per vehicle term", "Event totals match capped counts",
              "Unique vehicle-term grain", "Unique claim event identifier",
              "All original vehicle terms represented", "No extraneous vehicle terms",
              "All claims linked to an existing vehicle term", "Complete claim event fields",
              "Only Poisson NB size may be missing", "Counts lie between zero and configured cap",
              "Original uncapped draws reconcile to capped frequency", "Valid model family",
              "NB dispersion is not applicable to Poisson terms", "NB dispersion is defined",
              "Expected counts are positive and finite", "Probabilities are valid",
              "Individual events match each vehicle-term count", "Claim dates fall inside coverage",
              "Claims ordered chronologically within term", "Expected claim-free probabilities meet targets")
)

# 7. Store annual and segment diagnostics in the same run validation table.
# Realized variation is not an error unless it materially diverges from the target.
prior_claim_counts <- c(10010, 10455, 10551, 10873, 11258)
annual <- frequency_summary
annual_diagnostics <- bind_rows(
  tibble(check = "Total claims", expected = "Prior run: 53147", actual = sprintf("%.0f", nrow(claim_events))),
  tibble(check = "Maximum claims per term", expected = as.character(MAX_CLAIMS),
         actual = sprintf("%.0f", max(vehicle_frequency$claim_count))),
  tibble(check = paste("Claims, Year", annual$policy_year),
         expected = paste("Prior run:", prior_claim_counts[annual$policy_year]),
         actual = sprintf("%.0f", annual$total_claims)),
  tibble(check = paste("Claim-free rate, Year", annual$policy_year),
         expected = sprintf("Target: %.3f%%", 100 * annual$target_claim_free_pct),
         actual = sprintf("%.3f%%", 100 * annual$actual_claim_free_pct)),
  tibble(check = paste("Claim frequency, Year", annual$policy_year),
         expected = sprintf("%.5f", annual$expected_frequency),
         actual = sprintf("%.5f", annual$actual_frequency)),
  tibble(check = paste("Negative binomial share, Year", annual$policy_year),
         expected = sprintf("Target: %.2f%%", 100 * TARGET_NB_SHARE),
         actual = sprintf("%.2f%%", 100 * annual$nb_share)),
  tibble(check = paste("Mean NB size, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.3f", annual$mean_nb_size)),
  tibble(check = paste("Terms capped, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", annual$capped_vehicle_terms)),
  tibble(check = paste("Claims suppressed, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", annual$suppressed_claims)),
  tibble(check = paste("Clipped log-risk scores, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", annual$risk_scores_clipped))
) |>
  mutate(step = "11_simulate_claim_frequency", status = "INFO",
         purpose = "Review claim frequency and mixture calibration against the original portfolio") |>
  select(step, check, expected, actual, status, purpose)

claim_free_deviation <- max(abs(annual$actual_claim_free_pct - annual$target_claim_free_pct))
cap_rate <- sum(annual$capped_vehicle_terms) / nrow(vehicle_frequency)
review_checks <- tibble(
  step = "11_simulate_claim_frequency",
  check = c("Largest annual claim-free rate deviation", "Share of vehicle terms capped"),
  expected = sprintf("At most %.3f%%", 100 * c(CLAIM_FREE_TOLERANCE, CAP_RATE_TOLERANCE)),
  actual = sprintf("%.3f%%", 100 * c(claim_free_deviation, cap_rate)),
  status = if_else(c(claim_free_deviation, cap_rate) <= c(CLAIM_FREE_TOLERANCE, CAP_RATE_TOLERANCE),
                   "PASS", "WARN"),
  purpose = c("Review if realized claim-free rates depart materially from targets",
              "Review if the claim count cap removes too much of the tail")
)

# Keep initial and final year segment comparisons for checking risk relationships
# and differential trend; use the original model's expected frequency as benchmark.
segment_diagnostics <- frequency_segments |>
  filter(policy_year %in% c(min(policy_years), max(policy_years))) |>
  transmute(step = "11_simulate_claim_frequency",
            check = paste("Year", policy_year, variable, segment, sep = " | "),
            expected = sprintf("%.5f", expected_frequency),
            actual = sprintf("%.5f", actual_frequency), status = "INFO",
            purpose = paste("Expected vs realized claim frequency;", vehicle_terms, "vehicle terms;", claims, "claims"))

checks <- bind_rows(checks, review_checks, annual_diagnostics, segment_diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "11_simulate_claim_frequency"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "11_simulate_claim_frequency.R", "FAIL", "Review validation.csv.")
  stop("Claim frequency validation failed. Review ", validation_file)
}

# 8. Save the frequency and occurrence-date tables, without loss amounts.
saveRDS(vehicle_frequency, file.path(output_dir, "vehicle_frequency.rds"))
saveRDS(claim_events, file.path(output_dir, "claim_events.rds"))
record_step(run, "11_simulate_claim_frequency.R", "PASS",
            if (any(checks$status == "WARN")) "Review warnings in validation.csv." else "")
message("Vehicle frequency and claim events saved: ", output_dir)
message("Validation: ", validation_file)
