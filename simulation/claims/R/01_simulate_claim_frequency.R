# =============================================================================
# 01_simulate_claim_frequency.R
# INSTRUCTOR ONLY -- contains the true frequency-generating process.
# Run from the project root after the population simulation (scripts 01-11).
# This script generates claim counts and occurrence dates, not loss amounts.
# All latent driver, household and substantive ACS characteristics contribute
# to risk. Vehicle repair_complexity and parts_cost_level are deliberately
# reserved for the subsequent liability severity process (cost, not occurrence).
# Structural identifiers, raw census counts and household-member demographics
# are used upstream to construct the population, not as arbitrary rating effects.
# =============================================================================

library(dplyr)
library(tidyr)
library(here)

set.seed(1201)

# =============================================================================
# 1. Configuration
# =============================================================================

# Targets are probabilities of at least one claim, NOT mean claim counts.
# Small changes preserve the approximately 97% claim-free objective.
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

population_dir <- here("simulation", "population", "data", "output")
geography_file <- here("simulation", "population", "data", "processed", "ohio_geography.rds")
output_dir <- here("simulation", "claims", "data", "output")
diagnostic_dir <- here("simulation", "claims", "diagnostics", "tables")

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)

clip <- function(x, lower, upper) pmin(pmax(x, lower), upper)

standardize <- function(x) {
  if (any(!is.finite(x))) stop("Cannot standardize non-finite values.")
  s <- sd(x)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  (x - mean(x)) / s
}

# =============================================================================
# 2. Load the existing population
# =============================================================================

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

# =============================================================================
# 3. Persistent unobserved risk and geographic risk
# =============================================================================

# A persistent account effect creates dependence between vehicles and renewals.
# A persistent vehicle effect represents additional vehicle-specific risk.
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
spatial_field <- function(longitude, latitude, range_km, n_centers = 60L) {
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
    density_score = clip(standardize(log1p(population_density)), -3, 3),
    # Because ACS predictors are correlated, combine them into interpretable
    # contextual scores instead of assigning a large coefficient to each one.
    # These are synthetic associations, not empirical or causal estimates.
    income_score = clip(standardize(log1p(median_household_income)), -3, 3),
    poverty_score = clip(standardize(poverty_rate), -3, 3),
    unemployment_score = clip(standardize(unemployment_rate), -3, 3),
    owner_score = clip(standardize(owner_occupancy_rate), -3, 3),
    socioeconomic_risk = 0.04 * poverty_score + 0.025 * unemployment_score -
      0.025 * income_score - 0.020 * owner_score,

    median_age_score = clip(standardize(median_age), -3, 3),
    young_population_score = clip(standardize(pct_under_25), -3, 3),
    older_population_score = clip(standardize(pct_65_plus), -3, 3),
    household_size_score = clip(standardize(avg_household_size), -3, 3),
    demographic_risk = 0.020 * young_population_score +
      0.015 * older_population_score - 0.010 * median_age_score +
      0.015 * household_size_score,

    # The five vehicle-availability categories collectively describe the
    # local fleet. Treat 4+ as four for this approximate index.
    vehicle_availability = pct_1_vehicle + 2 * pct_2_vehicle +
      3 * pct_3_vehicle + 4 * pct_4plus_vehicle,
    availability_score = clip(standardize(vehicle_availability), -3, 3),
    no_vehicle_score = clip(standardize(pct_no_vehicle), -3, 3),
    commute_score = clip(standardize(mean_commute_time), -3, 3),
    solo_commute_score = clip(standardize(drive_alone_rate), -3, 3),
    carpool_score = clip(standardize(carpool_rate), -3, 3),
    transit_score = clip(standardize(public_transit_rate), -3, 3),
    wfh_score = clip(standardize(work_from_home_rate), -3, 3),
    mobility_risk = 0.065 * commute_score + 0.025 * solo_commute_score +
      0.015 * carpool_score - 0.015 * transit_score - 0.035 * wfh_score +
      0.020 * availability_score - 0.010 * no_vehicle_score,
    spatial_risk = SPATIAL_SD * spatial_field(longitude, latitude, range_km = 35),
    tract_noise = rnorm(n(), 0, TRACT_NOISE_SD),
    spatial_trend = 0.025 * spatial_field(longitude, latitude, range_km = 65),
    geography_risk = 0.24 * tanh(0.9 * density_score) +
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
  mutate(segment_trend = rnorm(n(), 0, 0.025))

# =============================================================================
# 4. Driver risk relationships
# =============================================================================

# Model age at the individual driver level BEFORE summarizing the household.
# Teenagers/young drivers receive a strong, smooth effect; elderly drivers
# receive a smaller increase. Skill, attentiveness and behavior are hidden.
# No permanent driver-to-vehicle assignments are created.

summarize_driver_risk <- function(year) {
  drivers |>
    filter(policy_year == year) |>
    mutate(
      age_risk = 0.85 * exp(-((driver_age - 16) / 11)^2) +
        0.45 * plogis((driver_age - 77) / 5),
      behavior_risk =
        1.20 * (risk_taking - 2 / 7) -
        1.05 * (driving_skill - 5 / 7) -
        0.80 * (attention_level - 5 / 7) +
        0.60 * (night_driving_propensity - 2 / 7) +
        0.25 * (risk_taking > 0.50 & night_driving_propensity > 0.40),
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
      driver_risk = log(0.75 * mean(driver_relativity) +
                          0.25 * max(driver_relativity)),
      .groups = "drop"
    )
}

# =============================================================================
# 5. Distribution helpers and calibration
# =============================================================================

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

# =============================================================================
# 6. Generate each policy year's vehicle-level risk and frequency
# =============================================================================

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

  cat("\nGenerating claim frequency for Policy Year", year, "...\n")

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
      mileage_risk = 1.15 * (log1p(annual_mileage / 4000) - log1p(10000 / 4000)),
      use_risk = case_when(
        vehicle_use == "business" ~ 0.18,
        vehicle_use == "pleasure" ~ -0.08,
        TRUE ~ 0
      ),
      vehicle_risk = mileage_risk + use_risk +
        0.18 * (vehicle_age <= 2) + 0.12 * (vehicle_age >= 18) +
        0.14 * (performance_class == "high") -
        0.08 * (performance_class == "low") +
        0.10 * (safety_class == "low") - 0.06 * (safety_class == "high") +
        0.22 * (0.70 - vehicle_condition) +
        # Slightly better protection reduces the chance that a crash leads
        # to a liability injury claim. Its principal use will be severity.
        0.08 * (0.60 - occupant_protection),

      # Weak policy and latent socioeconomic effects. At fixed mileage,
      # household employment and ownership proxy for differences in use and
      # trip mix. These associations are synthetic, not causal estimates.
      employment_risk = case_when(
        employment_status == "retired" ~ -0.05,
        employment_status == "unemployed" ~ 0.03,
        employment_status == "not_in_labor_force" ~ -0.025,
        TRUE ~ 0
      ),
      policy_risk = 0.0022 * (700 - credit_score) -
        0.06 * clip(log(household_income / 75000), -2, 2) +
        employment_risk - 0.045 * (home_ownership - 0.65),

      # The same characteristic need not have the same effect in every group.
      interaction_risk =
        0.45 * sqrt(young_driver_share) * (performance_class == "high") +
        0.16 * tanh(density_score) * clip(mileage_risk, -1, 1.5) +
        0.25 * sqrt(young_driver_share) * mean_night_driving,

      # Riskier driver/vehicle combinations generally deteriorate slightly.
      # Other vehicle/tract segments can improve. Annual intercepts control
      # statewide frequency while this term changes relative risk over time.
      differential_trend = (year - 1L) * (
        0.035 * young_driver_share +
        0.018 * (performance_class == "high") +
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
      log_risk = clip(log_risk_raw, -3, 3),

      # Randomly choose Poisson or NB per vehicle term. Risk-taking, age,
      # business use, traffic density and account frailty affect the chance
      # of membership. The overall mixture is approximately 70% / 30%.
      nb_score = 0.75 * (mean_risk_taking - 2 / 7) / 0.16 +
        0.50 * young_driver_share + 0.45 * (vehicle_use == "business") +
        0.30 * tanh(density_score) + 0.50 * account_frailty,
      nb_probability = calibrate_nb_share(nb_score),
      is_nb = runif(n()) < nb_probability,

      # NB dispersion varies continuously across risk segments and terms.
      # The Poisson and NB means are calibrated on the same risk scale.
      nb_size = clip(exp(log(1.05) -
                           0.60 * (mean_risk_taking - 2 / 7) / 0.16 -
                           0.40 * young_driver_share -
                           0.25 * (vehicle_use == "business") +
                           rnorm(n(), 0, 0.25)), 0.30, 3.50)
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
    abs(mean(risk$expected_claim_probability) - TARGET_CLAIM_PROBABILITY[year]) < 1e-7
  )

  # ---------------------------------------------------------------------------
  # 6a. Expand positive counts to individual claim events
  # ---------------------------------------------------------------------------
  # All terms initially have full-year exposure. Accident dates are uniform
  # over the inclusive policy term, conditional on the simulated count.
  # If a later simulated total loss removes a vehicle, reconcile subsequent
  # events and future vehicle records in the severity/exposure phase.
  # ---------------------------------------------------------------------------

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

  # ---------------------------------------------------------------------------
  # 6b. Diagnostics
  # ---------------------------------------------------------------------------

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

  print(annual_history[[year]], width = Inf)
  rm(risk, events, event_check, raw_count)
}

# =============================================================================
# 7. Combine and validate
# =============================================================================

vehicle_frequency <- bind_rows(frequency_history)
claim_events <- bind_rows(claim_history)
frequency_summary <- bind_rows(annual_history)
frequency_segments <- bind_rows(segment_history)

stopifnot(
  nrow(vehicle_frequency) == nrow(vehicles),
  !anyDuplicated(vehicle_frequency[c("vehicle_id", "policy_id")]),
  !anyDuplicated(claim_events$claim_id),
  !anyNA(claim_events),
  nrow(claim_events) == sum(vehicle_frequency$claim_count),
  all(vehicle_frequency$claim_count %in% seq.int(0L, MAX_CLAIMS)),
  all(is.na(vehicle_frequency$nb_size[vehicle_frequency$count_distribution == "poisson"])),
  all(is.finite(vehicle_frequency$nb_size[vehicle_frequency$count_distribution == "negative_binomial"]))
)

cat("\n============================================================\n")
cat("CLAIM FREQUENCY VALIDATION\n")
cat("============================================================\n")

print(frequency_summary |>
        select(policy_year, vehicle_terms, total_claims, actual_claim_free_pct,
               one_claim_pct, two_claim_pct, three_claim_pct,
               actual_frequency, expected_frequency, nb_share,
               capped_vehicle_terms, max_claim_count), width = Inf)

cat("\nOverall claim-free proportion:", round(mean(vehicle_frequency$claim_count == 0L), 5), "\n")
cat("Total claims:", format(nrow(claim_events), big.mark = ","), "\n")
cat("Vehicle terms capped at three:", sum(frequency_summary$capped_vehicle_terms), "\n")
cat("Suppressed claims:", sum(frequency_summary$suppressed_claims), "\n")
cat("Duplicate claims: 0\n")
cat("Maximum claims per vehicle term:", max(vehicle_frequency$claim_count), "\n")
cat("============================================================\n")

cat("\nYear 1 segment diagnostics:\n")
print(filter(frequency_segments, policy_year == 1L), n = Inf, width = Inf)

# Materially outside the target would indicate a configuration issue, not a
# reason to force a particular number of rows with nonzero realized claims.
if (any(abs(frequency_summary$actual_claim_free_pct -
            frequency_summary$target_claim_free_pct) > 0.005)) {
  warning("At least one year differs from its claim-free target by more than 0.5 percentage points.")
}
if (sum(frequency_summary$capped_vehicle_terms) / nrow(vehicle_frequency) > 0.001) {
  warning("More than 0.1% of vehicle terms were capped. Review tail/dispersion assumptions.")
}

# =============================================================================
# 8. Save (instructor only)
# =============================================================================

saveRDS(vehicle_frequency, file.path(output_dir, "vehicle_frequency.rds"))
saveRDS(claim_events, file.path(output_dir, "claim_events.rds"))
readr::write_csv(frequency_summary, file.path(diagnostic_dir, "frequency_summary.csv"))
readr::write_csv(frequency_segments, file.path(diagnostic_dir, "frequency_segments.csv"))

cat("\nSaved:\n", file.path(output_dir, "vehicle_frequency.rds"), "\n",
    file.path(output_dir, "claim_events.rds"), "\n",
    file.path(diagnostic_dir, "frequency_summary.csv"), "\n",
    file.path(diagnostic_dir, "frequency_segments.csv"), "\n")
