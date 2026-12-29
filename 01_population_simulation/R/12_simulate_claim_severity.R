# Instructor only: simulate ultimate liability claim amounts and split-limit coverage.

library(dplyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths

SEED <- run$parameters$seeds[["claim_severity"]]
TARGET_YEAR1_SEVERITY <- 15000     # Conditional on a claim; AFTER policy limits
TARGET_SEVERE_SHARE <- 0.01
TARGET_ORDINARY_BI_SHARE <- 0.29  # Remaining ~70% are property damage only
PILOT_REPLICATES <- 8L             # Independent draws for baseline calibration
MAX_INJURED_PERSONS <- 4L
LARGE_LOSS_THRESHOLD <- 100000
MIN_NORMAL_CASES_PER_HIGH_LIMIT_TIER <- 3L
# Four deliberately rare excess-of-limit scenarios, including evaluation year.
EXCESS_CASE_YEARS <- c(2L, 3L, 4L, 5L)

# Nominal statewide severity trend; additional segment-specific trend is below.
ANNUAL_SEVERITY_TREND <- c(0, 0.07, 0.06, 0.08, 0.055)
SEVERITY_LEVEL <- cumprod(1 + ANNUAL_SEVERITY_TREND)

# Size of additional accident-specific severity variation shared by injured
# persons and property damage. Distribution noise is applied separately.
ACCIDENT_SHOCK_SD <- 0.45

# Geographic and conditional severity parameters.
SCORE_BOUNDS <- c(-3, 3)
COUNTY_COST_SD <- 0.08
COUNTY_TREND_SD <- 0.012
GEO <- c(income = 0.08, density = 0.05, commute = 0.04)
PD <- c(repair = 0.25, parts = 0.32, heavy = 0.12, performance = 0.08,
        value = 0.07, base_value = 15000)
BI <- c(heavy = 0.20, performance = 0.14, protection = 0.30, taking = 0.22,
        night = 0.18, skill = 0.10, attention = 0.10, young_interaction = 0.12,
        income = 0.035, base_income = 75000)
INJURY <- c(performance = 0.40, heavy = 0.20, protection = 0.45, night = 0.60,
            taking = 0.45, young_interaction = 0.15)
SEVERE <- c(performance = 0.50, heavy = 0.22, taking = 0.95, night = 0.70,
            protection = 0.45, young = 0.35)
PD_PARTS_TREND <- 0.035
BI_BASE_TREND <- 0.012
BI_PERFORMANCE_TREND <- 0.016
# Ground-up mixture parameters (before the calibrated overall dollar scale).
P_PD_WITH_INJURY <- 0.90
PD_LOGNORMAL <- c(intercept = 0.20, repair = 0.60)
PD_CV <- c(low = 0.75, high = 1.55, heavy = 0.15, min = 0.65, max = 1.85)
PD_BASE_MEAN <- 5500
PD_SEVERE_FACTOR <- 2.2
PD_ORDINARY_FACTOR <- 1.25
ORDINARY_PERSON_THRESHOLDS <- c(0.80, 0.96, 0.995)
SEVERE_PERSON_THRESHOLDS <- c(0.45, 0.80, 0.95)
ORDINARY_LOGNORMAL <- c(intercept = 0.55, taking = 0.50)
P_SEVERE_PARETO <- 0.45
SEVERE_BI_CV <- c(1.5, 2.8)
ORDINARY_BI_CV <- c(1.0, 2.0)
BI_PARETO <- c(low = 1.45, high = 2.3, performance = 0.10, min = 1.25, max = 2.5)
SEVERE_BI_MEAN <- 120000
ORDINARY_BI_MEAN <- 21000
ADDITIONAL_PERSON_FACTOR <- 0.75
EXCESS_MINIMUM <- 10000
EXCESS_MAXIMUM <- 50000
EXCESS_SUPPORT_RANGE <- c(1.10, 1.50)
EXCESS_SUPPORT_ADD <- 200000
TAIL_FIRST_PERSON_RANGE <- c(1.15, 1.65)
TAIL_SECOND_PERSON_RANGE <- c(0.25, 0.85)
HIGH_LIMIT_PACKAGES <- c("100/300/100", "250/500/100", "500/500/250")
REALIZED_SEVERITY_TOLERANCE <- 0.15
MONEY_TOLERANCE <- 0.02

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

# 1. Convert existing liability selections to split-limit coverage packages
# These are fictional coverage packages, not statements about legal minimums.
# Preserve the exact policy-level selection and renewals. Do not overwrite the
# original policy_characteristics.rds or require a new population/frequency run.
# Downstream student tables should use the NEW limits, not the old CSL amount.

limit_mapping <- tibble(
  legacy_liability_limit = c(65000L, 100000L, 300000L, 500000L, 1000000L),
  bi_limit_per_person = c(25000L, 50000L, 100000L, 250000L, 500000L),
  bi_limit_per_accident = c(50000L, 100000L, 300000L, 500000L, 500000L),
  pd_limit = c(25000L, 50000L, 100000L, 100000L, 250000L),
  liability_package = c("25/50/25", "50/100/50", "100/300/100",
                        "250/500/100", "500/500/250")
)

policy_split_limits <- readRDS(file.path(population_dir, "policy_characteristics.rds")) |>
  transmute(policy_id, account_id, policy_year,
            legacy_liability_limit = liability_limit) |>
  left_join(limit_mapping, by = "legacy_liability_limit", relationship = "many-to-one")

stopifnot(!anyNA(policy_split_limits),
          !anyDuplicated(policy_split_limits$policy_id),
          all(policy_split_limits$bi_limit_per_person <= policy_split_limits$bi_limit_per_accident))

# 2. Load claim events and relevant existing characteristics

claim_events <- readRDS(file.path(output_dir, "claim_events.rds")) |>
  arrange(policy_year, claim_id)

vehicles <- readRDS(file.path(population_dir, "vehicles.rds")) |>
  select(vehicle_id, policy_id, account_id, policy_year, vehicle_age,
         vehicle_value, body_type, performance_class, safety_class, vehicle_use,
         repair_complexity, parts_cost_level, occupant_protection, vehicle_condition)

# Denominator for ultimate loss cost diagnostics BEFORE short-term exposure
# adjustment. The subsequent total-loss/exposure step will refine exposure.
vehicle_terms_by_year <- count(vehicles, policy_year, name = "vehicle_terms")

accounts <- readRDS(file.path(population_dir, "accounts.rds")) |>
  select(account_id, tract_geoid)

households <- readRDS(file.path(population_dir, "household_characteristics.rds")) |>
  select(account_id, policy_year, household_income)

# No permanent driver-to-vehicle assignment. Draw on the household's pool
# of drivers when determining accident severity, as with frequency.
driver_summary <- readRDS(file.path(population_dir, "drivers.rds")) |>
  semi_join(claim_events |> distinct(policy_id), by = "policy_id") |>
  group_by(policy_id, account_id, policy_year) |>
  summarise(
    youngest_driver = min(driver_age),
    young_share = mean(driver_age < 25),
    mean_risk_taking = mean(risk_taking),
    mean_night_driving = mean(night_driving_propensity),
    mean_driving_skill = mean(driving_skill),
    mean_attention = mean(attention_level),
    .groups = "drop"
  )

geography <- readRDS(geography_file) |>
  sf::st_drop_geometry() |>
  select(tract_geoid, county_fips, population_density, median_household_income,
         mean_commute_time) |>
  arrange(tract_geoid) |>
  mutate(
    density_score = clip(standardize(log1p(population_density)), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    local_income_score = clip(standardize(log1p(median_household_income)), SCORE_BOUNDS[1], SCORE_BOUNDS[2]),
    commute_score = clip(standardize(mean_commute_time), SCORE_BOUNDS[1], SCORE_BOUNDS[2])
  )

set.seed(SEED)
county_effects <- geography |>
  distinct(county_fips) |>
  arrange(county_fips) |>
  mutate(county_cost_effect = rnorm(n(), 0, COUNTY_COST_SD),
         county_cost_trend = rnorm(n(), 0, COUNTY_TREND_SD))

geography <- geography |>
  left_join(county_effects, by = "county_fips", relationship = "many-to-one") |>
  mutate(geographic_cost_risk = GEO[["income"]] * local_income_score +
           GEO[["density"]] * tanh(density_score) + GEO[["commute"]] * commute_score + county_cost_effect) |>
  select(tract_geoid, density_score, geographic_cost_risk, county_cost_trend)

risk <- claim_events |>
  left_join(vehicles, by = c("vehicle_id", "policy_id", "account_id", "policy_year"),
            relationship = "many-to-one") |>
  left_join(policy_split_limits, by = c("policy_id", "account_id", "policy_year"),
            relationship = "many-to-one") |>
  left_join(driver_summary, by = c("policy_id", "account_id", "policy_year"),
            relationship = "many-to-one") |>
  left_join(accounts, by = "account_id", relationship = "many-to-one") |>
  left_join(households, by = c("account_id", "policy_year"), relationship = "many-to-one") |>
  left_join(geography, by = "tract_geoid", relationship = "many-to-one")

stopifnot(nrow(risk) == nrow(claim_events), !anyNA(risk),
          !anyDuplicated(risk$claim_id),
          all(risk$policy_year %in% seq_along(SEVERITY_LEVEL)),
          all(risk$vehicle_value > 0), all(risk$household_income > 0),
          all(risk$bi_limit_per_person > 0), all(risk$pd_limit > 0))

# 3. Specify weak/moderate conditional severity and claim-type relationships
# Most variance comes from claim type, individual severity distributions and
# accident-specific noise. Rating variables change conditional EXPECTATIONS,
# not the realized severity deterministically.

risk <- risk |>
  mutate(
    heavy_vehicle = body_type %in% c("pickup", "suv"),
    high_performance = performance_class == "high",
    # Hidden own-vehicle repair-cost characteristics are proxies for accident
    # characteristics and local collision costs; no own-vehicle coverage loss
    # is included in the simulated liability amount.
    pd_log_risk = PD[["repair"]] * (repair_complexity - 0.50) +
      PD[["parts"]] * (parts_cost_level - 0.50) + PD[["heavy"]] * heavy_vehicle +
      PD[["performance"]] * high_performance + geographic_cost_risk +
      PD[["value"]] * clip(log(vehicle_value / PD[["base_value"]]), -2, 2),
    bi_log_risk = BI[["heavy"]] * heavy_vehicle + BI[["performance"]] * high_performance +
      BI[["protection"]] * (0.60 - occupant_protection) +
      BI[["taking"]] * (mean_risk_taking - 2 / 7) +
      BI[["night"]] * (mean_night_driving - 2 / 7) -
      BI[["skill"]] * (mean_driving_skill - 5 / 7) -
      BI[["attention"]] * (mean_attention - 5 / 7) +
      BI[["young_interaction"]] * sqrt(young_share) * high_performance +
      geographic_cost_risk + BI[["income"]] * clip(log(household_income / BI[["base_income"]]), -2, 2),
    injury_score = INJURY[["performance"]] * high_performance + INJURY[["heavy"]] * heavy_vehicle +
      INJURY[["protection"]] * (0.60 - occupant_protection) +
      INJURY[["night"]] * (mean_night_driving - 2 / 7) +
      INJURY[["taking"]] * (mean_risk_taking - 2 / 7) +
      INJURY[["young_interaction"]] * sqrt(young_share) * high_performance,
    severe_score = SEVERE[["performance"]] * high_performance + SEVERE[["heavy"]] * heavy_vehicle +
      SEVERE[["taking"]] * (mean_risk_taking - 2 / 7) +
      SEVERE[["night"]] * (mean_night_driving - 2 / 7) +
      SEVERE[["protection"]] * (0.60 - occupant_protection) +
      SEVERE[["young"]] * sqrt(young_share),
    # Segment-specific inflation atop the nominal statewide level.
    pd_trend = SEVERITY_LEVEL[policy_year] * exp((policy_year - 1L) * (
      PD_PARTS_TREND * (parts_cost_level - 0.50) + county_cost_trend)),
    bi_trend = SEVERITY_LEVEL[policy_year] * exp((policy_year - 1L) * (
      BI_BASE_TREND + BI_PERFORMANCE_TREND * high_performance + county_cost_trend))
  )

severe_intercept <- uniroot(
  function(a) mean(plogis(a + risk$severe_score)) - TARGET_SEVERE_SHARE,
  c(-20, 20), tol = 1e-10
)$root
risk$p_severe <- plogis(severe_intercept + risk$severe_score)

injury_intercept <- uniroot(
  function(a) mean((1 - risk$p_severe) * plogis(a + risk$injury_score)) -
    TARGET_ORDINARY_BI_SHARE,
  c(-20, 20), tol = 1e-10
)$root
risk$p_ordinary_bi <- (1 - risk$p_severe) * plogis(injury_intercept + risk$injury_score)

# 4. Random severity distributions and internal injured-person simulation

# All components use a conditional mean with heterogeneous CV/shape. Lognormal
# and Gamma use mu and CV; Pareto uses mu and alpha (finite mean, heavy tail).
# A mixture of families and varying parameters avoids one homogeneous severity
# distribution. The Pareto tail is subsequently subject to liability limits.

draw_positive <- function(family, mu, cv, alpha) {
  result <- numeric(length(mu))
  g <- family == "gamma"
  l <- family == "lognormal"
  p <- family == "pareto"
  if (any(g)) {
    shape <- 1 / cv[g]^2
    result[g] <- rgamma(sum(g), shape = shape, scale = mu[g] / shape)
  }
  if (any(l)) {
    variance_log <- log1p(cv[l]^2)
    result[l] <- rlnorm(sum(l), log(mu[l]) - variance_log / 2, sqrt(variance_log))
  }
  if (any(p)) {
    minimum <- mu[p] * (alpha[p] - 1) / alpha[p]
    result[p] <- minimum / (1 - runif(sum(p)))^(1 / alpha[p])
  }
  stopifnot(all(is.finite(result)), all(result > 0),
            all(family %in% c("gamma", "lognormal", "pareto")))
  result
}

# One draw of latent claim type, severity family, and ground-up claim amounts.
# Each row remains one claim event, regardless of how many persons are injured.

draw_ground_up <- function(data) {
  n <- nrow(data)
  u <- runif(n)
  severe <- u < data$p_severe
  ordinary <- !severe & u < data$p_severe + data$p_ordinary_bi
  injury <- severe | ordinary
  claim_type <- ifelse(severe, "severe_bi", ifelse(ordinary, "ordinary_bi", "pd_only"))

  # Some injury accidents do not include a third-party property damage payment.
  pd_present <- !injury | runif(n) < P_PD_WITH_INJURY
  shock <- rlnorm(n, -ACCIDENT_SHOCK_SD^2 / 2, ACCIDENT_SHOCK_SD)

  pd_family <- ifelse(runif(n) < plogis(PD_LOGNORMAL[["intercept"]] + PD_LOGNORMAL[["repair"]] * (data$repair_complexity - 0.50)),
                      "lognormal", "gamma")
  pd_cv <- clip(runif(n, PD_CV[["low"]], PD_CV[["high"]]) + PD_CV[["heavy"]] * data$heavy_vehicle, PD_CV[["min"]], PD_CV[["max"]])
  pd_mu <- PD_BASE_MEAN * exp(data$pd_log_risk) * data$pd_trend * shock *
    ifelse(severe, PD_SEVERE_FACTOR, ifelse(ordinary, PD_ORDINARY_FACTOR, 1.0))
  pd <- draw_positive(pd_family, pd_mu, pd_cv, rep(2.0, n))
  pd[!pd_present] <- 0
  pd_family[!pd_present] <- "none"

  # Typical injury accidents have one injured person; severe accidents are
  # more likely to involve several. Counts cap at four for simplicity.
  u_people <- runif(n)
  n_people <- integer(n)
  n_people[ordinary] <- 1L + (u_people[ordinary] > ORDINARY_PERSON_THRESHOLDS[1]) +
    (u_people[ordinary] > ORDINARY_PERSON_THRESHOLDS[2]) + (u_people[ordinary] > ORDINARY_PERSON_THRESHOLDS[3])
  n_people[severe] <- 1L + (u_people[severe] > SEVERE_PERSON_THRESHOLDS[1]) +
    (u_people[severe] > SEVERE_PERSON_THRESHOLDS[2]) + (u_people[severe] > SEVERE_PERSON_THRESHOLDS[3])

  bi_family <- rep("none", n)
  bi_family[ordinary] <- ifelse(runif(sum(ordinary)) <
                                  plogis(ORDINARY_LOGNORMAL[["intercept"]] + ORDINARY_LOGNORMAL[["taking"]] * (data$mean_risk_taking[ordinary] - 2 / 7)),
                                "lognormal", "gamma")
  bi_family[severe] <- ifelse(runif(sum(severe)) < P_SEVERE_PARETO, "pareto", "lognormal")
  bi_cv <- ifelse(severe, runif(n, SEVERE_BI_CV[1], SEVERE_BI_CV[2]), runif(n, ORDINARY_BI_CV[1], ORDINARY_BI_CV[2]))
  bi_alpha <- clip(runif(n, BI_PARETO[["low"]], BI_PARETO[["high"]]) - BI_PARETO[["performance"]] * data$high_performance, BI_PARETO[["min"]], BI_PARETO[["max"]])
  bi_mu <- ifelse(severe, SEVERE_BI_MEAN, ORDINARY_BI_MEAN) * exp(data$bi_log_risk) * data$bi_trend * shock

  bi <- matrix(0, nrow = n, ncol = MAX_INJURED_PERSONS)
  for (person in seq_len(MAX_INJURED_PERSONS)) {
    active <- n_people >= person
    # The first injured claimant need not be the largest ultimately, but
    # additional persons have a somewhat lower expected injury amount.
    person_mu <- bi_mu[active] * if (person == 1L) 1 else ADDITIONAL_PERSON_FACTOR
    if (any(active)) {
      bi[active, person] <- draw_positive(bi_family[active], person_mu,
                                          bi_cv[active], bi_alpha[active])
    }
  }

  list(pd = pd, bi = bi, n_people = as.integer(n_people), claim_type = claim_type,
       pd_family = pd_family, bi_family = bi_family)
}

# 5. Apply per-person BI limits, accident BI limits, and PD limits

# First limit each injured person to the BI per-person amount, then cap the
# sum at the accident BI limit. If the aggregate limit binds, allocate the
# reduced BI payment in proportion to the individually limited amounts.
# Property damage receives its own limit. No expense loads are applied here.

apply_limits <- function(pd, bi, person_limit, accident_limit, pd_limit) {
  n <- length(pd)
  per_person_limit <- matrix(person_limit, nrow = n, ncol = ncol(bi))
  bi_person_limited <- pmin(bi, per_person_limit)
  bi_sum <- rowSums(bi_person_limited)
  limited_bi <- pmin(bi_sum, accident_limit)
  allocation_ratio <- ifelse(bi_sum > 0, limited_bi / pmax(bi_sum, 1e-12), 1)
  allocated_bi <- bi_person_limited * allocation_ratio
  limited_pd <- pmin(pd, pd_limit)
  list(
    ground_up_bi = rowSums(bi),
    ground_up_pd = pd,
    limited_bi = limited_bi,
    limited_pd = limited_pd,
    person_hit = rowSums(bi >= per_person_limit & bi > 0) > 0,
    accident_hit = limited_bi >= accident_limit,
    pd_hit = limited_pd >= pd_limit,
    max_allocated_bi_person = apply(allocated_bi, 1, max),
    total_limited = limited_bi + limited_pd
  )
}

# 6. Calibrate Year 1 post-limit severity with independent pilot draws
# Use simulated Year 1 claim records and independent severity realizations to
# approximate the expected aggregate LIMITED severity. Freeze the resulting
# scale, then independently generate ultimate claims for all five years.
# This does not force the realized average to be exactly $15,000, nor does it
# remove genuine severity trend or random portfolio variation in later years.

pilot_risk <- filter(risk, policy_year == 1L)
stopifnot(nrow(pilot_risk) > 0L)
pilot_draws <- lapply(seq_len(PILOT_REPLICATES), function(i) draw_ground_up(pilot_risk))

# Faster equivalent of apply_limits for repeated scalar calibration; no need
# to allocate capped payments to persons during the pilot calculation.
pilot_mean_severity <- function(log_scale) {
  scale <- exp(log_scale)
  limit_matrix <- matrix(pilot_risk$bi_limit_per_person,
                         nrow = nrow(pilot_risk), ncol = MAX_INJURED_PERSONS)
  mean(vapply(pilot_draws, function(draw) {
    limited_bi <- pmin(rowSums(pmin(draw$bi * scale, limit_matrix)),
                       pilot_risk$bi_limit_per_accident)
    mean(limited_bi + pmin(draw$pd * scale, pilot_risk$pd_limit))
  }, numeric(1)))
}

severity_log_scale <- uniroot(
  function(s) pilot_mean_severity(s) - TARGET_YEAR1_SEVERITY,
  interval = c(log(0.01), log(100)), tol = 1e-9
)$root
severity_scale <- exp(severity_log_scale)
pilot_calibrated_mean <- pilot_mean_severity(severity_log_scale)
rm(pilot_draws, pilot_risk)

# 7. Generate the actual ultimate loss realizations

draw <- draw_ground_up(risk)
# Round once at the ground-up component level, preserving positive claims.
raw_pd <- ifelse(draw$pd > 0, pmax(1, round(draw$pd * severity_scale, 2)), 0)
raw_bi <- draw$bi
raw_bi[raw_bi > 0] <- pmax(1, round(raw_bi[raw_bi > 0] * severity_scale, 2))

claim_type <- draw$claim_type
pd_family <- draw$pd_family
bi_family <- draw$bi_family
n_people <- draw$n_people
rm(draw)

recalculate_losses <- function() {
  apply_limits(raw_pd, raw_bi, risk$bi_limit_per_person,
               risk$bi_limit_per_accident, risk$pd_limit)
}
loss <- recalculate_losses()

# 8. Rare, deliberate excess-of-limit and limit-exhaustion scenarios
# Prefer naturally occurring large losses. A small number of instructor-only
# stress scenarios are explicitly guaranteed; they are assigned randomly to
# eligible existing accidents, not to fixed record IDs or invented claims.
# This preserves the frequency population and allows rare severe cases to
# affect model validation. These flags/families must never be student features.

n_claims <- nrow(risk)
excess_loss <- numeric(n_claims)
excess_case <- rep(FALSE, n_claims)
seeded_tail <- rep(FALSE, n_claims)
seed_reason <- rep("none", n_claims)

# Helper that avoids R's special sample(x, 1) behavior when x is a scalar.
pick_one <- function(indices) indices[sample.int(length(indices), 1L)]

# 8a. Four simulated extra-contractual ("bad-faith") payments
# The normal indemnity still respects all split limits. We add a separate
# excess payment to BI and guarantee the final combined liability payment
# even exceeds BI accident limit + PD limit for these cases.
# The excess is kept below the simulated unpaid ground-up BI damages.

for (year in EXCESS_CASE_YEARS) {
  # Prefer an existing severe accident already exhausting the BI limit, with
  # enough unpaid injury damages to exceed even the combined coverage cap.
  excess_available <- loss$ground_up_bi - loss$limited_bi
  unused_pd_limit <- risk$pd_limit - loss$limited_pd
  eligible <- which(risk$policy_year == year & !excess_case & loss$accident_hit &
                      excess_available >= unused_pd_limit + EXCESS_MINIMUM)

  if (length(eligible) == 0L) {
    # Very rare fallback: promote an existing severe/BI event to a catastrophic
    # multi-person accident, preserving its claim ID and counted occurrence.
    candidates <- which(risk$policy_year == year & !excess_case &
                          claim_type == "severe_bi")
    if (!length(candidates)) candidates <- which(risk$policy_year == year & !excess_case &
                                                  claim_type == "ordinary_bi")
    if (!length(candidates)) candidates <- which(risk$policy_year == year & !excess_case)
    stopifnot(length(candidates) > 0L)
    i <- pick_one(candidates)
    people <- as.integer(ceiling(risk$bi_limit_per_accident[i] / risk$bi_limit_per_person[i]))
    stopifnot(people <= MAX_INJURED_PERSONS)
    raw_bi[i, ] <- 0
    raw_bi[i, seq_len(people)] <- round(risk$bi_limit_per_person[i] *
                                        runif(people, EXCESS_SUPPORT_RANGE[1], EXCESS_SUPPORT_RANGE[2]), 2)
    raw_bi[i, 1] <- raw_bi[i, 1] + risk$pd_limit[i] + EXCESS_SUPPORT_ADD
    n_people[i] <- people
    claim_type[i] <- "severe_bi"
    bi_family[i] <- "seeded_tail"
    seeded_tail[i] <- TRUE
    seed_reason[i] <- "excess_case_support"
    loss <- recalculate_losses()
    eligible <- i
  }

  i <- pick_one(eligible)
  available <- loss$ground_up_bi[i] - loss$limited_bi[i]
  unused_pd <- risk$pd_limit[i] - loss$limited_pd[i]
  excess_loss[i] <- round(min(available, unused_pd + runif(1, EXCESS_MINIMUM, EXCESS_MAXIMUM)), 2)
  excess_case[i] <- TRUE
}

# 8b. Ensure several ordinary, legitimate high-limit outcomes
# 100/300 and 250/500: at least one individual exhausts the per-person BI
# limit AND the combined BI payment exceeds the per-person limit (because
# multiple people are injured), without breaching the per-accident cap.
# 500/500: combined BI payment reaches exactly $500,000.
# We only inject additional tail realizations if naturally occurring claims
# don't already meet the minimum. Excess-payment cases cannot count here.

high_limit_packages <- HIGH_LIMIT_PACKAGES

normal_limit_case <- function(package) {
  same <- risk$liability_package == package & !excess_case
  if (package == "500/500/250") {
    same & loss$limited_bi == 500000
  } else {
    same & loss$person_hit & n_people >= 2L &
      loss$limited_bi > risk$bi_limit_per_person &
      loss$limited_bi <= risk$bi_limit_per_accident
  }
}

for (package in high_limit_packages) {
  existing <- sum(normal_limit_case(package))
  missing_cases <- max(0L, MIN_NORMAL_CASES_PER_HIGH_LIMIT_TIER - existing)
  if (missing_cases > 0L) {
    for (j in seq_len(missing_cases)) {
      eligible <- which(risk$liability_package == package & !excess_case &
                          !seeded_tail & !normal_limit_case(package) &
                          claim_type == "severe_bi")
      if (!length(eligible)) eligible <- which(risk$liability_package == package &
                                               !excess_case & !seeded_tail &
                                               !normal_limit_case(package) &
                                               claim_type == "ordinary_bi")
      if (!length(eligible)) eligible <- which(risk$liability_package == package &
                                               !excess_case & !seeded_tail &
                                               !normal_limit_case(package))
      stopifnot(length(eligible) > 0L)
      i <- pick_one(eligible)
      per_person <- risk$bi_limit_per_person[i]
      raw_bi[i, ] <- 0
      raw_bi[i, 1] <- round(per_person * runif(1, TAIL_FIRST_PERSON_RANGE[1], TAIL_FIRST_PERSON_RANGE[2]), 2)
      if (package == "500/500/250") {
        n_people[i] <- 1L
      } else {
        raw_bi[i, 2] <- round(per_person * runif(1, TAIL_SECOND_PERSON_RANGE[1], TAIL_SECOND_PERSON_RANGE[2]), 2)
        n_people[i] <- 2L
      }
      claim_type[i] <- "severe_bi"
      bi_family[i] <- "seeded_tail"
      seeded_tail[i] <- TRUE
      seed_reason[i] <- "high_limit_minimum"
      loss <- recalculate_losses()
    }
  }
  stopifnot(sum(normal_limit_case(package)) >= MIN_NORMAL_CASES_PER_HIGH_LIMIT_TIER)
}

# 9. Assemble individual ultimate liability claims and validate

ultimate_claims <- risk |>
  transmute(
    claim_id, vehicle_id, policy_id, account_id, policy_year, calendar_year,
    claim_sequence, accident_date,
    liability_package, bi_limit_per_person, bi_limit_per_accident, pd_limit,
    claim_type = .env$claim_type,
    injured_person_count = n_people,
    pd_distribution = pd_family,
    bi_distribution = bi_family,
    ground_up_pd = loss$ground_up_pd,
    ground_up_bi = loss$ground_up_bi,
    ground_up_loss = round(loss$ground_up_pd + loss$ground_up_bi, 2),
    limited_pd = round(loss$limited_pd, 2),
    limited_bi = round(loss$limited_bi, 2),
    max_allocated_bi_per_person = loss$max_allocated_bi_person,
    limited_liability_loss = round(loss$total_limited, 2),
    excess_liability_loss = excess_loss,
    ultimate_incurred_loss = round(loss$total_limited + excess_loss, 2),
    bi_person_limit_hit_ind = loss$person_hit,
    bi_accident_limit_hit_ind = loss$accident_hit,
    pd_limit_hit_ind = loss$pd_hit,
    excess_of_limit_ind = excess_case,
    large_loss_ind = ultimate_incurred_loss >= LARGE_LOSS_THRESHOLD,
    seeded_tail_ind = seeded_tail,
    seed_reason = seed_reason
  )

normal <- !ultimate_claims$excess_of_limit_ind
combined_limit <- ultimate_claims$bi_limit_per_accident + ultimate_claims$pd_limit

# 10. Diagnostics

severity_summary <- ultimate_claims |>
  group_by(policy_year) |>
  summarise(
    claims = n(),
    total_ultimate_loss = sum(ultimate_incurred_loss),
    average_severity = mean(ultimate_incurred_loss),
    median_severity = median(ultimate_incurred_loss),
    severity_sd = sd(ultimate_incurred_loss),
    p90 = as.numeric(quantile(ultimate_incurred_loss, 0.90)),
    p95 = as.numeric(quantile(ultimate_incurred_loss, 0.95)),
    p99 = as.numeric(quantile(ultimate_incurred_loss, 0.99)),
    max_severity = max(ultimate_incurred_loss),
    large_claims = sum(large_loss_ind),
    large_loss_share = sum(ultimate_incurred_loss[large_loss_ind]) / sum(ultimate_incurred_loss),
    excess_cases = sum(excess_of_limit_ind),
    seeded_tail_cases = sum(seeded_tail_ind),
    .groups = "drop"
  ) |>
  left_join(vehicle_terms_by_year, by = "policy_year", relationship = "one-to-one") |>
  mutate(provisional_pure_premium = total_ultimate_loss / vehicle_terms)

severity_by_limit <- ultimate_claims |>
  group_by(liability_package) |>
  summarise(
    claims = n(), average_severity = mean(ultimate_incurred_loss),
    median_severity = median(ultimate_incurred_loss), max_severity = max(ultimate_incurred_loss),
    per_person_bi_hits = sum(bi_person_limit_hit_ind),
    per_accident_bi_hits = sum(bi_accident_limit_hit_ind),
    pd_hits = sum(pd_limit_hit_ind),
    bi_exceeds_per_person = sum(limited_bi > bi_limit_per_person & !excess_of_limit_ind),
    large_claims = sum(large_loss_ind), excess_cases = sum(excess_of_limit_ind),
    seeded_tail_cases = sum(seeded_tail_ind), .groups = "drop"
  )

# Claim-level segment observations are noisy on purpose; compare broad groups.
severity_segments <- risk |>
  transmute(policy_year, body_type, performance_class, safety_class, vehicle_use,
            youngest_age_band = case_when(youngest_driver < 25 ~ "16-24",
                                          youngest_driver < 40 ~ "25-39",
                                          youngest_driver < 65 ~ "40-64",
                                          TRUE ~ "65+"),
            ultimate_incurred_loss = ultimate_claims$ultimate_incurred_loss)

severity_segments <- bind_rows(lapply(
  c("body_type", "performance_class", "safety_class", "vehicle_use", "youngest_age_band"),
  function(variable) {
    severity_segments |>
      group_by(policy_year, segment = as.character(.data[[variable]])) |>
      summarise(claims = n(), mean_severity = mean(ultimate_incurred_loss),
                median_severity = median(ultimate_incurred_loss),
                total_ultimate_loss = sum(ultimate_incurred_loss), .groups = "drop") |>
      mutate(variable = .env$variable, .before = segment)
  }
))



# 11. Record structural validation and severity diagnostics.
event_keys <- c("claim_id", "vehicle_id", "policy_id", "account_id", "policy_year",
                "calendar_year", "claim_sequence", "accident_date")
policy_keys <- c("policy_id", "account_id", "policy_year")
policy_count <- nrow(readRDS(file.path(population_dir, "policy_characteristics.rds")))
package_checks <- vapply(high_limit_packages, function(x) sum(normal_limit_case(x)), numeric(1))
excess_years <- sort(ultimate_claims$policy_year[!normal])

actual_counts <- c(
  nrow(policy_split_limits), nrow(ultimate_claims),
  sum(duplicated(policy_split_limits$policy_id)),
  sum(is.na(policy_split_limits)),
  sum(duplicated(ultimate_claims$claim_id)),
  sum(is.na(ultimate_claims)),
  nrow(anti_join(claim_events, ultimate_claims, by = event_keys)),
  nrow(anti_join(ultimate_claims, claim_events, by = event_keys)),
  nrow(anti_join(ultimate_claims, policy_split_limits,
                 by = c(policy_keys, "liability_package", "bi_limit_per_person",
                        "bi_limit_per_accident", "pd_limit"))),
  sum(!is.finite(ultimate_claims$ultimate_incurred_loss) | ultimate_claims$ultimate_incurred_loss <= 0),
  sum(ultimate_claims$limited_pd > ultimate_claims$pd_limit),
  sum(ultimate_claims$limited_bi > ultimate_claims$bi_limit_per_accident),
  sum(ultimate_claims$max_allocated_bi_per_person > ultimate_claims$bi_limit_per_person + 1e-6),
  sum(ultimate_claims$ultimate_incurred_loss[normal] > combined_limit[normal] + 0.01),
  sum(ultimate_claims$ultimate_incurred_loss[!normal] <= combined_limit[!normal]),
  sum(ultimate_claims$ultimate_incurred_loss > ultimate_claims$ground_up_loss + MONEY_TOLERANCE),
  sum(ultimate_claims$injured_person_count != rowSums(raw_bi > 0)),
  sum(ultimate_claims$excess_liability_loss[normal] != 0),
  sum(ultimate_claims$excess_liability_loss[!normal] <= 0),
  sum(abs(ultimate_claims$limited_liability_loss -
            ultimate_claims$limited_pd - ultimate_claims$limited_bi) > MONEY_TOLERANCE),
  sum(abs(ultimate_claims$ultimate_incurred_loss -
            ultimate_claims$limited_liability_loss - ultimate_claims$excess_liability_loss) > MONEY_TOLERANCE),
  sum(abs(ultimate_claims$ultimate_incurred_loss * 100 -
            round(ultimate_claims$ultimate_incurred_loss * 100)) > 1e-6),
  as.integer(!identical(as.integer(excess_years), as.integer(sort(EXCESS_CASE_YEARS)))),
  sum(package_checks < MIN_NORMAL_CASES_PER_HIGH_LIMIT_TIER),
  as.integer(abs(pilot_calibrated_mean - TARGET_YEAR1_SEVERITY) > 0.01),
  sum(!normal)
)
expected_counts <- c(policy_count, nrow(claim_events), rep(0, 23), length(EXCESS_CASE_YEARS))
checks <- tibble(
  step = "12_simulate_claim_severity",
  check = c("Policy split-limit records", "Ultimate claim records", "Duplicate policy limit keys",
            "Missing policy limit attributes", "Duplicate claim IDs", "Missing ultimate claim attributes",
            "Missing or changed claim events", "Extra or changed claim events",
            "Claims with incorrect policy limits", "Nonpositive or invalid ultimate losses",
            "Property damage limit violations", "BI accident limit violations", "BI person limit violations",
            "Ordinary combined-limit violations", "Designated excess claims not exceeding combined limit",
            "Ultimate losses exceeding ground-up damages", "Injured-person count mismatches",
            "Ordinary claims with excess payments", "Designated excess claims without excess payments",
            "Limited component reconciliation failures", "Ultimate loss reconciliation failures",
            "Ultimate amounts not cent-precise", "Excess case year allocation mismatch",
            "High-limit packages below minimum examples", "Independent pilot calibration failure",
            "Designated excess-of-limit claims"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("One split-limit package per original policy term", "One severity per existing occurrence",
              "Unique policy keys", "Complete liability package data", "Unique claim identifiers",
              "Complete ultimate claim information", "Original events and dates preserved",
              "No additional or modified claim events", "Claim coverage matches policy selection",
              "Every occurrence has a positive finite ultimate", "Ordinary PD indemnity respects PD limit",
              "Ordinary BI indemnity respects accident limit", "Individual BI payments respect person limit",
              "Ordinary claims respect combined cap", "Extra-contractual cases actually exceed coverage cap",
              "Ultimate never materially exceeds ground-up damage", "Injured-person totals match raw draws",
              "Excess payments are limited to selected scenarios", "All designated scenarios include excess",
              "BI plus PD equals ordinary indemnity", "Ordinary indemnity plus excess equals ultimate",
              "Loss amounts are recorded to cents", "One excess scenario in each designated year",
              "Rare legitimate high-limit examples exist", "Pilot limited severity meets configured target",
              "Exact number of designated excess scenarios")
)

annual <- severity_summary
prior_losses <- c(152606908, 162021414, 174023899, 194584656, 207304367)
prior_large_claims <- c(242, 234, 257, 349, 357)
annual_diagnostics <- bind_rows(
  tibble(check = "Total ultimate incurred loss", expected = "Prior run: 890541245",
         actual = sprintf("%.0f", sum(ultimate_claims$ultimate_incurred_loss))),
  tibble(check = "Average ultimate severity", expected = "Prior run: 16756.19",
         actual = sprintf("%.2f", mean(ultimate_claims$ultimate_incurred_loss))),
  tibble(check = "Median ultimate severity", expected = "Prior run: 6216.89",
         actual = sprintf("%.2f", median(ultimate_claims$ultimate_incurred_loss))),
  tibble(check = "Large claims", expected = "Prior run: 1439",
         actual = sprintf("%.0f", sum(ultimate_claims$large_loss_ind))),
  tibble(check = "Supplemental seeded tail cases", expected = "Prior run: 0",
         actual = sprintf("%.0f", sum(ultimate_claims$seeded_tail_ind))),
  tibble(check = "Calibrated severity scale", expected = "Prior run: 0.97",
         actual = sprintf("%.4f", severity_scale)),
  tibble(check = "Pilot limited mean severity", expected = sprintf("%.2f", TARGET_YEAR1_SEVERITY),
         actual = sprintf("%.2f", pilot_calibrated_mean)),
  tibble(check = paste("Ultimate losses, Year", annual$policy_year),
         expected = paste("Prior run:", sprintf("%.0f", prior_losses[annual$policy_year])),
         actual = sprintf("%.0f", annual$total_ultimate_loss)),
  tibble(check = paste("Mean severity, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.2f", annual$average_severity)),
  tibble(check = paste("Median severity, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.2f", annual$median_severity)),
  tibble(check = paste("Large claims, Year", annual$policy_year),
         expected = paste("Prior run:", prior_large_claims[annual$policy_year]),
         actual = sprintf("%.0f", annual$large_claims)),
  tibble(check = paste("Large loss share, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.2f%%", 100 * annual$large_loss_share)),
  tibble(check = paste("Provisional pure premium, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.2f", annual$provisional_pure_premium))
)

# Document the actual heavy-tail behavior and limits without exporting extra tables.
for (field in c("p90", "p95", "p99", "max_severity")) {
  annual_diagnostics <- bind_rows(annual_diagnostics, tibble(
    check = paste(field, "Year", annual$policy_year), expected = "Descriptive",
    actual = sprintf("%.2f", annual[[field]])
  ))
}

type_diagnostics <- ultimate_claims |>
  group_by(claim_type) |>
  summarise(claims = n(), mean_severity = mean(ultimate_incurred_loss),
            median_severity = median(ultimate_incurred_loss), .groups = "drop")
prior_type_counts <- c(pd_only = 37235, ordinary_bi = 15383, severe_bi = 529)
annual_diagnostics <- bind_rows(annual_diagnostics,
  tibble(check = paste("Claims by type:", type_diagnostics$claim_type),
         expected = paste("Prior run:", prior_type_counts[type_diagnostics$claim_type]),
         actual = sprintf("%.0f", type_diagnostics$claims)),
  tibble(check = paste("Average severity by type:", type_diagnostics$claim_type), expected = "Descriptive",
         actual = sprintf("%.2f", type_diagnostics$mean_severity)),
  tibble(check = paste("Qualifying ordinary high-limit claims:", high_limit_packages),
         expected = paste("Prior run:", c(169, 21, 8)), actual = sprintf("%.0f", package_checks))
)
for (field in c("claims", "average_severity", "per_person_bi_hits", "per_accident_bi_hits",
                "pd_hits", "bi_exceeds_per_person", "large_claims", "excess_cases")) {
  annual_diagnostics <- bind_rows(annual_diagnostics, tibble(
    check = paste(field, " | ", severity_by_limit$liability_package), expected = "Descriptive",
    actual = if (field == "average_severity") sprintf("%.2f", severity_by_limit[[field]]) else
      sprintf("%.0f", severity_by_limit[[field]])
  ))
}

annual_diagnostics <- annual_diagnostics |>
  mutate(step = "12_simulate_claim_severity", status = "INFO",
         purpose = "Review loss trend, distribution, large claims and limit exhaustion against the original run") |>
  select(step, check, expected, actual, status, purpose)

excess_diagnostics <- ultimate_claims |>
  filter(excess_of_limit_ind) |>
  transmute(step = "12_simulate_claim_severity",
            check = paste("Excess case", claim_id, liability_package),
            expected = sprintf("Combined limit: %.0f", bi_limit_per_accident + pd_limit),
            actual = sprintf("%.2f", ultimate_incurred_loss), status = "INFO",
            purpose = sprintf("Designated extra-contractual payment of %.2f", excess_liability_loss))

# Retain first and final-year broad severity segment comparisons.
segment_diagnostics <- severity_segments |>
  filter(policy_year %in% c(min(annual$policy_year), max(annual$policy_year))) |>
  transmute(step = "12_simulate_claim_severity",
            check = paste("Year", policy_year, variable, segment, sep = " | "),
            expected = "Descriptive", actual = sprintf("%.2f", mean_severity),
            status = "INFO", purpose = paste("Mean severity;", claims, "claims"))

year1_mean <- annual$average_severity[annual$policy_year == 1L]
relative_deviation <- abs(year1_mean / TARGET_YEAR1_SEVERITY - 1)
review_check <- tibble(step = "12_simulate_claim_severity",
  check = "Year 1 realized severity deviation from target",
  expected = sprintf("At most %.1f%%", 100 * REALIZED_SEVERITY_TOLERANCE),
  actual = sprintf("%.2f%%", 100 * relative_deviation),
  status = if_else(relative_deviation <= REALIZED_SEVERITY_TOLERANCE, "PASS", "WARN"),
  purpose = "Review the calibration and tail only if the realized mean materially differs from the target")

checks <- bind_rows(checks, review_check, annual_diagnostics, excess_diagnostics, segment_diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "12_simulate_claim_severity"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "12_simulate_claim_severity.R", "FAIL", "Review validation.csv.")
  stop("Claim severity validation failed. Review ", validation_file)
}

# 12. Save private ultimate losses and the policy split-limit table.
saveRDS(policy_split_limits, file.path(output_dir, "policy_split_limits.rds"))
saveRDS(ultimate_claims, file.path(output_dir, "claims_ultimate.rds"))
record_step(run, "12_simulate_claim_severity.R", "PASS",
            if (any(checks$status == "WARN")) "Review warnings in validation.csv." else "")
message("Policy split limits and ultimate claims saved: ", output_dir)
message("Validation: ", validation_file)
