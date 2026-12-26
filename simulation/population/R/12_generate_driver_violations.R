# =============================================================================
# 12_generate_driver_violations.R
# Generate dated traffic violation histories for the entire driver population.
# No claim inputs are used. The accident portion of the driver history will be
# added later using the liability claim simulation and pre-period accident data.
# =============================================================================

library(dplyr)
library(tidyr)
library(here)

set.seed(1112)

# =============================================================================
# 1. Configuration
# =============================================================================

LOOKBACK_YEARS <- 3L
MIN_DRIVER_AGE <- 16L

# Synthetic annual violation frequencies, per licensed driver in Year 1.
# These are initial calibration choices, not estimates from real MVR data.
TARGET_MINOR_FREQUENCY <- 0.12
TARGET_MAJOR_FREQUENCY <- 0.008
VIOLATION_FRAILTY_SD <- 0.38

output_dir <- here("simulation", "population", "data", "output")
diagnostic_dir <- here("simulation", "population", "diagnostics", "tables")
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)

# =============================================================================
# 2. Load ALL drivers and policy terms
# =============================================================================

# This deliberately includes drivers without an insured vehicle or claim.
drivers <- readRDS(file.path(output_dir, "drivers.rds"))
policy_terms <- readRDS(file.path(output_dir, "policy_terms.rds")) |>
  select(policy_id, account_id, policy_year, calendar_year, effective_date)
accounts <- readRDS(file.path(output_dir, "accounts.rds")) |>
  select(account_id, entry_year)

stopifnot(!anyDuplicated(drivers[c("driver_id", "policy_id")]),
          !anyDuplicated(drivers[c("driver_id", "policy_year")]),
          !anyDuplicated(policy_terms$policy_id),
          !anyDuplicated(accounts$account_id),
          all(drivers$driver_age >= MIN_DRIVER_AGE),
          inherits(policy_terms$effective_date, "Date"),
          all(policy_terms$effective_date == as.Date(sprintf("%04d-01-01", policy_terms$calendar_year))))

driver_calendar <- drivers |>
  left_join(policy_terms, by = c("policy_id", "account_id", "policy_year"),
            relationship = "many-to-one")

stopifnot(nrow(driver_calendar) == nrow(drivers),
          !anyNA(driver_calendar[c("calendar_year", "effective_date")]))

FIRST_POLICY_CALENDAR_YEAR <- min(policy_terms$calendar_year)
LAST_POLICY_CALENDAR_YEAR <- max(policy_terms$calendar_year)
HISTORY_START_YEAR <- FIRST_POLICY_CALENDAR_YEAR - LOOKBACK_YEARS

# =============================================================================
# 3. Construct consistent personal driving histories and inception ages
# =============================================================================

# Existing driver ages progress by one each calendar year. Infer a synthetic
# birth-year index from the age at first observation (not a precise birthday).
# For drivers already on the roster when their household enters the market,
# infer a plausible prior licensing age conditional on being licensed at entry.
# If a person first appears after their household's entry, treat first roster
# appearance as the first licensed year, so we do not invent violations before
# a newly licensed teenage driver begins driving.
# The original licensing_draw is not retained in drivers.rds; this conditional
# draw uses the same age-dependent thresholds as the existing driver generator.

licensing_probability <- function(age) {
  case_when(
    age < 16 ~ 0.00,
    age == 16 ~ 0.25,
    age == 17 ~ 0.44,
    age == 18 ~ 0.60,
    age == 19 ~ 0.69,
    age == 20 ~ 0.75,
    age == 21 ~ 0.79,
    age == 22 ~ 0.81,
    age == 23 ~ 0.84,
    age == 24 ~ 0.87,
    age <= 74 ~ 0.92,
    age <= 79 ~ 0.91,
    age <= 84 ~ 0.88,
    TRUE ~ 0.71
  )
}

licensing_cutoffs <- c(0.25, 0.44, 0.60, 0.69, 0.75, 0.79, 0.81, 0.84, 0.87, 0.92)

driver_profiles <- driver_calendar |>
  arrange(driver_id, calendar_year) |>
  group_by(driver_id) |>
  summarise(
    account_id = first(account_id),
    first_policy_year = first(policy_year),
    first_calendar_year = first(calendar_year),
    last_calendar_year = last(calendar_year),
    first_driver_age = first(driver_age),
    driving_skill = first(driving_skill),
    risk_taking = first(risk_taking),
    attention_level = first(attention_level),
    night_driving_propensity = first(night_driving_propensity),
    .groups = "drop"
  ) |>
  left_join(accounts, by = "account_id", relationship = "many-to-one") |>
  mutate(
    birth_year = first_calendar_year - first_driver_age,
    inferred_licensing_draw = runif(n(), 0, licensing_probability(first_driver_age)),
    inferred_licensing_age = pmin(first_driver_age,
                                 MIN_DRIVER_AGE + findInterval(inferred_licensing_draw, licensing_cutoffs)),
    licensing_age = if_else(first_policy_year > entry_year, first_driver_age,
                            as.integer(inferred_licensing_age)),
    first_licensed_calendar_year = birth_year + licensing_age,
    # Persistent hidden propensity (positive multiplier, not a probability).
    # Shared across minor and major activity, creating additional heterogeneity.
    violation_propensity = rlnorm(n(), -VIOLATION_FRAILTY_SD^2 / 2, VIOLATION_FRAILTY_SD)
  ) |>
  select(-inferred_licensing_draw, -inferred_licensing_age)

stopifnot(!anyNA(driver_profiles),
          nrow(driver_profiles) == n_distinct(drivers$driver_id),
          all(driver_profiles$licensing_age >= MIN_DRIVER_AGE),
          all(driver_profiles$first_licensed_calendar_year <= driver_profiles$first_calendar_year),
          all(driver_profiles$first_policy_year >= driver_profiles$entry_year),
          all(driver_profiles$violation_propensity > 0))

# Check every observed renewal agrees with the synthetic birth-year index.
age_check <- driver_calendar |>
  select(driver_id, calendar_year, driver_age) |>
  left_join(select(driver_profiles, driver_id, birth_year), by = "driver_id",
            relationship = "many-to-one")
stopifnot(all(age_check$driver_age == age_check$calendar_year - age_check$birth_year))
rm(age_check)

# =============================================================================
# 4. Violation risk model
# =============================================================================

# The true claims model already uses latent driver skill, risk taking, attention,
# age and nighttime propensity. These same characteristics drive violation risk.
# Violations are therefore imperfect OBSERVABLE proxies of underlying risk,
# rather than directly causing claims or being generated from the claim outcome.
# Major violations are less common and more strongly related to risk taking.

annual_driver_risk <- function(profiles, year) {
  profiles |>
    filter(first_licensed_calendar_year <= year, last_calendar_year >= year) |>
    mutate(
      event_calendar_year = year,
      driver_age_at_event = year - birth_year,
      young_age_risk = exp(-((driver_age_at_event - 19) / 10)^2),
      older_age_risk = plogis((driver_age_at_event - 72) / 6),
      minor_score = 0.65 * young_age_risk - 0.25 * older_age_risk +
        1.65 * (risk_taking - 2 / 7) -
        0.85 * (attention_level - 5 / 7) -
        0.65 * (driving_skill - 5 / 7) +
        0.45 * (night_driving_propensity - 2 / 7) + log(violation_propensity),
      major_score = 0.95 * young_age_risk - 0.30 * older_age_risk +
        2.65 * (risk_taking - 2 / 7) -
        0.95 * (attention_level - 5 / 7) -
        0.70 * (driving_skill - 5 / 7) +
        0.95 * (night_driving_propensity - 2 / 7) +
        0.35 * (risk_taking > 0.50 & night_driving_propensity > 0.40) +
        1.15 * log(violation_propensity)
    )
}

# Calibrate annual rates for the actual Year 1 driver roster. The intercepts are
# kept fixed in other years; age/mix changes produce gradual overall changes.
reference <- annual_driver_risk(driver_profiles, FIRST_POLICY_CALENDAR_YEAR) |>
  semi_join(drivers |> filter(policy_year == min(drivers$policy_year)) |> distinct(driver_id),
            by = "driver_id")
stopifnot(nrow(reference) > 0L)
minor_baseline <- TARGET_MINOR_FREQUENCY / mean(exp(reference$minor_score))
major_baseline <- TARGET_MAJOR_FREQUENCY / mean(exp(reference$major_score))
rm(reference)

# =============================================================================
# 5. Generate dated traffic violation events (2019-2026 for the present market)
# =============================================================================

# Counts are Poisson conditional on the individual risk. The persistent and
# observable drivers of risk make the marginal population overdispersed and
# minor/major histories correlated. One driver can have multiple events.
# Assume the event is known immediately; this simulation does not model court
# disposition delays or duplicate citations. Dates are inclusive within the year.

calendar_years <- seq.int(HISTORY_START_YEAR, LAST_POLICY_CALENDAR_YEAR)
violation_history <- vector("list", length(calendar_years))
annual_summary <- vector("list", length(calendar_years))

expand_events <- function(data, count_column, event_type, year) {
  start_date <- as.Date(sprintf("%04d-01-01", year))
  end_date <- as.Date(sprintf("%04d-12-31", year))
  days <- as.integer(end_date - start_date) + 1L
  data |>
    transmute(driver_id, event_calendar_year, driver_age_at_event,
              event_count = .data[[count_column]]) |>
    filter(event_count > 0L) |>
    uncount(event_count) |>
    mutate(event_date = start_date + as.integer(floor(runif(n()) * days)),
           event_type = .env$event_type) |>
    select(driver_id, event_date, event_type, event_calendar_year, driver_age_at_event)
}

for (i in seq_along(calendar_years)) {
  year <- calendar_years[i]
  cat("\nGenerating traffic violations for calendar year", year, "...\n")

  annual <- annual_driver_risk(driver_profiles, year) |>
    mutate(
      expected_minor = minor_baseline * exp(minor_score),
      expected_major = major_baseline * exp(major_score),
      minor_count = as.integer(rpois(n(), expected_minor)),
      major_count = as.integer(rpois(n(), expected_major))
    )

  stopifnot(all(annual$driver_age_at_event >= MIN_DRIVER_AGE),
            all(annual$minor_count >= 0L), all(annual$major_count >= 0L))

  violation_history[[i]] <- bind_rows(
    expand_events(annual, "minor_count", "minor_violation", year),
    expand_events(annual, "major_count", "major_violation", year)
  )

  annual_summary[[i]] <- annual |>
    summarise(
      calendar_year = year,
      licensed_drivers = n(),
      minor_violations = sum(minor_count),
      major_violations = sum(major_count),
      actual_minor_frequency = mean(minor_count),
      expected_minor_frequency = mean(expected_minor),
      actual_major_frequency = mean(major_count),
      expected_major_frequency = mean(expected_major)
    )
  stopifnot(nrow(violation_history[[i]]) == sum(annual$minor_count + annual$major_count))
  rm(annual)
}

# Raw instructor-only event table: each actual violation appears ONCE here.
driver_violation_events <- bind_rows(violation_history) |>
  arrange(driver_id, event_date, event_type) |>
  mutate(event_id = sprintf("VE%08d", row_number()), .before = driver_id)

annual_violation_summary <- bind_rows(annual_summary)

stopifnot(!anyDuplicated(driver_violation_events$event_id),
          !anyNA(driver_violation_events),
          all(driver_violation_events$driver_age_at_event >= MIN_DRIVER_AGE),
          all(driver_violation_events$event_calendar_year %in% calendar_years),
          all(driver_violation_events$event_type %in% c("minor_violation", "major_violation")),
          nrow(driver_violation_events) == sum(annual_violation_summary$minor_violations +
                                               annual_violation_summary$major_violations))

# =============================================================================
# 6. Construct policy-term-level historical EVENT snapshots
# =============================================================================

# Each policy term receives one row per driver per historical event in its
# rolling three-year window. Repeated event IDs across successive policy terms
# are intentional: the same violation remains on the driving record until it
# ages out. A driver with no prior events has no history rows; use a left join
# and replace missing counts with zero when building the modeling dataset.
# Do not expose future event dates or instructor-only driver propensities.
# All effective dates are January 1, so an event in calendar year Y is eligible
# for exactly the policy calendar years Y+1, Y+2 and Y+3, if that driver appears
# in those policy terms. The explicit date validation below verifies this.

snapshot_keys <- driver_calendar |>
  transmute(driver_id, policy_id, account_id, policy_year, calendar_year,
            effective_date,
            lookback_start = as.Date(sprintf("%04d-01-01", calendar_year - LOOKBACK_YEARS)))

stopifnot(!anyDuplicated(snapshot_keys[c("driver_id", "calendar_year")]))

# Violation-only version for now. The later accident-history script will add
# at-fault accidents (with unique event IDs) using the same schema and windows.
# It should rebuild/append to this table from dated instructor-only events.

driver_accidents_violations_history <- driver_violation_events |>
  select(event_id, driver_id, event_type, event_date, event_calendar_year) |>
  uncount(LOOKBACK_YEARS, .id = "years_after_event") |>
  mutate(calendar_year = event_calendar_year + years_after_event) |>
  filter(calendar_year >= FIRST_POLICY_CALENDAR_YEAR,
         calendar_year <= LAST_POLICY_CALENDAR_YEAR) |>
  inner_join(snapshot_keys, by = c("driver_id", "calendar_year"), relationship = "many-to-one") |>
  select(policy_id, account_id, policy_year, driver_id,
         effective_date, event_id, event_type, event_date) |>
  arrange(policy_year, policy_id, driver_id, event_date, event_id)

# Verify the exact historical date window. Current-term and future violations
# must NEVER be present as historical information at policy inception.
window_start <- as.Date(sprintf("%04d-01-01",
                                as.integer(format(driver_accidents_violations_history$effective_date, "%Y")) - LOOKBACK_YEARS))

stopifnot(
  !anyNA(driver_accidents_violations_history),
  !anyDuplicated(driver_accidents_violations_history[c("driver_id", "policy_id", "event_id")]),
  all(driver_accidents_violations_history$event_date < driver_accidents_violations_history$effective_date),
  all(driver_accidents_violations_history$event_date >= window_start),
  all(driver_accidents_violations_history$event_id %in% driver_violation_events$event_id)
)

# =============================================================================
# 7. Derive rolling counts ONLY FOR VALIDATION (not as the stored history grain)
# =============================================================================

history_counts <- driver_accidents_violations_history |>
  group_by(driver_id, policy_id) |>
  summarise(
    minor_violations_3yr = sum(event_type == "minor_violation"),
    major_violations_3yr = sum(event_type == "major_violation"),
    .groups = "drop"
  )

validation_drivers <- driver_calendar |>
  select(driver_id, policy_id, policy_year, driver_age, risk_taking) |>
  left_join(history_counts, by = c("driver_id", "policy_id"), relationship = "one-to-one") |>
  mutate(
    minor_violations_3yr = coalesce(minor_violations_3yr, 0L),
    major_violations_3yr = coalesce(major_violations_3yr, 0L),
    age_band = case_when(driver_age < 21 ~ "16-20",
                         driver_age < 25 ~ "21-24",
                         driver_age < 40 ~ "25-39",
                         driver_age < 65 ~ "40-64", TRUE ~ "65+"),
    risk_taking_band = case_when(risk_taking < 0.20 ~ "low",
                                 risk_taking < 0.40 ~ "moderate", TRUE ~ "high")
  )

stopifnot(nrow(validation_drivers) == nrow(drivers),
          all(validation_drivers$minor_violations_3yr >= 0L),
          all(validation_drivers$major_violations_3yr >= 0L),
          sum(validation_drivers$minor_violations_3yr + validation_drivers$major_violations_3yr) ==
            nrow(driver_accidents_violations_history),
          all(validation_drivers$minor_violations_3yr[validation_drivers$driver_age == 16L] == 0L),
          all(validation_drivers$major_violations_3yr[validation_drivers$driver_age == 16L] == 0L))

# Independent check on a random subset: re-count directly from the raw dated
# events without using the calendar-year expansion in the history table.
check_snapshots <- snapshot_keys |>
  slice_sample(n = min(1000L, nrow(snapshot_keys)))
check_counts <- check_snapshots |>
  left_join(driver_violation_events |> select(driver_id, event_date, event_type),
            by = "driver_id", relationship = "many-to-many") |>
  group_by(driver_id, policy_id) |>
  summarise(
    actual_minor = sum(event_type == "minor_violation" & event_date >= lookback_start &
                         event_date < effective_date, na.rm = TRUE),
    actual_major = sum(event_type == "major_violation" & event_date >= lookback_start &
                         event_date < effective_date, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(validation_drivers |>
              select(driver_id, policy_id, minor_violations_3yr, major_violations_3yr),
            by = c("driver_id", "policy_id"), relationship = "one-to-one")
stopifnot(all(check_counts$actual_minor == check_counts$minor_violations_3yr),
          all(check_counts$actual_major == check_counts$major_violations_3yr))

# =============================================================================
# 8. Diagnostics and save
# =============================================================================

rolling_violation_summary <- validation_drivers |>
  group_by(policy_year) |>
  summarise(
    drivers = n(),
    history_rows = sum(minor_violations_3yr + major_violations_3yr),
    mean_minor_3yr = mean(minor_violations_3yr),
    mean_major_3yr = mean(major_violations_3yr),
    minor_1plus_pct = mean(minor_violations_3yr >= 1L),
    major_1plus_pct = mean(major_violations_3yr >= 1L),
    both_pct = mean(minor_violations_3yr >= 1L & major_violations_3yr >= 1L),
    max_minor_3yr = max(minor_violations_3yr),
    max_major_3yr = max(major_violations_3yr),
    .groups = "drop"
  )

violation_segment_summary <- bind_rows(lapply(c("age_band", "risk_taking_band"), function(variable) {
  validation_drivers |>
    filter(policy_year == min(drivers$policy_year)) |>
    group_by(segment = as.character(.data[[variable]])) |>
    summarise(drivers = n(), mean_minor_3yr = mean(minor_violations_3yr),
              mean_major_3yr = mean(major_violations_3yr),
              minor_1plus_pct = mean(minor_violations_3yr >= 1L),
              major_1plus_pct = mean(major_violations_3yr >= 1L), .groups = "drop") |>
    mutate(variable = .env$variable, .before = segment)
}))

cat("\n============================================================\n")
cat("DRIVER VIOLATION HISTORY VALIDATION\n")
cat("============================================================\n")
cat("Unique drivers included:", format(nrow(driver_profiles), big.mark = ","), "\n")
cat("Driver-policy terms preserved:", format(nrow(validation_drivers), big.mark = ","), "\n")
cat("History period:", HISTORY_START_YEAR, "through", LAST_POLICY_CALENDAR_YEAR, "\n")
cat("Unique minor violation events:", sum(driver_violation_events$event_type == "minor_violation"), "\n")
cat("Unique major violation events:", sum(driver_violation_events$event_type == "major_violation"), "\n")
cat("Historical snapshot rows:", format(nrow(driver_accidents_violations_history), big.mark = ","), "\n")
cat("Duplicate driver-policy-event keys: 0\n")
cat("Events at or after policy inception: 0\n")
cat("Events outside three-year lookback: 0\n")
cat("Future leakage check: PASSED\n\n")
print(annual_violation_summary, width = Inf)
cat("\nThree-year rolling histories by policy year:\n")
print(rolling_violation_summary, width = Inf)
cat("\nYear 1 violation histories by driver age and latent risk taking:\n")
print(violation_segment_summary, width = Inf)

# Preserve instructor-only profiles (not features) for the subsequent pre-period
# accident generation. The raw event table includes future and non-snapshot
# events; do not distribute it to students unfiltered. The history snapshot is
# the table used in the eventual student database, after accidents are added.
saveRDS(driver_profiles, file.path(output_dir, "driver_history_profiles.rds"))
saveRDS(driver_violation_events, file.path(output_dir, "driver_violation_events.rds"))
saveRDS(driver_accidents_violations_history,
        file.path(output_dir, "driver_accidents_violations_history.rds"))
readr::write_csv(annual_violation_summary, file.path(diagnostic_dir, "annual_violation_summary.csv"))
readr::write_csv(rolling_violation_summary, file.path(diagnostic_dir, "rolling_violation_summary.csv"))
readr::write_csv(violation_segment_summary, file.path(diagnostic_dir, "violation_segment_summary.csv"))

cat("\nSaved:\n", file.path(output_dir, "driver_history_profiles.rds"), "\n",
    file.path(output_dir, "driver_violation_events.rds"), "\n",
    file.path(output_dir, "driver_accidents_violations_history.rds"), "\n",
    file.path(diagnostic_dir, "annual_violation_summary.csv"), "\n",
    file.path(diagnostic_dir, "rolling_violation_summary.csv"), "\n",
    file.path(diagnostic_dir, "violation_segment_summary.csv"), "\n")
