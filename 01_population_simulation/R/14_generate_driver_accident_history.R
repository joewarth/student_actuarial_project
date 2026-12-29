# Instructor only: attribute liability claims to drivers and complete driving history.
# Existing claims, losses, policy terms and violation events remain unchanged.

library(dplyr)
library(tidyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["driver_accidents"]]
LOOKBACK_YEARS <- 3L
AVERAGE_DRIVER_WEIGHT <- 0.75
HIGHEST_RISK_DRIVER_WEIGHT <- 0.25
# Additional at-fault accidents with no simulated liability claim.
TARGET_NONCLAIM_ACCIDENT_FREQUENCY <- 0.005

intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")
accident_output <- file.path(intermediate_dir, "driver_accident_events.rds")
history_file <- file.path(intermediate_dir, "driver_accidents_violations_history.rds")
policy_key <- c("policy_id", "account_id", "policy_year")

# 1. Load existing driver profiles, violations and ultimate claims.
set.seed(seed)
# The population violation script generated these files for ALL drivers,
# including households without vehicles. Nothing is regenerated here.
drivers <- readRDS(file.path(intermediate_dir, "drivers.rds"))
profiles <- readRDS(file.path(intermediate_dir, "driver_history_profiles.rds"))
violation_events <- readRDS(file.path(intermediate_dir, "driver_violation_events.rds"))

policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds")) |>
  select(policy_id, account_id, policy_year, calendar_year, effective_date, expiration_date)

claims <- readRDS(file.path(intermediate_dir, "claims_ultimate.rds")) |>
  select(claim_id, vehicle_id, policy_id, account_id, policy_year,
         calendar_year, accident_date)


stopifnot(!anyDuplicated(drivers[c("driver_id", "policy_id")]),
          !anyDuplicated(drivers[c("driver_id", "policy_year")]),
          !anyDuplicated(profiles$driver_id),
          !anyDuplicated(claims$claim_id),
          !anyDuplicated(policy_terms$policy_id),
          !anyDuplicated(violation_events$event_id),
          setequal(drivers$driver_id, profiles$driver_id),
          all(violation_events$event_type %in% c("minor_violation", "major_violation")),
          inherits(claims$accident_date, "Date"),
          all(policy_terms$effective_date == as.Date(sprintf("%04d-01-01", policy_terms$calendar_year))))

FIRST_YEAR <- min(policy_terms$calendar_year)
LAST_YEAR <- max(policy_terms$calendar_year)
HISTORY_START_YEAR <- FIRST_YEAR - LOOKBACK_YEARS

driver_calendar <- drivers |>
  left_join(policy_terms, by = policy_key, relationship = "many-to-one")
stopifnot(nrow(driver_calendar) == nrow(drivers),
          !anyNA(driver_calendar[c("effective_date", "expiration_date", "calendar_year")]))

# 2. Driver accident propensity

# Use the SAME individual driver risk relationships as the frequency simulation.
# Age and latent behavior make a driver more or less likely to be responsible
# for a household's claim. Violation counts are not used to create accidents;
# both are imperfect signals of the existing latent driver characteristics.
# No permanent driver-vehicle assignments are created.

individual_driver_relativity <- function(age, risk_taking, driving_skill,
                                          attention_level, night_driving_propensity) {
  age_risk <- 0.85 * exp(-((age - 16) / 11)^2) +
    0.45 * plogis((age - 77) / 5)
  behavior_risk <- 1.20 * (risk_taking - 2 / 7) -
    1.05 * (driving_skill - 5 / 7) - 0.80 * (attention_level - 5 / 7) +
    0.60 * (night_driving_propensity - 2 / 7) +
    0.25 * (risk_taking > 0.50 & night_driving_propensity > 0.40)
  exp(age_risk + behavior_risk)
}

# Use only policies with claims to build the attribution pool, but preserve ALL
# drivers for the subsequent historical snapshot and external accident history.
driver_pool <- driver_calendar |>
  semi_join(claims |> distinct(policy_id), by = "policy_id") |>
  mutate(driver_relativity = individual_driver_relativity(
    driver_age, risk_taking, driving_skill, attention_level, night_driving_propensity
  )) |>
  group_by(policy_id, account_id, policy_year) |>
  mutate(
    driver_count = n(),
    maximum_driver_risk = max(driver_relativity),
    highest_risk_driver = driver_relativity == maximum_driver_risk,
    # Household frequency combines 75% average and 25% maximum risk. Allocate
    # that risk contribution among the eligible drivers (split exact ties).
    attribution_weight = AVERAGE_DRIVER_WEIGHT * driver_relativity / driver_count +
      HIGHEST_RISK_DRIVER_WEIGHT * maximum_driver_risk *
      highest_risk_driver / sum(highest_risk_driver),
    attribution_probability = attribution_weight / sum(attribution_weight)
  ) |>
  ungroup() |>
  select(all_of(policy_key), driver_id, driver_age, driver_count,
         attribution_probability, effective_date, expiration_date)

stopifnot(all(is.finite(driver_pool$attribution_probability)),
          all(driver_pool$attribution_probability > 0))

# 3. Attribute each actual simulated liability claim to one rostered driver

# For this project, each liability claim event represents one at-fault accident,
# regardless of its injury/property-damage components or payment amount.
# The choice is event-specific: the same vehicle can have a different driver
# on a subsequent claim. Multiple vehicles/claims on a policy remain distinct.

claim_candidates <- claims |>
  left_join(driver_pool, by = policy_key, relationship = "many-to-many") |>
  arrange(claim_id, driver_id)

stopifnot(!anyNA(claim_candidates[c("driver_id", "attribution_probability",
                                     "effective_date", "expiration_date")]),
          all(claim_candidates$accident_date >= claim_candidates$effective_date),
          all(claim_candidates$accident_date <= claim_candidates$expiration_date))

claim_assignments <- claim_candidates |>
  group_by(claim_id) |>
  mutate(random_draw = runif(1L),
         cumulative_probability = cumsum(attribution_probability),
         # Renormalize the cumulative endpoint to avoid a floating-point gap.
         cumulative_probability = cumulative_probability / last(cumulative_probability)) |>
  filter(cumulative_probability >= random_draw) |>
  slice_head(n = 1L) |>
  ungroup() |>
  arrange(policy_year, claim_id)

stopifnot(nrow(claim_assignments) == nrow(claims),
          !anyDuplicated(claim_assignments$claim_id),
          setequal(claim_assignments$claim_id, claims$claim_id),
          all(claim_assignments$driver_age >= 16L))

# Instructor event table: retain actual claim/vehicle/term link for auditing.
# The student-facing historical snapshot later contains only event type/date.
claim_accident_events <- claim_assignments |>
  transmute(
    event_id = paste0("AE", claim_id),
    driver_id,
    event_date = accident_date,
    event_type = "at_fault_accident",
    event_calendar_year = calendar_year,
    driver_age_at_event = driver_age,
    source = "simulated_liability_claim",
    claim_id, vehicle_id,
    event_policy_id = policy_id
  )

rm(claim_candidates, driver_pool)

# 4. Generate missing pre-entry historical accidents

# The actual simulated book starts in Year 1. An already-licensed driver may
# have been involved in accidents before entering this synthetic market, even
# if they enter in a later year. These external accident-history events have no
# simulated claim loss or vehicle assignment. They occur BEFORE the driver's
# first observed policy term, NEVER on top of the actual simulated claim dates
# while that driver is on the roster. New licensees cannot have prior history.
# Generate enough external activity to fill the first three-year lookback.

# Anchor the external per-driver frequency to Year 1's actual liability claim
# frequency per rostered driver, plus the separate nonclaim accident rate.
# Preserve the individual risk relativities.
# Including all rostered drivers in the denominator avoids inflating the rate
# for drivers without an insured car. This is a synthetic calibration choice.
reference <- driver_calendar |>
  filter(calendar_year == FIRST_YEAR) |>
  mutate(driver_relativity = individual_driver_relativity(
    driver_age, risk_taking, driving_skill, attention_level, night_driving_propensity
  ))
first_year_claim_count <- sum(claims$calendar_year == FIRST_YEAR)
external_target_frequency <- first_year_claim_count / nrow(reference) +
  TARGET_NONCLAIM_ACCIDENT_FREQUENCY
external_baseline <- external_target_frequency / mean(reference$driver_relativity)
nonclaim_baseline <- TARGET_NONCLAIM_ACCIDENT_FREQUENCY / mean(reference$driver_relativity)
stopifnot(is.finite(external_baseline), external_baseline > 0,
          is.finite(nonclaim_baseline), nonclaim_baseline >= 0)
rm(reference)

external_years <- seq.int(HISTORY_START_YEAR, LAST_YEAR - 1L)
external_history <- vector("list", length(external_years))
external_summary <- vector("list", length(external_years))

for (i in seq_along(external_years)) {
  year <- external_years[i]

  external <- profiles |>
    filter(year >= first_licensed_calendar_year,
           year < first_calendar_year,
           year >= first_calendar_year - LOOKBACK_YEARS) |>
    mutate(
      event_calendar_year = year,
      driver_age_at_event = year - birth_year,
      driver_relativity = individual_driver_relativity(
        driver_age_at_event, risk_taking, driving_skill, attention_level,
        night_driving_propensity
      ),
      expected_accidents = external_baseline * driver_relativity,
      accident_count = as.integer(rpois(n(), expected_accidents))
    )
  stopifnot(all(external$driver_age_at_event >= 16L))

  start_date <- as.Date(sprintf("%04d-01-01", year))
  days <- as.integer(as.Date(sprintf("%04d-12-31", year)) - start_date) + 1L

  external_history[[i]] <- external |>
    filter(accident_count > 0L) |>
    select(driver_id, event_calendar_year, driver_age_at_event, accident_count) |>
    uncount(accident_count) |>
    mutate(
      event_date = start_date + as.integer(floor(runif(n()) * days)),
      event_type = "at_fault_accident",
      source = "pre_entry_history",
      claim_id = NA_character_,
      vehicle_id = NA_character_,
      event_policy_id = NA_character_
    ) |>
    select(driver_id, event_date, event_type, event_calendar_year,
           driver_age_at_event, source, claim_id, vehicle_id, event_policy_id)

  external_summary[[i]] <- external |>
    summarise(calendar_year = year,
              eligible_external_driver_years = n(),
              accidents = sum(accident_count),
              mean_expected_frequency = mean(expected_accidents),
              mean_actual_frequency = mean(accident_count))
  stopifnot(nrow(external_history[[i]]) == sum(external$accident_count))
}

pre_entry_accident_events <- bind_rows(external_history) |>
  arrange(driver_id, event_date) |>
  mutate(event_id = sprintf("AH%08d", row_number()), .before = driver_id)

external_accident_summary <- bind_rows(external_summary)

# Explicitly confirm every external event predates first observation and does
# not precede the driver's inferred licensing year.
external_check <- pre_entry_accident_events |>
  left_join(profiles |>
              select(driver_id, first_calendar_year, first_licensed_calendar_year),
            by = "driver_id", relationship = "many-to-one")
# 5. Generate rare nonclaim accidents during observed driver-policy terms

# Examples include minor at-fault collisions settled privately or accidents
# involving a vehicle outside the modeled liability book. All rostered drivers
# are eligible, even when the household has no simulated vehicle or claim.
# These accidents affect driving history only, never the claim or loss tables.

nonclaim_counts_all <- driver_calendar |>
  select(driver_id, policy_id, policy_year, calendar_year, driver_age,
         effective_date, expiration_date, risk_taking, driving_skill,
         attention_level, night_driving_propensity) |>
  mutate(
    driver_relativity = individual_driver_relativity(
      driver_age, risk_taking, driving_skill, attention_level,
      night_driving_propensity
    ),
    expected_accidents = nonclaim_baseline * driver_relativity,
    accident_count = as.integer(rpois(n(), expected_accidents))
  )

nonclaim_accident_summary <- nonclaim_counts_all |>
  group_by(policy_year, calendar_year) |>
  summarise(
    driver_terms = n(),
    nonclaim_accidents = sum(accident_count),
    drivers_with_nonclaim_accidents = sum(accident_count > 0L),
    mean_expected_frequency = mean(expected_accidents),
    mean_actual_frequency = mean(accident_count),
    .groups = "drop"
  )

# Block all owned liability claim dates for each driver on their term.
# Additional events have distinct dates and cannot duplicate a known claim.
blocked_claim_dates <- claim_accident_events |>
  group_by(driver_id, policy_id = event_policy_id) |>
  summarise(blocked_dates = list(unique(event_date)), .groups = "drop")

nonclaim_counts <- nonclaim_counts_all |>
  filter(accident_count > 0L) |>
  left_join(blocked_claim_dates, by = c("driver_id", "policy_id"),
            relationship = "one-to-one")

nonclaim_counts$event_date <- lapply(seq_len(nrow(nonclaim_counts)), function(i) {
  available <- seq.Date(nonclaim_counts$effective_date[i],
                        nonclaim_counts$expiration_date[i], by = "day")
  available <- available[!available %in% nonclaim_counts$blocked_dates[[i]]]
  n_events <- nonclaim_counts$accident_count[i]
  stopifnot(length(available) >= n_events)
  # sample.int avoids sample()'s length-one numeric/Date ambiguity.
  available[sample.int(length(available), n_events, replace = FALSE)]
})

nonclaim_accident_events <- nonclaim_counts |>
  select(driver_id, policy_id, calendar_year, driver_age, event_date,
         effective_date, expiration_date) |>
  unnest(event_date, ptype = list(event_date = as.Date(character()))) |>
  arrange(driver_id, event_date) |>
  mutate(event_id = sprintf("AN%08d", row_number()))

stopifnot(
  nrow(nonclaim_accident_events) == sum(nonclaim_counts_all$accident_count),
  all(nonclaim_accident_events$event_date >= nonclaim_accident_events$effective_date),
  all(nonclaim_accident_events$event_date <= nonclaim_accident_events$expiration_date),
  !anyDuplicated(nonclaim_accident_events[c("driver_id", "event_date")]),
  nrow(inner_join(
    nonclaim_accident_events |> select(driver_id, event_date),
    claim_accident_events |> distinct(driver_id, event_date),
    by = c("driver_id", "event_date")
  )) == 0L
)

nonclaim_accident_events <- nonclaim_accident_events |>
  transmute(
    event_id, driver_id, event_date,
    event_type = "at_fault_accident",
    event_calendar_year = calendar_year,
    driver_age_at_event = driver_age,
    source = "nonclaim_accident",
    claim_id = NA_character_,
    vehicle_id = NA_character_,
    event_policy_id = policy_id
  )

rm(nonclaim_counts_all, nonclaim_counts, blocked_claim_dates)

driver_accident_events <- bind_rows(claim_accident_events,
                                    pre_entry_accident_events,
                                    nonclaim_accident_events) |>
  arrange(driver_id, event_date, event_id) |>
  # Use a common accident ID format: students cannot infer source or claim ID
  # directly from the historical event ID.
  mutate(event_id = sprintf("A%09d", row_number()))

stopifnot(!anyDuplicated(driver_accident_events$event_id),
          !anyNA(driver_accident_events[c("driver_id", "event_date", "event_type", "source")]),
          nrow(driver_accident_events) == nrow(claims) + nrow(pre_entry_accident_events) +
            nrow(nonclaim_accident_events),
          all(is.na(driver_accident_events$claim_id[
            driver_accident_events$source != "simulated_liability_claim"
          ])),
          sum(!is.na(driver_accident_events$claim_id)) == nrow(claims),
          all(driver_accident_events$driver_age_at_event >= 16L))

# 6. Rebuild the combined driver-policy-term event-history table

# Assume accident occurrence is immediately known on the synthetic driving
# record (separate from the insurer's claim reporting/reserving process).
# Use identical three-year rolling event windows for accidents and violations.
# Since terms begin Jan 1, event year Y can appear in renewal snapshots for
# years Y+1, Y+2, Y+3. NEVER include current-term or future events.
# The raw event tables remain instructor-only. The combined snapshot contains
# no claim ID, severity, hidden risk propensities, or accident-source flag.

all_driver_events <- bind_rows(
  violation_events |> select(event_id, driver_id, event_type, event_date, event_calendar_year),
  driver_accident_events |> select(event_id, driver_id, event_type, event_date, event_calendar_year)
)
stopifnot(!anyDuplicated(all_driver_events$event_id), !anyNA(all_driver_events))

snapshot_keys <- driver_calendar |>
  select(driver_id, policy_id, account_id, policy_year, calendar_year, effective_date)
stopifnot(!anyDuplicated(snapshot_keys[c("driver_id", "calendar_year")]))

driver_accidents_violations_history <- all_driver_events |>
  uncount(LOOKBACK_YEARS, .id = "years_after_event") |>
  mutate(calendar_year = event_calendar_year + years_after_event) |>
  filter(calendar_year >= FIRST_YEAR, calendar_year <= LAST_YEAR) |>
  inner_join(snapshot_keys, by = c("driver_id", "calendar_year"), relationship = "many-to-one") |>
  select(policy_id, account_id, policy_year, driver_id,
         effective_date, event_id, event_type, event_date) |>
  arrange(policy_year, policy_id, driver_id, event_date, event_id)

window_start <- as.Date(sprintf("%04d-01-01",
                                as.integer(format(driver_accidents_violations_history$effective_date, "%Y")) - LOOKBACK_YEARS))
stopifnot(
  !anyNA(driver_accidents_violations_history),
  !anyDuplicated(driver_accidents_violations_history[c("driver_id", "policy_id", "event_id")]),
  all(driver_accidents_violations_history$event_date < driver_accidents_violations_history$effective_date),
  all(driver_accidents_violations_history$event_date >= window_start),
  all(driver_accidents_violations_history$event_type %in%
        c("minor_violation", "major_violation", "at_fault_accident"))
)

# Confirm the new history table retains exactly the violation rows generated by
# the population script, including on reruns after accidents have been added.
old_violations <- readRDS(history_file) |>
  filter(event_type %in% c("minor_violation", "major_violation"))
new_violations <- driver_accidents_violations_history |>
  filter(event_type %in% c("minor_violation", "major_violation"))
violation_snapshot_difference <- nrow(dplyr::setdiff(old_violations, new_violations)) +
  nrow(dplyr::setdiff(new_violations, old_violations)) +
  abs(nrow(old_violations) - nrow(new_violations))
rm(old_violations, new_violations)

# 7. Summarize rolling counts without changing the stored event grain.

history_counts <- driver_accidents_violations_history |>
  group_by(driver_id, policy_id) |>
  summarise(
    at_fault_accidents_3yr = sum(event_type == "at_fault_accident"),
    minor_violations_3yr = sum(event_type == "minor_violation"),
    major_violations_3yr = sum(event_type == "major_violation"),
    .groups = "drop"
  )

validation_drivers <- driver_calendar |>
  select(driver_id, policy_id, policy_year, driver_age, risk_taking) |>
  left_join(history_counts, by = c("driver_id", "policy_id"), relationship = "one-to-one") |>
  mutate(
    across(c(at_fault_accidents_3yr, minor_violations_3yr, major_violations_3yr),
           ~coalesce(.x, 0L)),
    age_band = case_when(driver_age < 21 ~ "16-20", driver_age < 25 ~ "21-24",
                         driver_age < 40 ~ "25-39", driver_age < 65 ~ "40-64", TRUE ~ "65+"),
    risk_taking_band = case_when(risk_taking < 0.20 ~ "low",
                                 risk_taking < 0.40 ~ "moderate", TRUE ~ "high")
  )

stopifnot(nrow(validation_drivers) == nrow(drivers),
          all(validation_drivers$at_fault_accidents_3yr >= 0L),
          all(validation_drivers$at_fault_accidents_3yr[validation_drivers$driver_age == 16L] == 0L),
          sum(validation_drivers$at_fault_accidents_3yr + validation_drivers$minor_violations_3yr +
                validation_drivers$major_violations_3yr) == nrow(driver_accidents_violations_history))

# Independent random reconciliation against original dated accident events.
check_snapshots <- snapshot_keys |>
  slice_sample(n = min(1000L, nrow(snapshot_keys))) |>
  mutate(lookback_start = as.Date(sprintf("%04d-01-01", calendar_year - LOOKBACK_YEARS)))
check_counts <- check_snapshots |>
  left_join(driver_accident_events |> select(driver_id, event_date),
            by = "driver_id", relationship = "many-to-many") |>
  group_by(driver_id, policy_id) |>
  summarise(actual_accidents = sum(event_date >= lookback_start & event_date < effective_date,
                                  na.rm = TRUE), .groups = "drop") |>
  left_join(validation_drivers |> select(driver_id, policy_id, at_fault_accidents_3yr),
            by = c("driver_id", "policy_id"), relationship = "one-to-one")

claim_assignment_summary <- claim_assignments |>
  group_by(policy_year) |>
  summarise(claims_assigned = n(),
            distinct_drivers_with_claims = n_distinct(driver_id),
            claims_on_multi_driver_policies = sum(driver_count > 1L),
            mean_attributed_driver_age = mean(driver_age), .groups = "drop")

rolling_driver_history_summary <- validation_drivers |>
  group_by(policy_year) |>
  summarise(
    drivers = n(),
    accident_history_rows = sum(at_fault_accidents_3yr),
    minor_history_rows = sum(minor_violations_3yr),
    major_history_rows = sum(major_violations_3yr),
    mean_accidents_3yr = mean(at_fault_accidents_3yr),
    accident_1plus_pct = mean(at_fault_accidents_3yr >= 1L),
    accident_2plus_pct = mean(at_fault_accidents_3yr >= 2L),
    max_accidents_3yr = max(at_fault_accidents_3yr),
    minor_1plus_pct = mean(minor_violations_3yr >= 1L),
    major_1plus_pct = mean(major_violations_3yr >= 1L),
    .groups = "drop"
  )

accident_history_segments <- bind_rows(lapply(c("age_band", "risk_taking_band"), function(variable) {
  validation_drivers |>
    group_by(policy_year, segment = as.character(.data[[variable]])) |>
    summarise(drivers = n(), mean_accidents_3yr = mean(at_fault_accidents_3yr),
              accident_1plus_pct = mean(at_fault_accidents_3yr >= 1L),
              .groups = "drop") |>
    mutate(variable = .env$variable, .before = segment)
}))

# 8. Validate the event and snapshot tables; retain annual comparisons.
history <- driver_accidents_violations_history
claim_driver_check <- claim_assignments |>
  anti_join(drivers, by = c(policy_key, "driver_id"))
nonclaim_check <- nonclaim_accident_events |>
  left_join(select(driver_calendar, driver_id, policy_id, effective_date, expiration_date),
            by = c("driver_id", "event_policy_id" = "policy_id"),
            relationship = "many-to-one")
snapshot_columns <- c("policy_id", "account_id", "policy_year", "driver_id",
                      "effective_date", "event_id", "event_type", "event_date")
expected_counts <- c(nrow(claims), sum(external_accident_summary$accidents),
                     sum(nonclaim_accident_summary$nonclaim_accidents),
                     nrow(claims) + nrow(pre_entry_accident_events) + nrow(nonclaim_accident_events),
                     nrow(drivers), nrow(history), rep(0, 18))
actual_counts <- c(
  nrow(claim_assignments), nrow(pre_entry_accident_events), nrow(nonclaim_accident_events),
  nrow(driver_accident_events), nrow(validation_drivers),
  sum(validation_drivers$at_fault_accidents_3yr + validation_drivers$minor_violations_3yr +
        validation_drivers$major_violations_3yr),
  sum(duplicated(claim_assignments$claim_id)),
  length(setdiff(claims$claim_id, claim_assignments$claim_id)) +
    length(setdiff(claim_assignments$claim_id, claims$claim_id)),
  nrow(claim_driver_check),
  sum(duplicated(all_driver_events$event_id)),
  sum(!complete.cases(all_driver_events)),
  sum(!is.na(driver_accident_events$claim_id[driver_accident_events$source != "simulated_liability_claim"])),
  sum(driver_accident_events$driver_age_at_event < 16L),
  sum(is.na(external_check$first_calendar_year) | is.na(external_check$first_licensed_calendar_year) |
        external_check$event_calendar_year >= external_check$first_calendar_year |
        external_check$event_calendar_year < external_check$first_licensed_calendar_year),
  sum(is.na(nonclaim_check$effective_date) | is.na(nonclaim_check$expiration_date) |
        nonclaim_check$event_date < nonclaim_check$effective_date |
        nonclaim_check$event_date > nonclaim_check$expiration_date),
  nrow(inner_join(select(nonclaim_accident_events, driver_id, event_date),
                  distinct(claim_accident_events, driver_id, event_date),
                  by = c("driver_id", "event_date"))),
  sum(duplicated(nonclaim_accident_events[c("driver_id", "event_date")])),
  sum(duplicated(history[c("driver_id", "policy_id", "event_id")])),
  sum(!complete.cases(history)),
  sum(history$event_date >= history$effective_date),
  sum(history$event_date < window_start),
  as.integer(!identical(names(history), snapshot_columns)),
  violation_snapshot_difference,
  sum(validation_drivers$at_fault_accidents_3yr[validation_drivers$driver_age == 16L] != 0L)
)
checks <- tibble(
  step = "14_generate_driver_accident_history",
  check = c("Claims assigned", "Pre-entry accidents reconcile", "Nonclaim accidents reconcile",
            "Unique accident event count", "Driver terms preserved", "Rolling history counts reconcile",
            "Duplicate claim assignments", "Claim ID reconciliation differences", "Ineligible assigned drivers",
            "Duplicate raw event IDs", "Missing raw event attributes", "External or nonclaim events linked to a claim",
            "Accidents below minimum driving age", "Pre-entry accidents outside eligible years",
            "Nonclaim accidents outside observed term", "Nonclaim events on known driver-claim dates",
            "Duplicate nonclaim driver-date keys", "Duplicate driver-policy-event keys", "Missing history attributes", "Events on or after inception",
            "Events outside three-year lookback", "Unexpected history columns",
            "Changes to prior violation snapshots", "Age 16 drivers with prior accidents"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL", missing = "FAIL"),
  purpose = c("Every liability claim is assigned once", "Raw external history matches sampled event counts",
              "Raw nonclaim events match sampled counts", "All three accident sources reconcile",
              "All eligible driver terms are retained, including terms without events",
              "History row totals reconcile to derived driver-term counts",
              "No claim is attributed twice", "Every original claim is retained",
              "Assigned drivers are rostered on the accident policy term",
              "Event identifiers are unique across both raw sources", "Complete event keys, types and dates",
              "Additional accidents create no insured claim", "No accidents before minimum driving age",
              "External events precede market entry and follow initial licensing",
              "Nonclaim events occur within an eligible driver term",
              "Separate nonclaim activity cannot duplicate known claim dates",
              "Each additional nonclaim event has its own date",
              "Events appear at most once per driver-policy snapshot", "Complete student history fields",
              "Prevent future information leakage", "Enforce the three-year lookback",
              "No latent features or claim links in the history table", "Retain the original violation snapshots",
              "Newly eligible drivers have no prior at-fault accidents")
)
checks <- bind_rows(checks, tibble(
  step = "14_generate_driver_accident_history",
  check = "Independent accident history recount differences", expected = "0",
  actual = as.character(sum(check_counts$actual_accidents != check_counts$at_fault_accidents_3yr)),
  status = if_else(all(check_counts$actual_accidents == check_counts$at_fault_accidents_3yr), "PASS", "FAIL"),
  purpose = "Independently verify dated event counts on 1,000 sampled driver-policy terms"
))

annual <- rolling_driver_history_summary
prior_accident_rows <- c(33728, 34320, 35355, 36025, 36884)
prior_minor_rows <- c(119722, 121267, 122112, 122688, 122754)
prior_major_rows <- c(7752, 7870, 7857, 8030, 8110)
prior_external <- c(11102, 11144, 11590, 102, 106, 73, 32)
prior_nonclaim <- c(1741, 1768, 1704, 1755, 1638)
diagnostics <- bind_rows(
  tibble(check = c("Liability claim accident events", "External pre-entry accidents",
                   "Additional nonclaim accidents", "Unique accident events",
                   "Unique violation events", "Combined historical snapshot rows"),
         expected = paste("Prior run:", c(53147, 34149, 8606, 95902, 349730, 824474)),
         actual = sprintf("%.0f", c(nrow(claim_accident_events), nrow(pre_entry_accident_events),
                    nrow(nonclaim_accident_events), nrow(driver_accident_events),
                    nrow(violation_events), nrow(history)))),
  tibble(check = paste("External accidents,", external_accident_summary$calendar_year),
         expected = paste("Prior run:", prior_external[match(external_accident_summary$calendar_year, 2019:2025)]),
         actual = sprintf("%.0f", external_accident_summary$accidents)),
  tibble(check = paste("External annual frequency,", external_accident_summary$calendar_year),
         expected = sprintf("%.5f", external_accident_summary$mean_expected_frequency),
         actual = sprintf("%.5f", external_accident_summary$mean_actual_frequency)),
  tibble(check = paste("Nonclaim accidents, Year", nonclaim_accident_summary$policy_year),
         expected = paste("Prior run:", prior_nonclaim[nonclaim_accident_summary$policy_year]),
         actual = sprintf("%.0f", nonclaim_accident_summary$nonclaim_accidents)),
  tibble(check = paste("Nonclaim annual frequency, Year", nonclaim_accident_summary$policy_year),
         expected = sprintf("%.5f", nonclaim_accident_summary$mean_expected_frequency),
         actual = sprintf("%.5f", nonclaim_accident_summary$mean_actual_frequency)),
  tibble(check = paste("Distinct drivers with attributed claims, Year", claim_assignment_summary$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", claim_assignment_summary$distinct_drivers_with_claims)),
  tibble(check = paste("Claims on multi-driver policies, Year", claim_assignment_summary$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", claim_assignment_summary$claims_on_multi_driver_policies)),
  tibble(check = paste("Mean attributed driver age, Year", claim_assignment_summary$policy_year),
         expected = "Descriptive", actual = sprintf("%.1f", claim_assignment_summary$mean_attributed_driver_age)),
  tibble(check = paste("Accident history rows, Year", annual$policy_year),
         expected = paste("Prior run:", prior_accident_rows[annual$policy_year]),
         actual = sprintf("%.0f", annual$accident_history_rows)),
  tibble(check = paste("Minor history rows, Year", annual$policy_year),
         expected = paste("Prior run:", prior_minor_rows[annual$policy_year]),
         actual = sprintf("%.0f", annual$minor_history_rows)),
  tibble(check = paste("Major history rows, Year", annual$policy_year),
         expected = paste("Prior run:", prior_major_rows[annual$policy_year]),
         actual = sprintf("%.0f", annual$major_history_rows)),
  tibble(check = paste("Mean prior accidents, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.4f", annual$mean_accidents_3yr)),
  tibble(check = paste("Drivers with at least one prior accident, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.2f%%", 100 * annual$accident_1plus_pct)),
  tibble(check = paste("Drivers with at least two prior accidents, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.2f%%", 100 * annual$accident_2plus_pct)),
  tibble(check = paste("Maximum prior accidents, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", annual$max_accidents_3yr)),
  accident_history_segments |>
    filter(policy_year == max(policy_terms$policy_year)) |>
    transmute(check = paste("Final year mean prior accidents:", variable, segment),
              expected = "Descriptive", actual = sprintf("%.4f", mean_accidents_3yr))
) |>
  mutate(step = "14_generate_driver_accident_history", status = "INFO",
         purpose = "Compare history frequencies and counts with the original simulation; review age and risk variation") |>
  select(step, check, expected, actual, status, purpose)

checks <- bind_rows(checks, diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "14_generate_driver_accident_history"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "14_generate_driver_accident_history.R", "FAIL", "Review validation.csv.")
  stop("Driver accident history validation failed. Review ", validation_file)
}

# 9. Save the raw private events and replace the violation-only snapshot.
saveRDS(driver_accident_events, accident_output)
saveRDS(driver_accidents_violations_history, history_file)
record_step(run, "14_generate_driver_accident_history.R", "PASS")
message("Driver accident events saved: ", accident_output)
message("Combined driver history saved: ", history_file)
message("Validation: ", validation_file)
