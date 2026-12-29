# Generate dated traffic violations, independent of liability claims.
# Policy-term snapshots contain only events known before policy inception.

library(dplyr)
library(tidyr)
library(readr)

source("workflow.R")
source("01_population_simulation/R/driver_licensing.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["driver_violations"]]
minimum_driver_age <- min(licensing_schedule$minimum_age)
licensing_cutoffs <- licensing_schedule$probability[licensing_schedule$minimum_age <= 25L]
lookback_years <- 3L
target_minor_frequency <- 0.12
target_major_frequency <- 0.008
violation_frailty_sd <- 0.38
young_risk_center <- 19
young_risk_width <- 10
older_risk_center <- 72
older_risk_width <- 6
low_trait_mean <- 2 / 7
high_trait_mean <- 5 / 7
high_risk_threshold <- 0.50
night_threshold <- 0.40
minor <- c(young = 0.65, older = 0.25, risk = 1.65, attention = 0.85,
           skill = 0.65, night = 0.45)
major <- c(young = 0.95, older = 0.30, risk = 2.65, attention = 0.95,
           skill = 0.70, night = 0.95, interaction = 0.35, frailty = 1.15)
validation_sample_size <- 1000L

intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")

# 1. Read the complete driver population, including drivers without vehicles.
drivers <- readRDS(file.path(intermediate_dir, "drivers.rds"))
policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds")) |>
  select(policy_id, account_id, policy_year, calendar_year, effective_date)
accounts <- readRDS(file.path(intermediate_dir, "accounts.rds")) |>
  select(account_id, entry_year)

driver_calendar <- drivers |>
  left_join(policy_terms, by = c("policy_id", "account_id", "policy_year"),
            relationship = "many-to-one")
stopifnot(nrow(driver_calendar) == nrow(drivers),
          !anyNA(driver_calendar[c("calendar_year", "effective_date")]),
          all(policy_terms$effective_date == as.Date(sprintf("%04d-01-01", policy_terms$calendar_year))))

first_calendar_year <- min(policy_terms$calendar_year)
last_calendar_year <- max(policy_terms$calendar_year)
calendar_years <- seq.int(first_calendar_year - lookback_years, last_calendar_year)

# 2. Infer licensing history and generate a persistent violation propensity.
# An existing driver's licensing draw is conditional on their age at first
# observation. Drivers joining the roster later are first licensed in that year.
set.seed(seed)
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
    inferred_licensing_age = pmin(first_driver_age, minimum_driver_age +
                                   findInterval(inferred_licensing_draw, licensing_cutoffs)),
    licensing_age = if_else(first_policy_year > entry_year, first_driver_age,
                            as.integer(inferred_licensing_age)),
    first_licensed_calendar_year = birth_year + licensing_age,
    violation_propensity = rlnorm(n(), -violation_frailty_sd^2 / 2, violation_frailty_sd)
  ) |>
  select(-inferred_licensing_draw, -inferred_licensing_age)

stopifnot(!anyNA(driver_profiles),
          all(driver_profiles$licensing_age >= minimum_driver_age),
          all(driver_profiles$first_licensed_calendar_year <= driver_profiles$first_calendar_year),
          all(driver_profiles$first_policy_year >= driver_profiles$entry_year),
          all(driver_profiles$violation_propensity > 0))

# 3. Calculate risk scores and calibrate Year 1 annual violation frequencies.
# Observable history is an imperfect proxy for the latent risk characteristics.
annual_driver_risk <- function(profiles, year) {
  profiles |>
    filter(first_licensed_calendar_year <= year, last_calendar_year >= year) |>
    mutate(
      event_calendar_year = year,
      driver_age_at_event = year - birth_year,
      young_age_risk = exp(-((driver_age_at_event - young_risk_center) / young_risk_width)^2),
      older_age_risk = plogis((driver_age_at_event - older_risk_center) / older_risk_width),
      minor_score = minor[["young"]] * young_age_risk - minor[["older"]] * older_age_risk +
        minor[["risk"]] * (risk_taking - low_trait_mean) -
        minor[["attention"]] * (attention_level - high_trait_mean) -
        minor[["skill"]] * (driving_skill - high_trait_mean) +
        minor[["night"]] * (night_driving_propensity - low_trait_mean) + log(violation_propensity),
      major_score = major[["young"]] * young_age_risk - major[["older"]] * older_age_risk +
        major[["risk"]] * (risk_taking - low_trait_mean) -
        major[["attention"]] * (attention_level - high_trait_mean) -
        major[["skill"]] * (driving_skill - high_trait_mean) +
        major[["night"]] * (night_driving_propensity - low_trait_mean) +
        major[["interaction"]] * (risk_taking > high_risk_threshold &
                                    night_driving_propensity > night_threshold) +
        major[["frailty"]] * log(violation_propensity)
    )
}

reference <- annual_driver_risk(driver_profiles, first_calendar_year) |>
  semi_join(drivers |> filter(policy_year == min(drivers$policy_year)) |> distinct(driver_id),
            by = "driver_id")
stopifnot(nrow(reference) > 0L)
minor_baseline <- target_minor_frequency / mean(exp(reference$minor_score))
major_baseline <- target_major_frequency / mean(exp(reference$major_score))

# 4. Simulate dated violation events from individual Poisson frequencies.
# Keep the original year order: minor counts, major counts, minor dates, major dates.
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

violation_history <- vector("list", length(calendar_years))
annual_summary <- vector("list", length(calendar_years))

for (i in seq_along(calendar_years)) {
  year <- calendar_years[i]
  annual <- annual_driver_risk(driver_profiles, year) |>
    mutate(
      expected_minor = minor_baseline * exp(minor_score),
      expected_major = major_baseline * exp(major_score),
      minor_count = as.integer(rpois(n(), expected_minor)),
      major_count = as.integer(rpois(n(), expected_major))
    )

  violation_history[[i]] <- bind_rows(
    expand_events(annual, "minor_count", "minor_violation", year),
    expand_events(annual, "major_count", "major_violation", year)
  )

  annual_summary[[i]] <- annual |>
    summarise(calendar_year = year, licensed_drivers = n(),
              minor_violations = sum(minor_count), major_violations = sum(major_count),
              actual_minor_frequency = mean(minor_count), expected_minor_frequency = mean(expected_minor),
              actual_major_frequency = mean(major_count), expected_major_frequency = mean(expected_major))
  stopifnot(nrow(violation_history[[i]]) == sum(annual$minor_count + annual$major_count))
}

driver_violation_events <- bind_rows(violation_history) |>
  arrange(driver_id, event_date, event_type) |>
  mutate(event_id = sprintf("VE%08d", row_number()), .before = driver_id)
annual_summary <- bind_rows(annual_summary)

# 5. Match each event to later policy terms within the three-year lookback.
# The same event may appear in successive policy snapshots until it ages out.
snapshot_keys <- driver_calendar |>
  transmute(driver_id, policy_id, account_id, policy_year, calendar_year,
            effective_date,
            lookback_start = as.Date(sprintf("%04d-01-01", calendar_year - lookback_years)))

driver_accidents_violations_history <- driver_violation_events |>
  select(event_id, driver_id, event_type, event_date, event_calendar_year) |>
  uncount(lookback_years, .id = "years_after_event") |>
  mutate(calendar_year = event_calendar_year + years_after_event) |>
  filter(calendar_year >= first_calendar_year, calendar_year <= last_calendar_year) |>
  inner_join(snapshot_keys, by = c("driver_id", "calendar_year"), relationship = "many-to-one") |>
  select(policy_id, account_id, policy_year, driver_id,
         effective_date, event_id, event_type, event_date) |>
  arrange(policy_year, policy_id, driver_id, event_date, event_id)

window_start <- as.Date(sprintf("%04d-01-01",
  as.integer(format(driver_accidents_violations_history$effective_date, "%Y")) - lookback_years))

history_counts <- driver_accidents_violations_history |>
  group_by(driver_id, policy_id) |>
  summarise(minor_violations_3yr = sum(event_type == "minor_violation"),
            major_violations_3yr = sum(event_type == "major_violation"), .groups = "drop")

validation_drivers <- driver_calendar |>
  select(driver_id, policy_id, policy_year, driver_age) |>
  left_join(history_counts, by = c("driver_id", "policy_id"), relationship = "one-to-one") |>
  mutate(minor_violations_3yr = coalesce(minor_violations_3yr, 0L),
         major_violations_3yr = coalesce(major_violations_3yr, 0L))

# 6. Validate dates and independently recalculate a sample of rolling histories.
age_check <- driver_calendar |>
  select(driver_id, calendar_year, driver_age) |>
  left_join(select(driver_profiles, driver_id, birth_year), by = "driver_id",
            relationship = "many-to-one")
bad_ages <- sum(is.na(age_check$birth_year) |
                 age_check$driver_age != age_check$calendar_year - age_check$birth_year)

check_snapshots <- slice_sample(snapshot_keys, n = min(validation_sample_size, nrow(snapshot_keys)))
check_counts <- check_snapshots |>
  left_join(select(driver_violation_events, driver_id, event_date, event_type),
            by = "driver_id", relationship = "many-to-many") |>
  group_by(driver_id, policy_id) |>
  summarise(
    actual_minor = sum(event_type == "minor_violation" & event_date >= lookback_start &
                         event_date < effective_date, na.rm = TRUE),
    actual_major = sum(event_type == "major_violation" & event_date >= lookback_start &
                         event_date < effective_date, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(select(validation_drivers, driver_id, policy_id, minor_violations_3yr, major_violations_3yr),
            by = c("driver_id", "policy_id"), relationship = "one-to-one")
bad_recounts <- sum(is.na(check_counts$minor_violations_3yr) |
                     is.na(check_counts$major_violations_3yr) |
                     check_counts$actual_minor != check_counts$minor_violations_3yr |
                     check_counts$actual_major != check_counts$major_violations_3yr)

events <- driver_violation_events
history <- driver_accidents_violations_history
expected_counts <- c(n_distinct(drivers$driver_id), nrow(drivers),
                     sum(annual_summary$minor_violations + annual_summary$major_violations),
                     nrow(history), rep(0, 10))
actual_counts <- c(
  nrow(driver_profiles), nrow(validation_drivers), nrow(events),
  sum(validation_drivers$minor_violations_3yr + validation_drivers$major_violations_3yr),
  bad_ages, sum(duplicated(events$event_id)), sum(is.na(events)),
  sum(events$driver_age_at_event < minimum_driver_age |
        !events$event_calendar_year %in% calendar_years |
        !events$event_type %in% c("minor_violation", "major_violation")),
  sum(duplicated(history[c("driver_id", "policy_id", "event_id")])), sum(is.na(history)),
  sum(history$event_date >= history$effective_date),
  sum(history$event_date < window_start),
  sum(!history$event_id %in% events$event_id),
  sum(validation_drivers$driver_age == minimum_driver_age &
        (validation_drivers$minor_violations_3yr + validation_drivers$major_violations_3yr) > 0)
)

checks <- tibble(
  step = "07_generate_driver_violations",
  check = c("Persistent driver profiles", "Driver-policy terms represented",
            "Raw events reconcile to simulated counts", "Rolling count totals reconcile",
            "Driver ages inconsistent with birth year", "Duplicate raw event IDs",
            "Missing raw event attributes", "Invalid event ages, years or types",
            "Duplicate driver-policy-event keys", "Missing snapshot attributes",
            "Events at or after policy inception", "Events outside lookback period",
            "Snapshot events missing from raw events", "Age 16 drivers with prior violations"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("A profile for every driver", "All drivers included, including those with zero events",
              "Count and event expansion reconcile", "Counts and dated history reconcile",
              "Consistent age progression", "One ID per actual violation",
              "Complete event fields", "Events occur within valid age and calendar bounds",
              "Each event appears once per driver-policy-term", "Complete snapshot fields",
              "No current or future information", "Only the prior three years",
              "All historical events originate in the event table", "No violations before licensing")
) |>
  bind_rows(tibble(step = "07_generate_driver_violations", check = "Independent history recount differences",
                   expected = "0", actual = sprintf("%.0f", bad_recounts),
                   status = if_else(bad_recounts == 0, "PASS", "FAIL"),
                   purpose = "Direct date-window recount for a random sample of 1,000 driver terms"))

# Store the frequency and portfolio diagnostics in the same validation table.
annual_checks <- bind_rows(
  annual_summary |>
    transmute(check = paste("Minor annual frequency,", calendar_year),
              expected = sprintf("%.4f", expected_minor_frequency),
              actual = sprintf("%.4f", actual_minor_frequency)),
  annual_summary |>
    transmute(check = paste("Major annual frequency,", calendar_year),
              expected = sprintf("%.4f", expected_major_frequency),
              actual = sprintf("%.4f", actual_major_frequency))
) |>
  mutate(step = "07_generate_driver_violations", status = "INFO",
         purpose = "Review realized frequency relative to the simulated expected rate") |>
  select(step, check, expected, actual, status, purpose)

rolling <- validation_drivers |>
  group_by(policy_year) |>
  summarise(minor_rows = sum(minor_violations_3yr), major_rows = sum(major_violations_3yr),
            minor_1plus = mean(minor_violations_3yr > 0),
            major_1plus = mean(major_violations_3yr > 0), .groups = "drop")

prior_minor_rows <- c(119722, 121267, 122112, 122688, 122754)
prior_major_rows <- c(7752, 7870, 7857, 8030, 8110)
# The prior-year figures below are descriptive comparisons, not hard thresholds.
diagnostics <- bind_rows(
  tibble(check = c("Unique violation events", "Violation-only historical snapshot rows"),
         expected = c("Prior run: 349730", "Prior run: 648162"),
         actual = sprintf("%.0f", c(nrow(events), nrow(history)))),
  rolling |> transmute(check = paste("Minor history rows, Year", policy_year),
                        expected = paste("Prior run:", prior_minor_rows[policy_year]),
                        actual = sprintf("%.0f", minor_rows)),
  rolling |> transmute(check = paste("Major history rows, Year", policy_year),
                        expected = paste("Prior run:", prior_major_rows[policy_year]),
                        actual = sprintf("%.0f", major_rows)),
  rolling |> transmute(check = paste("Drivers with minor history, Year", policy_year),
                        expected = "Descriptive", actual = sprintf("%.2f%%", 100 * minor_1plus)),
  rolling |> transmute(check = paste("Drivers with major history, Year", policy_year),
                        expected = "Descriptive", actual = sprintf("%.2f%%", 100 * major_1plus))
) |>
  mutate(step = "07_generate_driver_violations", status = "INFO",
         purpose = "Review prevalence of observable driver violations") |>
  select(step, check, expected, actual, status, purpose)

checks <- bind_rows(checks, annual_checks, diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "07_generate_driver_violations"), checks),
            validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "07_generate_driver_violations.R", "FAIL", "Review validation.csv.")
  stop("Driver violation validation failed. Review ", validation_file)
}

# 7. Save the profiles and dated history for subsequent accident generation.
saveRDS(driver_profiles, file.path(intermediate_dir, "driver_history_profiles.rds"))
saveRDS(driver_violation_events, file.path(intermediate_dir, "driver_violation_events.rds"))
saveRDS(driver_accidents_violations_history,
        file.path(intermediate_dir, "driver_accidents_violations_history.rds"))
record_step(run, "07_generate_driver_violations.R", "PASS")
message("Driver violation records and snapshots saved: ", intermediate_dir)
message("Validation: ", validation_file)
