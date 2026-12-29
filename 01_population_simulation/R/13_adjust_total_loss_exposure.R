# Instructor only: shorten coverage for a few simulated vehicle total losses.
# Preserve all existing claims, liability dollars and vehicle-policy terms.

library(dplyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["total_loss"]]
max_total_losses_per_year <- 10L
min_ground_up_liability <- 25000
min_ground_up_pd <- 5000
min_pd_to_vehicle_value <- 0.30
combined_pd_bi_weight <- 3.0
ground_up_weight_reference <- 50000
ground_up_weight_cap <- 4
damage_to_value_weight_cap <- 3

intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")
vehicle_output <- file.path(intermediate_dir, "vehicles_with_exposure.rds")
total_loss_output <- file.path(intermediate_dir, "total_loss_events.rds")
vehicle_key <- c("vehicle_id", "policy_id", "account_id", "policy_year")
policy_key <- c("policy_id", "account_id", "policy_year")

# 1. Read the full vehicle population and existing ultimate claim events.
vehicles <- readRDS(file.path(intermediate_dir, "vehicles.rds"))
policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds")) |>
  select(policy_id, account_id, policy_year, effective_date, expiration_date)
ultimates <- readRDS(file.path(intermediate_dir, "claims_ultimate.rds"))
frequency <- readRDS(file.path(intermediate_dir, "vehicle_frequency.rds")) |>
  select(all_of(vehicle_key), claim_count)

stopifnot(
  !anyDuplicated(vehicles[c("vehicle_id", "policy_id")]),
  !anyDuplicated(vehicles[c("vehicle_id", "policy_year")]),
  !anyDuplicated(policy_terms$policy_id),
  !anyDuplicated(ultimates$claim_id),
  !anyDuplicated(frequency[c("vehicle_id", "policy_id")]),
  nrow(vehicles) == nrow(frequency),
  sum(frequency$claim_count) == nrow(ultimates),
  all(vehicles$vehicle_value > 0),
  inherits(policy_terms$effective_date, "Date"),
  inherits(policy_terms$expiration_date, "Date"),
  inherits(ultimates$accident_date, "Date"),
  all(policy_terms$expiration_date >= policy_terms$effective_date)
)

vehicle_terms <- vehicles |>
  left_join(policy_terms, by = policy_key, relationship = "many-to-one")
last_vehicle_year <- vehicle_terms |>
  group_by(vehicle_id) |>
  summarise(last_policy_year = max(policy_year), .groups = "drop")

claim_counts <- ultimates |>
  count(across(all_of(vehicle_key)), name = "ultimate_claim_count")
count_check <- frequency |>
  left_join(claim_counts, by = vehicle_key, relationship = "one-to-one") |>
  mutate(ultimate_claim_count = coalesce(ultimate_claim_count, 0L))
count_mismatches <- sum(count_check$claim_count != count_check$ultimate_claim_count)
stopifnot(count_mismatches == 0L, sum(count_check$ultimate_claim_count) == nrow(ultimates))
rm(count_check, frequency)

# 2. Identify eligible accidents.
# Only a vehicle's final chronological claim in its final recorded term can
# shorten coverage. Ground-up third-party damage is a proxy for collision
# intensity, not an own-vehicle damage coverage payment.
last_claim <- ultimates |>
  arrange(policy_id, vehicle_id, accident_date, claim_sequence, claim_id) |>
  group_by(policy_id, vehicle_id) |>
  slice_tail(n = 1L) |>
  ungroup() |>
  left_join(claim_counts, by = vehicle_key, relationship = "one-to-one") |>
  left_join(select(vehicle_terms, all_of(vehicle_key), vehicle_age, vehicle_value,
                   effective_date, expiration_date),
            by = vehicle_key, relationship = "many-to-one") |>
  left_join(last_vehicle_year, by = "vehicle_id", relationship = "many-to-one")

stopifnot(!anyNA(last_claim[c("vehicle_value", "effective_date", "expiration_date",
                              "last_policy_year", "ultimate_claim_count")]),
          all(last_claim$accident_date >= last_claim$effective_date),
          all(last_claim$accident_date <= last_claim$expiration_date))

eligible <- last_claim |>
  filter(policy_year == last_policy_year,
         accident_date < expiration_date,
         ground_up_loss >= min_ground_up_liability,
         ground_up_pd >= min_ground_up_pd,
         ground_up_pd >= min_pd_to_vehicle_value * vehicle_value) |>
  mutate(combined_pd_bi = ground_up_pd > 0 & ground_up_bi > 0,
         damage_to_value_proxy = ground_up_pd / vehicle_value,
         selection_weight = (1 + pmin(ground_up_loss / ground_up_weight_reference, ground_up_weight_cap)) *
           (1 + pmin(damage_to_value_proxy, damage_to_value_weight_cap)) *
           if_else(combined_pd_bi, combined_pd_bi_weight, 1.0)) |>
  arrange(policy_year, claim_id)

# 3. Sample the rare events, preserving the original sampling order.
set.seed(seed)
selected <- bind_rows(lapply(sort(unique(vehicle_terms$policy_year)), function(year) {
  pool <- filter(eligible, policy_year == year)
  n_select <- min(nrow(pool), max_total_losses_per_year)
  if (n_select == 0L) return(pool)
  rows <- sample.int(nrow(pool), size = n_select, replace = FALSE, prob = pool$selection_weight)
  pool[rows, , drop = FALSE]
}))

total_loss_events <- selected |>
  transmute(claim_id, vehicle_id, policy_id, account_id, policy_year, accident_date,
            coverage_effective_date = effective_date,
            scheduled_expiration_date = expiration_date,
            coverage_expiration_date = accident_date,
            vehicle_age, vehicle_value, claim_type,
            ground_up_pd, ground_up_bi, ground_up_loss, ultimate_incurred_loss,
            combined_pd_bi, total_claims_on_term = ultimate_claim_count,
            damage_to_value_proxy, selection_weight,
            earned_exposure = (as.integer(coverage_expiration_date - coverage_effective_date) + 1L) /
              (as.integer(scheduled_expiration_date - coverage_effective_date) + 1L)) |>
  arrange(policy_year, vehicle_id)

# 4. Add inclusive vehicle coverage dates and earned car-years.
# Only the vehicle involved in the total loss is removed early. Scheduled
# full-year terms retain exposure 1, including leap years.
vehicles_with_exposure <- vehicle_terms |>
  left_join(select(total_loss_events, all_of(vehicle_key), total_loss_date = coverage_expiration_date),
            by = vehicle_key, relationship = "one-to-one") |>
  mutate(coverage_effective_date = effective_date,
         coverage_expiration_date = coalesce(total_loss_date, expiration_date),
         earned_exposure = (as.integer(coverage_expiration_date - coverage_effective_date) + 1L) /
           (as.integer(expiration_date - effective_date) + 1L)) |>
  select(all_of(names(vehicles)), coverage_effective_date, coverage_expiration_date, earned_exposure)

# 5. Validate coverage dates, exposure and claim preservation.
boundary_check <- vehicles_with_exposure |>
  select(all_of(vehicle_key), coverage_effective_date, coverage_expiration_date, earned_exposure) |>
  left_join(policy_terms, by = policy_key, relationship = "many-to-one") |>
  mutate(expected_exposure = (as.integer(coverage_expiration_date - effective_date) + 1L) /
           (as.integer(expiration_date - effective_date) + 1L))

claim_coverage_check <- ultimates |>
  select(all_of(vehicle_key), claim_id, accident_date) |>
  left_join(select(vehicles_with_exposure, all_of(vehicle_key), coverage_effective_date,
                   coverage_expiration_date, earned_exposure),
            by = vehicle_key, relationship = "many-to-one")

future_term_check <- total_loss_events |>
  select(vehicle_id, policy_year) |>
  left_join(last_vehicle_year, by = "vehicle_id", relationship = "one-to-one")

total_loss_check <- total_loss_events |>
  select(all_of(vehicle_key), claim_id) |>
  left_join(claim_coverage_check, by = c(vehicle_key, "claim_id"), relationship = "one-to-one")

fractional_terms <- filter(vehicles_with_exposure, earned_exposure < 1)
annual_eligible <- count(eligible, policy_year, name = "eligible_events")
expected_total_losses <- sum(pmin(annual_eligible$eligible_events, max_total_losses_per_year))

actual_counts <- c(
  nrow(vehicles_with_exposure),
  nrow(claim_coverage_check),
  nrow(total_loss_events),
  nrow(fractional_terms),
  sum(duplicated(vehicles_with_exposure[c("vehicle_id", "policy_id")])),
  as.integer(!identical(vehicles_with_exposure[names(vehicles)], vehicles)),
  sum(is.na(vehicles_with_exposure[c("coverage_effective_date", "coverage_expiration_date", "earned_exposure")])),
  sum(vehicles_with_exposure$coverage_expiration_date < vehicles_with_exposure$coverage_effective_date, na.rm = TRUE),
  sum(!is.finite(vehicles_with_exposure$earned_exposure) |
        vehicles_with_exposure$earned_exposure <= 0 | vehicles_with_exposure$earned_exposure > 1),
  sum(boundary_check$coverage_effective_date != boundary_check$effective_date |
        boundary_check$coverage_expiration_date > boundary_check$expiration_date),
  sum(abs(boundary_check$earned_exposure - boundary_check$expected_exposure) > 1e-12),
  sum(boundary_check$earned_exposure[boundary_check$coverage_expiration_date == boundary_check$expiration_date] != 1),
  count_mismatches,
  sum(is.na(claim_coverage_check$coverage_effective_date) |
        is.na(claim_coverage_check$coverage_expiration_date) |
        claim_coverage_check$accident_date < claim_coverage_check$coverage_effective_date |
        claim_coverage_check$accident_date > claim_coverage_check$coverage_expiration_date),
  sum(duplicated(total_loss_events$claim_id)),
  sum(duplicated(total_loss_events$vehicle_id)),
  sum(future_term_check$policy_year != future_term_check$last_policy_year),
  sum(is.na(total_loss_check$accident_date) |
        total_loss_check$accident_date != total_loss_check$coverage_expiration_date |
        total_loss_check$earned_exposure >= 1),
  nrow(anti_join(fractional_terms, total_loss_events, by = vehicle_key)),
  nrow(anti_join(total_loss_events, fractional_terms, by = vehicle_key)),
  nrow(anti_join(total_loss_events, eligible, by = c(vehicle_key, "claim_id"))),
  sum(count(total_loss_events, policy_year)$n > max_total_losses_per_year)
)
expected_counts <- c(nrow(vehicles), nrow(ultimates), expected_total_losses,
                     nrow(total_loss_events), rep(0, 18))
checks <- tibble(
  step = "13_adjust_total_loss_exposure",
  check = c("Vehicle terms preserved", "Claims preserved", "Selected total-loss events", "Fractional vehicle terms",
            "Duplicate vehicle-term keys", "Changed original vehicle attributes", "Missing coverage attributes",
            "Coverage expiration before inception", "Invalid earned exposure", "Coverage outside policy term",
            "Incorrect inclusive-day exposure", "Full terms with exposure other than one",
            "Claim count reconciliation failures", "Claims outside adjusted coverage",
            "Duplicate total-loss claim IDs", "Duplicate totaled vehicle IDs", "Totaled vehicles with later terms",
            "Total-loss claim not on adjusted expiration", "Fractional terms without total loss",
            "Total-loss terms without fractional exposure", "Selected ineligible accidents",
            "Years exceeding total-loss cap"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("All existing vehicle-term records retained", "All ultimate claim events retained",
              "Sample only up to the annual cap among eligible events", "One shortened term per total loss",
              "Unique vehicle-term keys", "Do not modify the original vehicle characteristics",
              "Complete added coverage and exposure fields", "Coverage dates are chronological",
              "Earned exposure lies in (0,1]", "Vehicle coverage remains inside the original policy term",
              "Exposure equals inclusive covered days divided by scheduled days",
              "Full terms earn one car-year regardless of leap year", "Frequency and ultimate events reconcile",
              "Every claim falls on a covered day", "One selected event per claim", "One total loss per vehicle",
              "No later term for any totaled vehicle", "Removal date equals selected covered claim date",
              "Only total losses shorten coverage", "Every total loss reduces exposure",
              "Selection follows the original eligibility rules", "At most configured count per year")
)
rm(boundary_check, claim_coverage_check, future_term_check, total_loss_check)

# 6. Review annual exposure and loss-cost changes.
exposure_summary <- vehicles_with_exposure |>
  group_by(policy_year) |>
  summarise(vehicle_terms = n(), full_year_terms = sum(earned_exposure == 1),
            fractional_terms = sum(earned_exposure < 1), earned_car_years = sum(earned_exposure),
            lost_car_years = sum(1 - earned_exposure), min_earned_exposure = min(earned_exposure),
            .groups = "drop") |>
  left_join(ultimates |> group_by(policy_year) |>
              summarise(claims = n(), total_ultimate_loss = sum(ultimate_incurred_loss), .groups = "drop"),
            by = "policy_year", relationship = "one-to-one") |>
  left_join(count(eligible, policy_year, name = "eligible_total_loss_events"),
            by = "policy_year", relationship = "one-to-one") |>
  left_join(total_loss_events |> group_by(policy_year) |>
              summarise(total_loss_events = n(), combined_pd_bi_events = sum(combined_pd_bi),
                        multi_claim_total_loss_terms = sum(total_claims_on_term > 1L),
                        mean_total_loss_exposure = mean(earned_exposure), .groups = "drop"),
            by = "policy_year", relationship = "one-to-one") |>
  mutate(across(c(eligible_total_loss_events, total_loss_events, combined_pd_bi_events,
                  multi_claim_total_loss_terms), ~coalesce(.x, 0L)),
         total_loss_rate = total_loss_events / vehicle_terms,
         adjusted_claim_frequency = coalesce(claims, 0L) / earned_car_years,
         adjusted_pure_premium = coalesce(total_ultimate_loss, 0) / earned_car_years)

annual <- exposure_summary
prior_eligible <- c(106, 121, 150, 156, 1372)
diagnostics <- bind_rows(
  tibble(check = "Total loss events", expected = "Prior run: 50", actual = sprintf("%.0f", nrow(total_loss_events))),
  tibble(check = "Combined PD and BI total losses", expected = "Prior run: 45",
         actual = sprintf("%.0f", sum(total_loss_events$combined_pd_bi))),
  tibble(check = "Total-loss terms with multiple claims", expected = "Prior run: 5",
         actual = sprintf("%.0f", sum(total_loss_events$total_claims_on_term > 1L))),
  tibble(check = "Lost car-years", expected = "Prior run: 23.3643",
         actual = sprintf("%.4f", sum(1 - vehicles_with_exposure$earned_exposure))),
  tibble(check = "Total earned car-years", expected = "Prior run: 1693625.6357",
         actual = sprintf("%.4f", sum(vehicles_with_exposure$earned_exposure))),
  tibble(check = paste("Eligible total-loss events, Year", annual$policy_year),
         expected = paste("Prior run:", prior_eligible[annual$policy_year]),
         actual = sprintf("%.0f", annual$eligible_total_loss_events)),
  tibble(check = paste("Total losses, Year", annual$policy_year),
         expected = paste("Cap:", max_total_losses_per_year),
         actual = sprintf("%.0f", annual$total_loss_events)),
  tibble(check = paste("Lost car-years, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.4f", annual$lost_car_years)),
  tibble(check = paste("Smallest earned exposure, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.5f", annual$min_earned_exposure)),
  tibble(check = paste("Adjusted claim frequency, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.5f", annual$adjusted_claim_frequency)),
  tibble(check = paste("Adjusted pure premium, Year", annual$policy_year), expected = "Descriptive",
         actual = sprintf("%.2f", annual$adjusted_pure_premium))
) |>
  mutate(step = "13_adjust_total_loss_exposure", status = "INFO",
         purpose = "Review rare total losses and their effect on earned exposure against the original run") |>
  select(step, check, expected, actual, status, purpose)

# Use all losses on the affected term when reviewing unusually high pure premiums.
vehicle_term_losses <- ultimates |>
  group_by(across(all_of(vehicle_key))) |>
  summarise(term_ultimate_loss = sum(ultimate_incurred_loss), .groups = "drop")

total_loss_diagnostics <- total_loss_events |>
  left_join(vehicle_term_losses, by = vehicle_key, relationship = "one-to-one") |>
  mutate(realized_term_pure_premium = term_ultimate_loss / earned_exposure) |>
  arrange(desc(realized_term_pure_premium)) |>
  slice_head(n = 10L) |>
  transmute(step = "13_adjust_total_loss_exposure",
            check = paste("Largest shortened-term pure premiums:", vehicle_id, "Year", policy_year),
            expected = "Descriptive", actual = sprintf("%.2f", realized_term_pure_premium),
            status = "INFO", purpose = sprintf("Term loss %.2f / %.5f earned car-years", term_ultimate_loss, earned_exposure))

review_checks <- annual |>
  transmute(step = "13_adjust_total_loss_exposure",
            check = paste("Annual total-loss selection, Year", policy_year),
            expected = sprintf("Up to %d", max_total_losses_per_year),
            actual = sprintf("%.0f", total_loss_events),
            status = if_else(total_loss_events < max_total_losses_per_year, "WARN", "PASS"),
            purpose = "Fewer than the cap is acceptable when the eligible pool is small; never force additional losses")

checks <- bind_rows(checks, review_checks, diagnostics, total_loss_diagnostics)
if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "13_adjust_total_loss_exposure"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "13_adjust_total_loss_exposure.R", "FAIL", "Review validation.csv.")
  stop("Total-loss exposure validation failed. Review ", validation_file)
}

# 7. Save adjusted historical exposure and private total-loss event records.
# Year 5 student scoring data must use scheduled coverage, never actual removals.
saveRDS(vehicles_with_exposure, vehicle_output)
saveRDS(total_loss_events, total_loss_output)
record_step(run, "13_adjust_total_loss_exposure.R", "PASS",
            if (any(checks$status == "WARN")) "Review warnings in validation.csv." else "")
message("Vehicles with exposure saved: ", vehicle_output)
message("Total-loss events saved: ", total_loss_output)
message("Validation: ", validation_file)
