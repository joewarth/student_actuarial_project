# =============================================================================
# 03_adjust_total_loss_exposure.R
# INSTRUCTOR ONLY -- run after the frequency and ultimate severity scripts.
# A very small subset of existing accidents results in own-vehicle total loss.
# No physical damage indemnity is added to the liability losses. Preserve every
# claim, policy and vehicle-term record from the existing synthetic population.
# =============================================================================

library(dplyr)
library(here)

set.seed(1203)

# =============================================================================
# 1. Configuration
# =============================================================================

# Rare by design: at most 10 per year (50 across the five-year population).
# If a year has fewer eligible events, use fewer rather than force a case.
MAX_TOTAL_LOSSES_PER_YEAR <- 10L
MIN_GROUND_UP_LIABILITY <- 25000
MIN_GROUND_UP_PD <- 5000
MIN_PD_TO_VEHICLE_VALUE <- 0.30
BI_PD_WEIGHT <- 3.0

population_dir <- here("simulation", "population", "data", "output")
claims_dir <- here("simulation", "claims", "data", "output")
diagnostic_dir <- here("simulation", "claims", "diagnostics", "tables")

dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)

# =============================================================================
# 2. Load population and already-simulated ultimate claims
# =============================================================================

vehicles <- readRDS(file.path(population_dir, "vehicles.rds"))
policy_terms <- readRDS(file.path(population_dir, "policy_terms.rds")) |>
  select(policy_id, account_id, policy_year, effective_date, expiration_date)

ultimates <- readRDS(file.path(claims_dir, "claims_ultimate.rds"))
frequency <- readRDS(file.path(claims_dir, "vehicle_frequency.rds")) |>
  select(vehicle_id, policy_id, account_id, policy_year, claim_count)

vehicle_key <- c("vehicle_id", "policy_id", "account_id", "policy_year")
policy_key <- c("policy_id", "account_id", "policy_year")

stopifnot(
  !anyDuplicated(vehicles[c("vehicle_id", "policy_id")]),
  !anyDuplicated(vehicles[c("vehicle_id", "policy_year")]),
  !anyDuplicated(policy_terms$policy_id),
  !anyDuplicated(ultimates$claim_id),
  !anyDuplicated(frequency[c("vehicle_id", "policy_id")]),
  !anyNA(ultimates[c(vehicle_key, "claim_id", "claim_sequence", "accident_date",
                     "ground_up_loss", "ground_up_pd", "ground_up_bi",
                     "ultimate_incurred_loss")]),
  nrow(vehicles) == nrow(frequency),
  sum(frequency$claim_count) == nrow(ultimates),
  all(vehicles$vehicle_value > 0),
  inherits(policy_terms$effective_date, "Date"),
  inherits(policy_terms$expiration_date, "Date"),
  inherits(ultimates$accident_date, "Date"),
  all(policy_terms$expiration_date >= policy_terms$effective_date),
  all(frequency$claim_count %in% 0:3)
)

vehicle_terms <- vehicles |>
  left_join(policy_terms, by = policy_key, relationship = "many-to-one")

# All existing dates describe inclusive coverage within one annual term.
stopifnot(nrow(vehicle_terms) == nrow(vehicles),
          !anyNA(vehicle_terms[c("effective_date", "expiration_date")]))

# A total-loss vehicle must not return to the population in a later renewal.
# Because the population was generated first, only its final recorded policy
# year is eligible. This is an instructor-only simulation constraint: future
# renewal information is NOT a student-facing rating variable.
last_vehicle_year <- vehicle_terms |>
  group_by(vehicle_id) |>
  summarise(last_policy_year = max(policy_year), .groups = "drop")

# Validate the actual number of ultimate events against the frequency table.
claim_counts <- ultimates |>
  count(across(all_of(vehicle_key)), name = "ultimate_claim_count")

count_check <- frequency |>
  left_join(claim_counts, by = vehicle_key, relationship = "one-to-one") |>
  mutate(ultimate_claim_count = coalesce(ultimate_claim_count, 0L))

stopifnot(all(count_check$claim_count == count_check$ultimate_claim_count),
          sum(count_check$ultimate_claim_count) == nrow(ultimates))
rm(count_check, frequency)

# =============================================================================
# 3. Identify eligible accidents
# =============================================================================

# Only the LAST chronological claim in a vehicle-term may trigger the removal.
# Any earlier claim remains covered. If two claims share a date, claim_sequence
# breaks ties; both are still covered on the inclusive expiration date.
last_claim <- ultimates |>
  arrange(policy_id, vehicle_id, accident_date, claim_sequence, claim_id) |>
  group_by(policy_id, vehicle_id) |>
  slice_tail(n = 1L) |>
  ungroup() |>
  left_join(claim_counts, by = vehicle_key, relationship = "one-to-one") |>
  left_join(vehicle_terms |>
              select(all_of(vehicle_key), vehicle_age, vehicle_value,
                     effective_date, expiration_date),
            by = vehicle_key, relationship = "many-to-one") |>
  left_join(last_vehicle_year, by = "vehicle_id", relationship = "many-to-one")

stopifnot(!anyNA(last_claim[c("vehicle_value", "effective_date", "expiration_date",
                              "last_policy_year", "ultimate_claim_count")]),
          all(last_claim$accident_date >= last_claim$effective_date),
          all(last_claim$accident_date <= last_claim$expiration_date))

# Liability PD is damage to third-party property, NOT the insured vehicle's
# own physical damage. It is used here only as a proxy for collision intensity.
# Ground-up amounts rather than policy-limited indemnity are used so buying a
# higher BI/PD limit does not itself increase the chance of a physical total loss.
# Favor accidents involving both property damage and bodily injury, meaningful
# property damage relative to vehicle value, and higher total ground-up cost.

eligible <- last_claim |>
  filter(
    policy_year == last_policy_year,
    accident_date < expiration_date, # Must actually reduce exposure.
    ground_up_loss >= MIN_GROUND_UP_LIABILITY,
    ground_up_pd >= MIN_GROUND_UP_PD,
    ground_up_pd >= MIN_PD_TO_VEHICLE_VALUE * vehicle_value
  ) |>
  mutate(
    combined_pd_bi = ground_up_pd > 0 & ground_up_bi > 0,
    damage_to_value_proxy = ground_up_pd / vehicle_value,
    selection_weight = (1 + pmin(ground_up_loss / 50000, 4)) *
      (1 + pmin(damage_to_value_proxy, 3)) *
      if_else(combined_pd_bi, BI_PD_WEIGHT, 1.0)
  ) |>
  arrange(policy_year, claim_id)

# =============================================================================
# 4. Sample a very small number of rare total-loss events
# =============================================================================

# A year-specific cap prevents the terminal simulation year (where all vehicle
# records are necessarily final) from having a disproportionate total-loss rate.
# Weighted random selection avoids a deterministic rule or fixed claim IDs.

selected <- bind_rows(lapply(sort(unique(vehicle_terms$policy_year)), function(year) {
  pool <- filter(eligible, policy_year == year)
  n_select <- min(nrow(pool), MAX_TOTAL_LOSSES_PER_YEAR)
  if (n_select == 0L) return(pool)
  rows <- sample.int(nrow(pool), size = n_select, replace = FALSE,
                     prob = pool$selection_weight)
  pool[rows, , drop = FALSE]
}))

# Keep a separate audit table. The underlying ultimate losses and claim counts
# are deliberately unchanged; there is no collision-coverage payment here.
total_loss_events <- selected |>
  transmute(claim_id, vehicle_id, policy_id, account_id, policy_year,
            accident_date,
            coverage_effective_date = effective_date,
            scheduled_expiration_date = expiration_date,
            coverage_expiration_date = accident_date,
            vehicle_age, vehicle_value, claim_type,
            ground_up_pd, ground_up_bi, ground_up_loss, ultimate_incurred_loss,
            combined_pd_bi, total_claims_on_term = ultimate_claim_count,
            damage_to_value_proxy, selection_weight,
            earned_exposure = (as.integer(coverage_expiration_date -
                                           coverage_effective_date) + 1L) /
              (as.integer(scheduled_expiration_date - coverage_effective_date) + 1L)) |>
  arrange(policy_year, vehicle_id)

stopifnot(!anyDuplicated(total_loss_events$claim_id),
          !anyDuplicated(total_loss_events$vehicle_id),
          all(total_loss_events$earned_exposure > 0 & total_loss_events$earned_exposure < 1),
          all(total_loss_events$coverage_expiration_date == total_loss_events$accident_date))

# =============================================================================
# 5. Add vehicle-level coverage dates and calculate earned car-year exposure
# =============================================================================

# Original population tables are not overwritten. A mid-term total-loss date
# shortens only that vehicle's coverage, not the policy or other vehicles.
# The loss date counts as a covered day; the full term counts as 1.0 even in
# a leap year. The final historical earned exposure is an outcome/weight, not
# a predictor available before the term starts.

vehicles_with_exposure <- vehicle_terms |>
  left_join(total_loss_events |>
              select(all_of(vehicle_key), total_loss_date = coverage_expiration_date),
            by = vehicle_key, relationship = "one-to-one") |>
  mutate(
    coverage_effective_date = effective_date,
    coverage_expiration_date = coalesce(total_loss_date, expiration_date),
    earned_exposure = (as.integer(coverage_expiration_date - coverage_effective_date) + 1L) /
      (as.integer(expiration_date - effective_date) + 1L)
  ) |>
  select(all_of(names(vehicles)), coverage_effective_date, coverage_expiration_date,
         earned_exposure)

# =============================================================================
# 6. Comprehensive validation: no claim or population record lost
# =============================================================================

stopifnot(
  nrow(vehicles_with_exposure) == nrow(vehicles),
  !anyDuplicated(vehicles_with_exposure[c("vehicle_id", "policy_id")]),
  identical(vehicles_with_exposure[names(vehicles)], vehicles),
  !anyNA(vehicles_with_exposure[c("coverage_effective_date", "coverage_expiration_date",
                                  "earned_exposure")]),
  all(vehicles_with_exposure$coverage_expiration_date >=
        vehicles_with_exposure$coverage_effective_date),
  all(vehicles_with_exposure$earned_exposure > 0 &
        vehicles_with_exposure$earned_exposure <= 1),
  sum(vehicles_with_exposure$earned_exposure < 1) == nrow(total_loss_events)
)

# Check effective/expiration boundaries against every original policy term.
boundary_check <- vehicles_with_exposure |>
  select(all_of(vehicle_key), coverage_effective_date, coverage_expiration_date,
         earned_exposure) |>
  left_join(policy_terms, by = policy_key, relationship = "many-to-one")

stopifnot(all(boundary_check$coverage_effective_date == boundary_check$effective_date),
          all(boundary_check$coverage_expiration_date <= boundary_check$expiration_date),
          all(boundary_check$earned_exposure[boundary_check$coverage_expiration_date ==
                                                boundary_check$expiration_date] == 1))
rm(boundary_check)

# Every original claim must fall within its adjusted vehicle coverage period.
# This catches any total loss followed by an uncovered claim within that term.
claim_coverage_check <- ultimates |>
  select(all_of(vehicle_key), claim_id, accident_date) |>
  left_join(vehicles_with_exposure |>
              select(all_of(vehicle_key), coverage_effective_date,
                     coverage_expiration_date, earned_exposure),
            by = vehicle_key, relationship = "many-to-one")

stopifnot(
  nrow(claim_coverage_check) == nrow(ultimates),
  !anyNA(claim_coverage_check[c("coverage_effective_date", "coverage_expiration_date")]),
  all(claim_coverage_check$accident_date >= claim_coverage_check$coverage_effective_date),
  all(claim_coverage_check$accident_date <= claim_coverage_check$coverage_expiration_date)
)

# Verify there is no later policy-year appearance for a totaled vehicle.
# Explicitly check the latest term, rather than relying on the selection rule.
future_term_check <- total_loss_events |>
  select(vehicle_id, policy_year) |>
  left_join(last_vehicle_year, by = "vehicle_id", relationship = "one-to-one")
stopifnot(all(future_term_check$policy_year == future_term_check$last_policy_year))

# Also verify each total-loss accident ID is preserved, and is on the new end
# date of that exact vehicle term (not the end date of any other vehicle).
total_loss_check <- total_loss_events |>
  select(all_of(vehicle_key), claim_id) |>
  left_join(claim_coverage_check, by = c(vehicle_key, "claim_id"), relationship = "one-to-one")
stopifnot(nrow(total_loss_check) == nrow(total_loss_events),
          !anyNA(total_loss_check$accident_date),
          all(total_loss_check$accident_date == total_loss_check$coverage_expiration_date),
          all(total_loss_check$earned_exposure < 1))

# =============================================================================
# 7. Exposure and loss-cost diagnostics
# =============================================================================

exposure_summary <- vehicles_with_exposure |>
  group_by(policy_year) |>
  summarise(
    vehicle_terms = n(),
    full_year_terms = sum(earned_exposure == 1),
    fractional_terms = sum(earned_exposure < 1),
    earned_car_years = sum(earned_exposure),
    lost_car_years = sum(1 - earned_exposure),
    min_earned_exposure = min(earned_exposure),
    .groups = "drop"
  ) |>
  left_join(ultimates |>
              group_by(policy_year) |>
              summarise(claims = n(), total_ultimate_loss = sum(ultimate_incurred_loss),
                        .groups = "drop"), by = "policy_year", relationship = "one-to-one") |>
  left_join(eligible |>
              count(policy_year, name = "eligible_total_loss_events"),
            by = "policy_year", relationship = "one-to-one") |>
  left_join(total_loss_events |>
              group_by(policy_year) |>
              summarise(total_loss_events = n(),
                        combined_pd_bi_events = sum(combined_pd_bi),
                        multi_claim_total_loss_terms = sum(total_claims_on_term > 1L),
                        mean_total_loss_exposure = mean(earned_exposure),
                        .groups = "drop"), by = "policy_year", relationship = "one-to-one") |>
  mutate(
    across(c(eligible_total_loss_events, total_loss_events, combined_pd_bi_events,
             multi_claim_total_loss_terms), ~coalesce(.x, 0L)),
    total_loss_rate = total_loss_events / vehicle_terms,
    adjusted_claim_frequency = claims / earned_car_years,
    adjusted_pure_premium = total_ultimate_loss / earned_car_years
  )

# Because the total-loss term has a short exposure, use the SUM of all claims
# on that term when inspecting its particularly high realized pure premium.
vehicle_term_losses <- ultimates |>
  group_by(across(all_of(vehicle_key))) |>
  summarise(term_ultimate_loss = sum(ultimate_incurred_loss), .groups = "drop")

total_loss_diagnostics <- total_loss_events |>
  left_join(vehicle_term_losses, by = vehicle_key, relationship = "one-to-one") |>
  mutate(realized_term_pure_premium = term_ultimate_loss / earned_exposure)

cat("\n============================================================\n")
cat("TOTAL-LOSS AND EXPOSURE VALIDATION\n")
cat("============================================================\n")
cat("Vehicle terms preserved:", format(nrow(vehicles_with_exposure), big.mark = ","), "\n")
cat("Claims preserved:", format(nrow(ultimates), big.mark = ","), "\n")
cat("Total-loss events:", nrow(total_loss_events), "\n")
cat("Both PD and BI:", sum(total_loss_events$combined_pd_bi), "\n")
cat("Total-loss terms with multiple claims:", sum(total_loss_events$total_claims_on_term > 1L), "\n")
cat("Claims outside adjusted coverage: 0\n")
cat("Totaled vehicles with later terms: 0\n")
cat("Total earned car-years:", round(sum(vehicles_with_exposure$earned_exposure), 4), "\n")
cat("Car-years removed:", round(sum(1 - vehicles_with_exposure$earned_exposure), 4), "\n\n")
print(exposure_summary, width = Inf)
cat("\nExamples of the largest realized pure premiums on shortened exposure:\n")
print(total_loss_diagnostics |>
        arrange(desc(realized_term_pure_premium)) |>
        select(vehicle_id, policy_year, coverage_expiration_date, total_claims_on_term,
               earned_exposure, term_ultimate_loss, realized_term_pure_premium) |>
        slice_head(n = 10), width = Inf)

if (any(exposure_summary$total_loss_events < MAX_TOTAL_LOSSES_PER_YEAR)) {
  warning("At least one policy year has fewer eligible events than the total-loss cap. No claims were forced or dropped.")
}

# =============================================================================
# 8. Save the adjusted vehicle master and the instructor-only audit records
# =============================================================================
# Keep vehicles.rds, vehicle_frequency.rds, and claims_ultimate.rds unchanged.
# Use vehicles_with_exposure.rds in the downstream historical actuarial and
# modeling preparation rather than the original unadjusted vehicle master.
# For prospective Year 5 scoring, do NOT supply realized vehicle removals,
# actual early expiration dates, or earned exposures as known predictors.
# These are evaluation truth; use scheduled full-term exposures for quotes.

saveRDS(vehicles_with_exposure, file.path(claims_dir, "vehicles_with_exposure.rds"))
saveRDS(total_loss_events, file.path(claims_dir, "total_loss_events.rds"))
readr::write_csv(exposure_summary, file.path(diagnostic_dir, "exposure_summary.csv"))
readr::write_csv(total_loss_diagnostics, file.path(diagnostic_dir, "total_loss_diagnostics.csv"))

cat("\nSaved:\n", file.path(claims_dir, "vehicles_with_exposure.rds"), "\n",
    file.path(claims_dir, "total_loss_events.rds"), "\n",
    file.path(diagnostic_dir, "exposure_summary.csv"), "\n",
    file.path(diagnostic_dir, "total_loss_diagnostics.csv"), "\n")
