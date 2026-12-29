# Generate policy rating characteristics and vehicle-level coverage selections.

library(dplyr)
library(readr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters and paths
seed <- run$parameters$seeds[["policy_characteristics"]]
n_years <- run$parameters$policy_years
reference_income <- 75000
reference_credit <- 700
credit_bounds <- c(300L, 850L)
credit_effect_sd <- 55
credit_initial_sd <- 20
credit_annual_sd <- 15
credit_mean_reversion <- 0.20
credit_parameters <- c(intercept = 690, income = 25, ownership = 20)
employment_credit_effects <- c(employed = 0, retired = 10, unemployed = -40, not_in_labor_force = -15)
paid_in_full_parameters <- c(intercept = -1.20, income = 0.70, credit = 0.006)
semiannual_parameters <- c(intercept = -1.60, income = 0.25)
autopay_parameters <- c(intercept = 0.60, credit = 0.005, monthly = 0.40)
multi_policy_parameters <- c(intercept = -1.50, ownership = 1.80, income = 0.35)
limit_parameters <- c(income = 0.65, credit = 0.005, ownership = 0.35, sd = 1)
limit_thresholds <- c(-1.25, -0.40, 0.75, 1.75)
liability_limits <- c(65000L, 100000L, 300000L, 500000L, 1000000L)
full_coverage_parameters <- c(intercept = 1.20, age = -0.10, value = 1.10, income = 0.25)
reference_vehicle_value <- 15000
p_review_payment_plan <- 0.10
p_review_autopay <- 0.10
p_review_multi_policy <- 0.10
p_review_liability_limit <- 0.10
p_review_full_coverage <- 0.20

intermediate_dir <- file.path(run$directory, "intermediate")
validation_file <- file.path(run$directory, "validation.csv")
policy_output <- file.path(intermediate_dir, "policy_characteristics.rds")
coverage_output <- file.path(intermediate_dir, "vehicle_coverage.rds")

# 1. Join policy terms to private household characteristics.
policy_terms <- readRDS(file.path(intermediate_dir, "policy_terms.rds"))
household_characteristics <- readRDS(file.path(intermediate_dir, "household_characteristics.rds"))
vehicles <- readRDS(file.path(intermediate_dir, "vehicles.rds"))

policy_data <- policy_terms |>
  select(policy_id, account_id, policy_year) |>
  left_join(household_characteristics, by = c("account_id", "policy_year"),
            relationship = "one-to-one")

# Persistent credit effects are sampled once in original account order.
set.seed(seed)
account_effects <- policy_data |>
  distinct(account_id) |>
  mutate(credit_random_effect = rnorm(n(), mean = 0, sd = credit_effect_sd))
policy_data <- left_join(policy_data, account_effects, by = "account_id")

# 2. Define the conditional rating and coverage selection distributions.
expected_credit_score <- function(household_income, employment_status, home_ownership,
                                  credit_random_effect) {
  employment_adjustment <- unname(employment_credit_effects[employment_status])
  credit_parameters[["intercept"]] +
    credit_parameters[["income"]] * log(household_income / reference_income) +
    credit_parameters[["ownership"]] * home_ownership +
    employment_adjustment + credit_random_effect
}

sample_payment_plan <- function(household_income, credit_score) {
  n <- length(household_income)
  p_paid_in_full <- plogis(paid_in_full_parameters[["intercept"]] +
    paid_in_full_parameters[["income"]] * log(household_income / reference_income) +
    paid_in_full_parameters[["credit"]] * (credit_score - reference_credit))
  p_semiannual <- plogis(semiannual_parameters[["intercept"]] +
    semiannual_parameters[["income"]] * log(household_income / reference_income))

  paid_in_full_draw <- runif(n)
  semiannual_draw <- runif(n)
  case_when(
    paid_in_full_draw < p_paid_in_full ~ "paid_in_full",
    semiannual_draw < p_semiannual ~ "semiannual",
    TRUE ~ "monthly"
  )
}

sample_autopay <- function(payment_plan, credit_score) {
  p_autopay <- plogis(autopay_parameters[["intercept"]] +
    autopay_parameters[["credit"]] * (credit_score - reference_credit) +
    autopay_parameters[["monthly"]] * (payment_plan == "monthly"))
  as.integer(payment_plan != "paid_in_full" & runif(length(payment_plan)) < p_autopay)
}

sample_multi_policy <- function(household_income, home_ownership) {
  p_multi_policy <- plogis(multi_policy_parameters[["intercept"]] +
    multi_policy_parameters[["ownership"]] * home_ownership +
    multi_policy_parameters[["income"]] * log(household_income / reference_income))
  as.integer(runif(length(household_income)) < p_multi_policy)
}

# The original coarse combined limit is later mapped to a split-limit package.
sample_liability_limit <- function(household_income, credit_score, home_ownership) {
  limit_preference <- limit_parameters[["income"]] * log(household_income / reference_income) +
    limit_parameters[["credit"]] * (credit_score - reference_credit) +
    limit_parameters[["ownership"]] * home_ownership +
    rnorm(length(household_income), mean = 0, sd = limit_parameters[["sd"]])
  case_when(
    limit_preference < limit_thresholds[1] ~ liability_limits[1],
    limit_preference < limit_thresholds[2] ~ liability_limits[2],
    limit_preference < limit_thresholds[3] ~ liability_limits[3],
    limit_preference < limit_thresholds[4] ~ liability_limits[4],
    TRUE ~ liability_limits[5]
  )
}

full_coverage_probability <- function(vehicle_age, vehicle_value, household_income) {
  plogis(full_coverage_parameters[["intercept"]] +
    full_coverage_parameters[["age"]] * vehicle_age +
    full_coverage_parameters[["value"]] * log(vehicle_value / reference_vehicle_value) +
    full_coverage_parameters[["income"]] * log(household_income / reference_income))
}

# 3. Generate annual policy characteristics, retaining most renewal selections.
# Preserve draws for every row, even when the previous selection is retained.
policy_history <- vector("list", n_years)
previous_policies <- tibble()

for (year in seq_len(n_years)) {
  current_policies <- policy_data |>
    filter(policy_year == year) |>
    mutate(target_credit_score = expected_credit_score(household_income, employment_status,
                                                        home_ownership, credit_random_effect))

  if (year == 1L) {
    current_policies <- current_policies |>
      mutate(previous_credit_score = NA_integer_, previous_payment_plan = NA_character_,
             previous_autopay_ind = NA_integer_, previous_multi_policy_ind = NA_integer_,
             previous_liability_limit = NA_integer_)
  } else {
    current_policies <- current_policies |>
      left_join(select(previous_policies, account_id, previous_credit_score = credit_score,
                       previous_payment_plan = payment_plan, previous_autopay_ind = autopay_ind,
                       previous_multi_policy_ind = multi_policy_ind,
                       previous_liability_limit = liability_limit),
                by = "account_id", relationship = "one-to-one")
  }

  current_policies <- current_policies |>
    mutate(
      new_account_ind = is.na(previous_credit_score),
      credit_score = if_else(
        new_account_ind,
        target_credit_score + rnorm(n(), 0, credit_initial_sd),
        previous_credit_score + credit_mean_reversion * (target_credit_score - previous_credit_score) +
          rnorm(n(), 0, credit_annual_sd)
      ),
      credit_score = as.integer(round(pmin(credit_bounds[2], pmax(credit_bounds[1], credit_score)))),
      proposed_payment_plan = sample_payment_plan(household_income, credit_score),
      payment_plan = if_else(new_account_ind | runif(n()) < p_review_payment_plan,
                             proposed_payment_plan, previous_payment_plan),
      proposed_autopay_ind = sample_autopay(payment_plan, credit_score),
      autopay_ind = case_when(
        payment_plan == "paid_in_full" ~ 0L,
        new_account_ind ~ proposed_autopay_ind,
        payment_plan != previous_payment_plan ~ proposed_autopay_ind,
        runif(n()) < p_review_autopay ~ proposed_autopay_ind,
        TRUE ~ previous_autopay_ind
      ),
      proposed_multi_policy_ind = sample_multi_policy(household_income, home_ownership),
      multi_policy_ind = if_else(new_account_ind | runif(n()) < p_review_multi_policy,
                                 proposed_multi_policy_ind, previous_multi_policy_ind),
      proposed_liability_limit = sample_liability_limit(household_income, credit_score, home_ownership),
      liability_limit = if_else(new_account_ind | runif(n()) < p_review_liability_limit,
                                proposed_liability_limit, previous_liability_limit)
    ) |>
    select(policy_id, account_id, policy_year, credit_score, payment_plan,
           autopay_ind, multi_policy_ind, liability_limit)

  policy_history[[year]] <- current_policies
  previous_policies <- current_policies
}

policy_characteristics <- bind_rows(policy_history) |> arrange(policy_year, account_id)

# 4. Generate vehicle-level full coverage selections.
# Physical damage coverage is an observed feature, not a separate loss target.
vehicle_data <- vehicles |>
  select(vehicle_id, account_id, policy_id, policy_year, vehicle_age, vehicle_value) |>
  left_join(select(household_characteristics, account_id, policy_year, household_income),
            by = c("account_id", "policy_year"), relationship = "many-to-one")

coverage_history <- vector("list", n_years)
previous_coverage <- tibble()

for (year in seq_len(n_years)) {
  current_coverage <- vehicle_data |>
    filter(policy_year == year) |>
    mutate(p_full_coverage = full_coverage_probability(vehicle_age, vehicle_value, household_income),
           proposed_full_coverage_ind = as.integer(runif(n()) < p_full_coverage))

  if (year == 1L) {
    current_coverage <- current_coverage |>
      mutate(previous_full_coverage_ind = NA_integer_)
  } else {
    current_coverage <- current_coverage |>
      left_join(select(previous_coverage, vehicle_id, previous_full_coverage_ind = full_coverage_ind),
                by = "vehicle_id", relationship = "one-to-one")
  }

  current_coverage <- current_coverage |>
    mutate(new_vehicle_ind = is.na(previous_full_coverage_ind),
           full_coverage_ind = if_else(new_vehicle_ind | runif(n()) < p_review_full_coverage,
                                       proposed_full_coverage_ind, previous_full_coverage_ind)) |>
    select(vehicle_id, account_id, policy_id, policy_year, full_coverage_ind)

  coverage_history[[year]] <- current_coverage
  previous_coverage <- current_coverage
}

vehicle_coverage <- bind_rows(coverage_history) |> arrange(policy_year, account_id, vehicle_id)

# 5. Validate completeness, valid selections and relational keys.
policy_keys <- c("policy_id", "account_id", "policy_year")
vehicle_keys <- c("vehicle_id", policy_keys)

actual_counts <- c(
  nrow(policy_characteristics), nrow(vehicle_coverage),
  sum(duplicated(policy_characteristics$policy_id)),
  sum(duplicated(vehicle_coverage[c("vehicle_id", "policy_id")])),
  nrow(anti_join(policy_terms, policy_characteristics, by = policy_keys)),
  nrow(anti_join(policy_characteristics, policy_terms, by = policy_keys)),
  nrow(anti_join(vehicles, vehicle_coverage, by = vehicle_keys)),
  nrow(anti_join(vehicle_coverage, vehicles, by = vehicle_keys)),
  sum(is.na(policy_characteristics)), sum(is.na(vehicle_coverage)),
  sum(policy_characteristics$credit_score < credit_bounds[1] |
        policy_characteristics$credit_score > credit_bounds[2], na.rm = TRUE),
  sum(!policy_characteristics$payment_plan %in% c("monthly", "semiannual", "paid_in_full")),
  sum(policy_characteristics$payment_plan == "paid_in_full" & policy_characteristics$autopay_ind == 1L, na.rm = TRUE),
  sum(!policy_characteristics$autopay_ind %in% c(0L, 1L)),
  sum(!policy_characteristics$multi_policy_ind %in% c(0L, 1L)),
  sum(!vehicle_coverage$full_coverage_ind %in% c(0L, 1L)),
  sum(!policy_characteristics$liability_limit %in% liability_limits)
)
expected_counts <- c(nrow(policy_terms), nrow(vehicles), rep(0, 15))
checks <- tibble(
  step = "10_generate_policy_characteristics",
  check = c("Policy characteristic records", "Vehicle coverage records", "Duplicate policy keys",
            "Duplicate vehicle-policy keys", "Missing policy records", "Extra policy records",
            "Missing vehicle coverage records", "Extra vehicle coverage records",
            "Missing policy attributes", "Missing vehicle coverage attributes", "Invalid credit scores",
            "Invalid payment plans", "Paid-in-full policies using autopay", "Invalid autopay indicators",
            "Invalid multi-policy indicators", "Invalid full-coverage indicators", "Invalid liability limits"),
  expected = sprintf("%.0f", expected_counts), actual = sprintf("%.0f", actual_counts),
  status = if_else(expected_counts == actual_counts, "PASS", "FAIL"),
  purpose = c("Every policy term has one record", "Every vehicle term has one coverage record",
              "Unique policy IDs", "Unique vehicle-term coverage keys", "All policies represented",
              "No extra policies", "All vehicles represented", "No extra vehicle records",
              "Complete policy information", "Complete vehicle coverage information",
              "Credit scores within configured limits", "Valid payment options",
              "Autopay only available on installment plans", "Autopay is binary",
              "Multi-policy is binary", "Full coverage is binary", "Only defined liability packages")
)

# 6. Review annual distributions and renewal changes.
annual <- policy_characteristics |>
  group_by(policy_year) |>
  summarise(mean_credit_score = mean(credit_score), sd_credit_score = sd(credit_score),
            paid_in_full_pct = mean(payment_plan == "paid_in_full"), autopay_pct = mean(autopay_ind),
            multi_policy_pct = mean(multi_policy_ind), mean_liability_limit = mean(liability_limit),
            .groups = "drop") |>
  left_join(vehicle_coverage |> group_by(policy_year) |>
              summarise(full_coverage_pct = mean(full_coverage_ind), .groups = "drop"),
            by = "policy_year")

prior_credit_mean <- c(700, 701, 701, 701, 702)
prior_credit_sd <- c(64.5, 64.8, 64.9, 64.9, 64.9)
prior_paid_in_full <- c(0.245, 0.246, 0.246, 0.246, 0.248)
prior_full_coverage <- c(0.487, 0.533, 0.568, 0.595, 0.614)

diagnostics <- bind_rows(
  tibble(check = paste("Mean credit score, Year", annual$policy_year),
         expected = paste("Prior run:", prior_credit_mean[annual$policy_year]),
         actual = sprintf("%.0f", annual$mean_credit_score)),
  tibble(check = paste("Credit score SD, Year", annual$policy_year),
         expected = sprintf("Prior run: %.1f", prior_credit_sd[annual$policy_year]),
         actual = sprintf("%.1f", annual$sd_credit_score)),
  tibble(check = paste("Paid-in-full rate, Year", annual$policy_year),
         expected = sprintf("Prior run: %.3f", prior_paid_in_full[annual$policy_year]),
         actual = sprintf("%.3f", annual$paid_in_full_pct)),
  tibble(check = paste("Full coverage rate, Year", annual$policy_year),
         expected = sprintf("Prior run: %.3f", prior_full_coverage[annual$policy_year]),
         actual = sprintf("%.3f", annual$full_coverage_pct)),
  tibble(check = paste("Autopay rate, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.3f", annual$autopay_pct)),
  tibble(check = paste("Multi-policy rate, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.3f", annual$multi_policy_pct)),
  tibble(check = paste("Mean liability limit, Year", annual$policy_year),
         expected = "Descriptive", actual = sprintf("%.0f", annual$mean_liability_limit))
)

year1 <- filter(policy_characteristics, policy_year == 1L)
credit_distribution <- year1 |>
  mutate(credit_band = cut(credit_score, breaks = c(299, 579, 669, 739, 799, 850),
                            labels = c("300-579", "580-669", "670-739", "740-799", "800-850"))) |>
  count(credit_band)
prior_credit_counts <- c(6567, 55969, 81952, 43019, 12493)
payment_distribution <- count(year1, payment_plan)
prior_payment_counts <- c(monthly = 126894, paid_in_full = 48993, semiannual = 24113)
limit_distribution <- count(year1, liability_limit)
prior_limit_counts <- setNames(c(27780, 38558, 69043, 43740, 20879), liability_limits)

coverage_by_age <- vehicle_coverage |>
  filter(policy_year == 1L) |>
  left_join(select(vehicles, vehicle_id, policy_year, vehicle_age),
            by = c("vehicle_id", "policy_year"), relationship = "one-to-one") |>
  mutate(age_band = cut(vehicle_age, breaks = c(-1, 2, 5, 10, 15, 20, Inf),
                         labels = c("0-2", "3-5", "6-10", "11-15", "16-20", "21+"))) |>
  group_by(age_band) |>
  summarise(full_coverage_pct = mean(full_coverage_ind), .groups = "drop")
prior_coverage_by_age <- c("0-2" = 0.863, "3-5" = 0.790, "6-10" = 0.633,
                           "11-15" = 0.399, "16-20" = 0.197, "21+" = 0.0533)

policy_transitions <- policy_characteristics |>
  arrange(account_id, policy_year) |>
  group_by(account_id) |>
  mutate(credit_change = credit_score - lag(credit_score),
         payment_changed = payment_plan != lag(payment_plan),
         autopay_changed = autopay_ind != lag(autopay_ind),
         multi_policy_changed = multi_policy_ind != lag(multi_policy_ind),
         liability_limit_changed = liability_limit != lag(liability_limit)) |>
  ungroup() |>
  filter(!is.na(credit_change)) |>
  group_by(policy_year) |>
  summarise(mean_abs_credit_change = mean(abs(credit_change)), payment_change_rate = mean(payment_changed),
            autopay_change_rate = mean(autopay_changed), multi_policy_change_rate = mean(multi_policy_changed),
            liability_limit_change_rate = mean(liability_limit_changed), .groups = "drop")

diagnostics <- bind_rows(diagnostics,
  tibble(check = paste("Year 1 credit score:", credit_distribution$credit_band),
         expected = paste("Prior run:", prior_credit_counts[as.integer(credit_distribution$credit_band)]),
         actual = sprintf("%.0f", credit_distribution$n)),
  tibble(check = paste("Year 1 payment plan:", payment_distribution$payment_plan),
         expected = paste("Prior run:", prior_payment_counts[payment_distribution$payment_plan]),
         actual = sprintf("%.0f", payment_distribution$n)),
  tibble(check = paste("Year 1 liability limit:", limit_distribution$liability_limit),
         expected = paste("Prior run:", prior_limit_counts[as.character(limit_distribution$liability_limit)]),
         actual = sprintf("%.0f", limit_distribution$n)),
  tibble(check = paste("Year 1 full coverage, age", coverage_by_age$age_band),
         expected = sprintf("Prior run: %.2f%%", 100 * prior_coverage_by_age[as.character(coverage_by_age$age_band)]),
         actual = sprintf("%.2f%%", 100 * coverage_by_age$full_coverage_pct)),
  tibble(check = paste("Mean absolute credit change, Year", policy_transitions$policy_year),
         expected = "Descriptive", actual = sprintf("%.1f", policy_transitions$mean_abs_credit_change))
)

for (field in c("payment_change_rate", "autopay_change_rate", "multi_policy_change_rate", "liability_limit_change_rate")) {
  diagnostics <- bind_rows(diagnostics, tibble(
    check = paste(field, "Year", policy_transitions$policy_year),
    expected = "Descriptive", actual = sprintf("%.2f%%", 100 * policy_transitions[[field]])
  ))
}

diagnostics <- diagnostics |>
  mutate(step = "10_generate_policy_characteristics", status = "INFO",
         purpose = "Review rating distributions and renewal persistence against the original portfolio") |>
  select(step, check, expected, actual, status, purpose)
checks <- bind_rows(checks, diagnostics)

if (file.exists(validation_file)) {
  prior <- read_csv(validation_file, col_types = cols(.default = col_character()))
  write_csv(bind_rows(filter(prior, step != "10_generate_policy_characteristics"), checks), validation_file)
} else {
  write_csv(checks, validation_file)
}
if (any(checks$status == "FAIL")) {
  record_step(run, "10_generate_policy_characteristics.R", "FAIL", "Review validation.csv.")
  stop("Policy characteristics validation failed. Review ", validation_file)
}

# 7. Save policy and vehicle coverage data for claims simulation.
saveRDS(policy_characteristics, policy_output)
saveRDS(vehicle_coverage, coverage_output)
record_step(run, "10_generate_policy_characteristics.R", "PASS")
message("Policy characteristics saved: ", policy_output)
message("Vehicle coverage saved: ", coverage_output)
message("Validation: ", validation_file)
