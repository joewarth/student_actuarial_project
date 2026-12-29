# Shared instructor-only evaluation settings and persistent checks.

evaluation_inputs <- function(run) {
  p <- run$parameters
  stopifnot(p$submission_mode %in% c("live", "mock"),
            is.logical(p$include_incumbent_in_market), length(p$include_incumbent_in_market) == 1L,
            !is.na(p$include_incumbent_in_market),
            p$incumbent_rate_basis %in% c("current", "selected"),
            length(p$min_market_share) == 1L, is.finite(p$min_market_share),
            p$min_market_share >= 0, p$min_market_share <= 1,
            length(p$max_combined_ratio) == 1L, is.finite(p$max_combined_ratio),
            is.null(p$min_combined_ratio) || (length(p$min_combined_ratio) == 1L &&
              is.finite(p$min_combined_ratio) && p$min_combined_ratio <= p$max_combined_ratio),
            length(p$warn_price_below) == 1L, length(p$warn_price_above) == 1L,
            is.finite(p$warn_price_below), is.finite(p$warn_price_above),
            p$warn_price_below > 0, p$warn_price_above > p$warn_price_below)
  for (seed in c(p$tie_seed, p$mock_seed)) {
    stopifnot(is.finite(seed), seed == trunc(seed), seed >= 0, seed <= .Machine$integer.max)
  }
  base <- run$inputs[["02_baseline_development"]]
  pop <- run$inputs[["01_population_simulation"]]
  class <- run$inputs[["03_class_preparation"]]
  stopifnot(all(file.exists(file.path(c(base, pop, class), "FINALIZED"))))
  bc <- dget(file.path(base, "run_config.R"))
  pc <- dget(file.path(pop, "run_config.R"))
  cc <- dget(file.path(class, "run_config.R"))
  stopifnot(identical(bc$input_versions[["01_population_simulation"]],
                      run$input_versions[["01_population_simulation"]]),
            identical(cc$input_versions[["01_population_simulation"]],
                      run$input_versions[["01_population_simulation"]]),
            identical(cc$input_versions[["02_baseline_development"]],
                      run$input_versions[["02_baseline_development"]]))
  expected_type <- if (p$submission_mode == "mock") "test" else "live"
  if (!identical(cc$parameters$class_type, expected_type)) {
    stop("Mock evaluation requires a test class; live evaluation requires a live class.", call. = FALSE)
  }
  roster <- names(cc$parameters$group_seeds)
  stopifnot(length(roster) > 0L, !anyDuplicated(roster),
            all(grepl("^group_[0-9]{2,}$", roster)))
  summary <- read.csv(file.path(base, "baseline_summary.csv"), stringsAsFactors = FALSE)
  expense <- summary$expense_ratio
  rate <- if (p$incumbent_rate_basis == "current") summary$current_base_rate else summary$selected_base_rate
  stopifnot(nrow(summary) == 1L, is.finite(expense), expense >= 0, expense < 1,
            p$max_combined_ratio > expense,
            is.null(p$min_combined_ratio) || p$min_combined_ratio >= expense,
            is.finite(rate), rate > 0)
  year <- as.integer(bc$parameters$evaluation_year)
  calendar <- pc$parameters$first_calendar_year + year - 1L
  stopifnot(identical(year, 5L), is.finite(calendar))
  list(class_id = cc$parameters$class_id, class_type = expected_type, roster = roster,
       baseline_date = as.character(summary$valuation_date),
       scoring_year = year, effective_date = sprintf("%04d-01-01", calendar),
       expiration_date = sprintf("%04d-12-31", calendar),
       expense_ratio = expense, incumbent_base_rate = rate,
       scoring_db = file.path(base, "data", "year5_features.sqlite"),
       incumbent_model = file.path(base, "old_work", "model", "incumbent", "incumbent_ols_model.rds"),
       incumbent_helper = file.path(base, "old_work", "model", "R", "incumbent_scoring_functions.R"),
       truth_path = file.path(base, "private", "year5_evaluation_truth.rds"),
       class_folder = class, sql = file.path(run$root, "04_class_evaluation", "sql"),
       submissions = file.path(run$directory, "submissions"),
       reference = file.path(run$directory, "intermediate", "reference.rds"),
       validated = file.path(run$directory, "intermediate", "validated_submissions.rds"),
       report = file.path(run$directory, "evaluation_results.xlsx"))
}

evaluation_checks <- function(run, step) {
  path <- file.path(run$directory, "validation.csv")
  rows <- if (file.exists(path)) read.csv(path, colClasses = "character") else NULL
  if (!is.null(rows)) rows <- rows[rows$step != step, , drop = FALSE]
  function(ok, label, expected = "TRUE", actual = isTRUE(ok)) {
    rows <<- rbind(rows, data.frame(step = step, check = label,
      expected = as.character(expected), actual = as.character(actual),
      status = if (isTRUE(ok)) "PASS" else "FAIL"))
    write.csv(rows, path, row.names = FALSE)
    if (!isTRUE(ok)) {
      record_step(run, paste0(step, ".R"), "FAIL", label)
      stop(label, ". Review ", path, call. = FALSE)
    }
    invisible(TRUE)
  }
}

source_hashes <- function(ctx) {
  paths <- c(ctx$scoring_db, ctx$incumbent_model, ctx$incumbent_helper)
  stopifnot(all(file.exists(paths)))
  unname(tools::md5sum(paths))
}

submission_paths <- function(ctx) {
  sort(list.files(ctx$submissions, pattern = "\\.csv$", full.names = TRUE,
                  ignore.case = TRUE), method = "radix")
}

read_reference <- function(ctx) {
  if (!file.exists(ctx$reference)) stop("Run 01_prepare_reference.R first.", call. = FALSE)
  obj <- readRDS(ctx$reference)
  stopifnot(identical(obj$source_hashes, source_hashes(ctx)),
            identical(obj$scoring_year, ctx$scoring_year),
            identical(obj$incumbent_base_rate, ctx$incumbent_base_rate),
            nrow(obj$reference) > 0L, !anyNA(obj$reference),
            !anyDuplicated(obj$reference$vehicle_id),
            all(obj$reference$policy_year == ctx$scoring_year))
  obj$reference
}

# Access outcomes only after every submitted price has passed validation.
read_truth <- function(ctx, ref) {
  t <- readRDS(ctx$truth_path)
  required <- c("vehicle_id", "policy_id", "account_id", "policy_year",
                "earned_exposure", "claim_count", "ultimate_loss")
  stopifnot(all(required %in% names(t)), !anyNA(t[required]),
            nrow(t) == nrow(ref), !anyDuplicated(t$vehicle_id))
  idx <- match(ref$vehicle_id, t$vehicle_id)
  stopifnot(!anyNA(idx), all(t$policy_id[idx] == ref$policy_id),
            all(t$account_id[idx] == ref$account_id), all(t$policy_year[idx] == ctx$scoring_year))
  t <- t[idx, required, drop = FALSE]
  stopifnot(all(is.finite(t$earned_exposure) & t$earned_exposure > 0 & t$earned_exposure <= 1),
            all(is.finite(t$ultimate_loss) & t$ultimate_loss >= 0),
            all(is.finite(t$claim_count) & t$claim_count >= 0 & t$claim_count == trunc(t$claim_count)),
            sum(t$ultimate_loss) > 0)
  t
}
