# Shared evaluation helpers. Only read private outcomes when explicitly calling
# join_evaluation_truth() from the Gini or market evaluation stage.

submission_paths <- function() {
  sort(list.files(submission_dir, pattern = "\\.csv$", full.names = TRUE,
                  ignore.case = TRUE), method = "radix")
}
submission_names <- function(paths) tools::file_path_sans_ext(basename(paths))

read_reference <- function() {
  check(file.exists(reference_path), "Run 01_prepare_evaluation.R first.")
  obj <- readRDS(reference_path)
  check(identical(as.integer(obj$scoring_year), as.integer(scoring_year)) &&
          isTRUE(all.equal(obj$incumbent_base_rate, incumbent_base_rate)),
        "Evaluation settings changed; rerun 01_prepare_evaluation.R.")
  if (file.exists(incumbent_path)) {
    check(identical(obj$source_model_md5, unname(tools::md5sum(incumbent_path))),
          "The staged incumbent changed; rerun 01_prepare_evaluation.R.")
  }
  ref <- obj$reference
  check(nrow(ref) > 0 && all(c("policy_id", "vehicle_id", "account_id",
                             "policy_year", "incumbent_premium") %in% names(ref)) &&
          !anyNA(ref) && !anyDuplicated(ref$vehicle_id) &&
          all(ref$policy_year == scoring_year),
        "Invalid evaluation reference.")
  obj
}

validate_one_submission <- function(path, ref) {
  group <- tools::file_path_sans_ext(basename(path))
  submitted <- tryCatch(
    read.csv(path, colClasses = "character", check.names = FALSE,
             stringsAsFactors = FALSE, na.strings = c("", "NA"),
             fileEncoding = "UTF-8-BOM", fill = FALSE),
    error = function(e) e
  )
  report <- data.frame(
    model = group, status = "FAIL", expected_rows = nrow(ref), submitted_rows = NA_integer_,
    missing_keys = NA_integer_, unexpected_keys = NA_integer_, duplicate_vehicle_rows = NA_integer_,
    missing_predictions = NA_integer_, invalid_predictions = NA_integer_,
    min_premium = NA_real_, mean_premium = NA_real_, max_premium = NA_real_,
    low_price_count = NA_integer_, high_price_count = NA_integer_,
    constant_prices = NA, rounded_price_count = NA_integer_,
    diagnostic_warning = "", failure_reason = "",
    stringsAsFactors = FALSE
  )
  if (inherits(submitted, "error")) {
    report$failure_reason <- paste("Unreadable CSV:", conditionMessage(submitted))
    return(list(report = report, premium = NULL))
  }
  report$submitted_rows <- nrow(submitted)
  required <- c("policy_id", "vehicle_id", "prediction")
  if (length(names(submitted)) != length(required) ||
      !setequal(names(submitted), required)) {
    report$failure_reason <- "CSV must contain exactly policy_id, vehicle_id, prediction."
    return(list(report = report, premium = NULL))
  }

  i <- match(submitted$vehicle_id, ref$vehicle_id)
  good_key <- !is.na(i) & !is.na(submitted$vehicle_id) &
    !is.na(submitted$policy_id) & submitted$policy_id == ref$policy_id[i]
  report$missing_keys <- length(setdiff(ref$vehicle_id, submitted$vehicle_id[good_key]))
  report$unexpected_keys <- sum(!good_key)
  report$duplicate_vehicle_rows <- sum(duplicated(submitted$vehicle_id))
  raw <- suppressWarnings(as.numeric(submitted$prediction))
  cent <- round(raw * 100)
  # Sub-cent positive values that round to zero are not valid quoted premiums.
  bad_price <- !is.finite(raw) | raw <= 0 | !is.finite(cent) | cent <= 0
  report$missing_predictions <- sum(is.na(submitted$prediction) |
                                     trimws(coalesce_char(submitted$prediction)) == "")
  report$invalid_predictions <- sum(bad_price)
  valid_price <- cent[!bad_price] / 100
  if (length(valid_price)) {
    report$min_premium <- min(valid_price)
    report$mean_premium <- mean(valid_price)
    report$max_premium <- max(valid_price)
    report$low_price_count <- sum(valid_price < warn_price_below)
    report$high_price_count <- sum(valid_price > warn_price_above)
    report$constant_prices <- length(unique(valid_price)) == 1L
    report$rounded_price_count <- sum(abs(raw[!bad_price] - valid_price) > 1e-7)
  }
  warnings <- c(
    if (isTRUE(report$constant_prices)) "Constant prices",
    if (!is.na(report$low_price_count) && report$low_price_count > 0L) "Unusually low prices",
    if (!is.na(report$high_price_count) && report$high_price_count > 0L) "Unusually high prices",
    if (!is.na(report$rounded_price_count) && report$rounded_price_count > 0L) "Prices rounded to cents"
  )
  report$diagnostic_warning <- paste(warnings, collapse = "; ")
  reasons <- c(
    if (nrow(submitted) != nrow(ref)) "Incorrect row count",
    if (report$missing_keys > 0L) "Missing expected keys",
    if (report$unexpected_keys > 0L) "Unknown or mismatched keys",
    if (report$duplicate_vehicle_rows > 0L) "Duplicate vehicle IDs",
    if (report$invalid_predictions > 0L) "Missing, nonnumeric, nonfinite, or nonpositive rounded prices"
  )
  # Exact integer cent arithmetic is safe only up to 2^53 in R doubles.
  # This is a numerical integrity safeguard, not a commercial price limit.
  if (length(valid_price) && (!is.finite(sum(cent[!bad_price])) ||
                             sum(cent[!bad_price]) > 2^53)) {
    reasons <- c(reasons, "Portfolio quote cents exceed exact numerical range")
  }
  if (length(reasons)) {
    report$failure_reason <- paste(reasons, collapse = "; ")
    return(list(report = report, premium = NULL))
  }
  aligned <- raw[match(ref$vehicle_id, submitted$vehicle_id)]
  aligned <- round(aligned * 100) / 100
  check(length(aligned) == nrow(ref) && all(is.finite(aligned) & aligned > 0),
        paste("Internal alignment failure:", group))
  report$status <- "PASS"
  list(report = report, premium = aligned)
}

coalesce_char <- function(x) {
  x[is.na(x)] <- ""
  x
}

# Load and verify a previous complete validation run. Stale files or changed
# settings must be revalidated; the Gini and market scripts never silently
# score an incomplete or superseded set of submissions.
load_validated <- function() {
  check(file.exists(validated_path) && file.exists(status_path) &&
          identical(readLines(status_path, n = 1L, warn = FALSE), "PASSED"),
        "Run 03_validate_submissions.R successfully before evaluating.")
  val <- readRDS(validated_path)
  paths <- submission_paths()
  check(identical(val$mode, submission_mode) &&
          identical(val$filenames, basename(paths)) &&
          identical(val$submission_md5, unname(tools::md5sum(paths))) &&
          identical(val$reference_md5, unname(tools::md5sum(reference_path))),
        "Submission files or reference changed; rerun submission validation.")
  check(identical(val$expected_live_groups, expected_live_groups),
        "Expected group configuration changed; rerun validation.")
  ref <- read_reference()$reference
  check(identical(dim(val$prices), c(nrow(ref), length(paths) + 1L)) &&
          identical(colnames(val$prices), c("incumbent", submission_names(paths))) &&
          all(is.finite(val$prices) & val$prices > 0),
        "Validated price matrix is corrupt or incomplete.")
  list(reference = ref, prices = val$prices)
}

join_evaluation_truth <- function(ref) {
  # Only instructor-side Gini and market scripts may use this private file.
  truth_path <- file.path("student_data", "data", "private", "year5_evaluation_truth.rds")
  check(file.exists(truth_path), "The instructor-only Year 5 outcome file is missing.")
  t <- readRDS(truth_path)
  required <- c("vehicle_id", "policy_id", "account_id", "policy_year",
                "earned_exposure", "claim_count", "ultimate_loss")
  check(all(required %in% names(t)) && !anyNA(t[required]) &&
          nrow(t) == nrow(ref) && !anyDuplicated(t$vehicle_id),
        "Private Year 5 truth is incomplete or has invalid keys.")
  idx <- match(ref$vehicle_id, t$vehicle_id)
  check(!anyNA(idx) &&
          all(t$policy_id[idx] == ref$policy_id) &&
          all(t$account_id[idx] == ref$account_id) &&
          all(t$policy_year[idx] == scoring_year),
        "Private evaluation outcomes do not match the prospective key universe.")
  t <- t[idx, required, drop = FALSE]
  check(all(is.finite(t$earned_exposure) & t$earned_exposure > 0 & t$earned_exposure <= 1) &&
          all(is.finite(t$ultimate_loss) & t$ultimate_loss >= 0) &&
          all(is.finite(t$claim_count) & t$claim_count >= 0 & t$claim_count == trunc(t$claim_count)) &&
          sum(t$ultimate_loss) > 0,
        "Invalid actual Year 5 losses, claim counts, or exposures.")
  t
}
