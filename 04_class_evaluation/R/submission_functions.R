validate_one_submission <- function(path, ref, warn_price_below = 10, warn_price_above = 10000) {
  group <- tools::file_path_sans_ext(basename(path))
  submitted <- if (!file.exists(path)) simpleError("Missing submission file") else tryCatch(
    read.csv(path, colClasses = "character", check.names = FALSE,
             stringsAsFactors = FALSE, na.strings = c("", "NA"),
             fileEncoding = "UTF-8-BOM", fill = FALSE, row.names = NULL),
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
  stopifnot(length(aligned) == nrow(ref), all(is.finite(aligned) & aligned > 0))
  report$status <- "PASS"
  list(report = report, premium = aligned)
}

coalesce_char <- function(x) {
  x[is.na(x)] <- ""
  x
}

