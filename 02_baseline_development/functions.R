# Instructor-only helpers shared by the remaining baseline steps.

# Persist a check immediately, using the same validation columns as steps 01-02.
baseline_checks <- function(run, step) {
  path <- file.path(run$directory, "validation.csv")
  rows <- read.csv(path, colClasses = "character", check.names = FALSE)
  rows <- rows[rows$step != step, , drop = FALSE]
  function(ok, label, expected = "TRUE", actual = isTRUE(ok), purpose = label) {
    rows <<- rbind(rows, data.frame(
      step = step, check = label, expected = as.character(expected),
      actual = as.character(actual), status = if (isTRUE(ok)) "PASS" else "FAIL",
      purpose = purpose, stringsAsFactors = FALSE
    ))
    write.csv(rows, path, row.names = FALSE, na = "")
    if (!isTRUE(ok)) {
      record_step(run, paste0(step, ".R"), "FAIL", label)
      stop(label, ": expected ", expected, "; actual ", actual,
           ". Review ", path, call. = FALSE)
    }
    invisible(TRUE)
  }
}

# Run a student reference script in its own environment, from old_work.
# The instructor-only database override keeps the distributed code portable.
run_reference <- function(run, script) {
  old <- setwd(file.path(run$directory, "old_work"))
  on.exit(setwd(old), add = TRUE)
  settings <- options(course.history_database = file.path(run$directory, "data", "baseline.sqlite"),
                      course.current_base_rate = run$parameters$current_base_rate)
  on.exit(options(settings), add = TRUE)
  tryCatch(source(script, local = new.env(parent = globalenv())),
           error = function(e) {
             record_step(run, script, "FAIL", conditionMessage(e))
             stop("Reference script failed: ", script, ": ", conditionMessage(e), call. = FALSE)
           })
}

# Compare the actual pasted workbook values to their generating CSVs.
# Dates are Excel dates; numbers are compared at appropriate precision.
compare_paste <- function(workbook, csv, range, n_numeric, tolerance = .02) {
  if (!file.exists(csv)) return(FALSE)
  expected <- read.csv(csv, check.names = FALSE, stringsAsFactors = FALSE)
  actual <- readxl::read_excel(workbook, sheet = "Data", range = range,
                              col_names = FALSE,
                              col_types = c("text", "date", rep("numeric", n_numeric)))
  if (!identical(dim(actual), dim(expected))) return(FALSE)
  if (anyNA(actual[[1]]) || anyNA(actual[[2]]) ||
      !all(actual[[1]] == expected[[1]]) ||
      !all(format(as.Date(actual[[2]]), "%Y-%m-%d") == expected[[2]])) return(FALSE)
  x <- as.matrix(actual[, -(1:2)])
  y <- as.matrix(expected[, -(1:2)])
  if (!all(is.na(x) == is.na(y))) return(FALSE)
  present <- !is.na(y)
  all(is.finite(x[present])) && all(abs(x[present] - y[present]) <= tolerance)
}

paste_inputs <- function(run) {
  old_work <- file.path(run$directory, "old_work")
  out <- file.path(old_work, "indications", "output")
  list(
    workbook = file.path(old_work, "indications", "workbooks", "indication_baseline.xlsx"),
    loss = file.path(out, "incurred_loss_triangle.csv"),
    count = file.path(out, "claim_count_triangle.csv"),
    valuation = file.path(out, "loss_valuation_summary.csv"),
    premium = file.path(out, "incumbent_premium_experience.csv")
  )
}
