# Validate submissions and align every quote to the prospective key universe.
# This step never opens the private Year 5 outcomes.
source("workflow.R")
source("04_class_evaluation/functions.R")
source("04_class_evaluation/R/submission_functions.R")
run <- load_run("04_class_evaluation")
p <- run$parameters
ctx <- evaluation_inputs(run)
step <- "02_validate_submissions"
check <- evaluation_checks(run, step)

unlink(ctx$validated)
ref <- read_reference(ctx)
paths <- submission_paths(ctx)
expected <- paste0(ctx$roster, ".csv")
before <- unname(tools::md5sum(paths))
prices <- matrix(NA_real_, nrow(ref), length(ctx$roster) + 1L,
                 dimnames = list(NULL, c("incumbent", ctx$roster)))
prices[, "incumbent"] <- ref$incumbent_premium

# Record a row for every expected file, including missing files, and flag extras.
files <- c(expected, setdiff(basename(paths), expected))
reports <- vector("list", length(files))
for (i in seq_along(files)) {
  filename <- files[i]
  group <- tools::file_path_sans_ext(filename)
  result <- validate_one_submission(file.path(ctx$submissions, filename), ref,
                                    p$warn_price_below, p$warn_price_above)
  report <- result$report
  if (!filename %in% basename(paths)) {
    report$status <- "FAIL"
    report$failure_reason <- "Missing required submission file"
  } else if (!filename %in% expected) {
    report$status <- "FAIL"
    report$failure_reason <- "Unexpected group filename"
  } else if (!is.null(result$premium)) {
    prices[, group] <- result$premium
  }
  reports[[i]] <- report
}
report <- do.call(rbind, reports)
write.csv(report, file.path(run$directory, "submission_validation.csv"), row.names = FALSE, na = "")
check(setequal(basename(paths), expected), "Submission filenames match the finalized class roster",
      paste(expected, collapse = "; "), paste(basename(paths), collapse = "; "))
check(all(report$status == "PASS"), "Every submission passed key, count and premium checks",
      length(expected), sum(report$status == "PASS"))
check(identical(before, unname(tools::md5sum(paths))) &&
        identical(paths, submission_paths(ctx)), "Submission set did not change during validation")
check(!anyNA(prices) && all(is.finite(prices) & prices > 0),
      "Every evaluation observation has a valid quote from every rating plan")

saveRDS(list(reference_md5 = unname(tools::md5sum(ctx$reference)),
             filenames = basename(paths), hashes = before, prices = prices), ctx$validated)
record_step(run, paste0(step, ".R"), "PASS")
message("Validated ", nrow(ref), " vehicle quotes for each of ", length(ctx$roster), " groups.")
message("Detailed checks: ", file.path(run$directory, "submission_validation.csv"))
