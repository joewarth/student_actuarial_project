# Validate the complete class submission set before accessing actual outcomes.
source("evaluation/R/00_config.R")
source(file.path(evaluation_dir, "R", "submission_functions.R"))

writeLines("INCOMPLETE", status_path)
ref <- read_reference()$reference
paths <- submission_paths()
check(length(paths) > 0L, paste("No submission CSV files found in", submission_dir))
groups <- submission_names(paths)
check(!anyDuplicated(tolower(groups)) && !any(tolower(groups) == "incumbent") &&
        all(nzchar(groups)), "Submission filenames must be unique and cannot be incumbent.csv.")

expected <- if (submission_mode == "mock") sprintf("mock_group_%02d", 1:15) else expected_live_groups
scope_error <- ""
if (!is.null(expected) && !setequal(groups, expected)) {
  scope_error <- paste0("Missing files: ", paste(setdiff(expected, groups), collapse = ", "),
                        " | Unexpected files: ", paste(setdiff(groups, expected), collapse = ", "))
}

prices <- matrix(NA_real_, nrow(ref), length(groups) + 1L,
                 dimnames = list(NULL, c("incumbent", groups)))
prices[, "incumbent"] <- ref$incumbent_premium
reports <- vector("list", length(paths))
for (j in seq_along(paths)) {
  result <- validate_one_submission(paths[j], ref)
  reports[[j]] <- result$report
  if (!is.null(result$premium)) prices[, groups[j]] <- result$premium
  cat(result$report$status, "|", groups[j], "|", result$report$submitted_rows,
      "rows", if (nzchar(result$report$diagnostic_warning)) paste("|", result$report$diagnostic_warning),
      if (nzchar(result$report$failure_reason)) paste("|", result$report$failure_reason), "\n")
}
report <- do.call(rbind, reports)
write.csv(report, file.path(output_dir, "submission_validation.csv"), row.names = FALSE, na = "")
writeLines(if (nzchar(scope_error)) scope_error else "Submission roster matches the configured scope.",
           file.path(output_dir, "submission_roster_check.txt"))

# Strict by default: no ranking until every expected file and key passes.
check(!nzchar(scope_error), scope_error)
check(all(report$status == "PASS"),
      "At least one submission failed. See submission_validation.csv; correct all files and rerun.")
check(!anyNA(prices) && all(is.finite(prices) & prices > 0),
      "Validated price matrix contains invalid values.")

saveRDS(list(mode = submission_mode, filenames = basename(paths),
             submission_md5 = unname(tools::md5sum(paths)),
             reference_md5 = unname(tools::md5sum(reference_path)),
             expected_live_groups = expected_live_groups, prices = prices),
        validated_path)
writeLines("PASSED", status_path)
cat("\n============================================================\n")
cat("ALL SUBMISSIONS VALIDATED\n")
cat("============================================================\n")
cat("Mode:", submission_mode, "| Group submissions:", length(groups),
    "| Vehicle terms per group:", format(nrow(ref), big.mark = ","), "\n")
cat("Incumbent also included in the price matrix.\n")
cat("No private outcomes accessed.\n")
