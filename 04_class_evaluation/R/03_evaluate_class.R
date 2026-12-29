# Evaluate the approved submissions using private Year 5 ultimate outcomes.
# Save one report and finalize only after all checks have passed.
library(openxlsx)

source("workflow.R")
source("04_class_evaluation/functions.R")
source("04_class_evaluation/R/gini_functions.R")
source("04_class_evaluation/R/market_functions.R")
source("04_class_evaluation/R/report_functions.R")
run <- load_run("04_class_evaluation")
p <- run$parameters
ctx <- evaluation_inputs(run)
step <- "03_evaluate_class"
check <- evaluation_checks(run, step)

check(file.exists(ctx$validated), "Validated submissions exist; run step 02 first")
val <- readRDS(ctx$validated)
paths <- submission_paths(ctx)
check(identical(val$filenames, basename(paths)) &&
        identical(val$hashes, unname(tools::md5sum(paths))) &&
        identical(val$reference_md5, unname(tools::md5sum(ctx$reference))),
      "Submission files and reference are unchanged since validation")
ref <- read_reference(ctx)
prices <- val$prices
check(setequal(val$filenames, paste0(ctx$roster, ".csv")) &&
        identical(colnames(prices), c("incumbent", ctx$roster)) &&
        identical(dim(prices), c(nrow(ref), length(ctx$roster) + 1L)) &&
        identical(as.numeric(prices[, "incumbent"]), as.numeric(ref$incumbent_premium)) &&
        !anyNA(prices) && all(is.finite(prices) & prices > 0),
      "Price matrix reconciles to every expected group and vehicle")
prior <- read.csv(file.path(run$directory, "validation.csv"))
check(!any(prior$status == "FAIL"), "All earlier structural checks passed")

# The private evaluation outcomes are accessed for the first time here.
truth <- tryCatch(read_truth(ctx, ref), error = function(e) e)
check(!inherits(truth, "error"), "Actual Year 5 outcomes match the prospective key universe")
gini <- gini_competition(truth$ultimate_loss, truth$earned_exposure, prices, progress = FALSE)
pairwise <- gini$pairwise
check(all(is.na(diag(pairwise))) &&
        all(is.finite(pairwise[row(pairwise) != col(pairwise)])) &&
        all(abs(pairwise[!is.na(pairwise)]) <= 1 + 1e-10),
      "Every off-diagonal ordered Gini is finite and within its mathematical bounds")
check(nrow(gini$leaderboard) == ncol(prices) &&
        sum(gini$leaderboard$model == "incumbent") == 1L,
      "All competitors and incumbent ranked")

eligible <- if (p$include_incumbent_in_market) colnames(prices) else setdiff(colnames(prices), "incumbent")
market <- aggregate_market(ref, truth, prices[, eligible, drop = FALSE], p$tie_seed)
result <- run_market_competition(market, ctx$expense_ratio, p$max_combined_ratio,
                                 p$min_market_share, p$min_combined_ratio, progress = FALSE)
check(nrow(result$final) + nrow(result$eliminated) == length(eligible),
      "Every market competitor survives or is eliminated exactly once")
check(all(result$final$combined_ratio <= p$max_combined_ratio) &&
        all(result$final$market_share >= p$min_market_share) &&
        (is.null(p$min_combined_ratio) || all(result$final$combined_ratio >= p$min_combined_ratio)),
      "All market survivors meet configured viability criteria")

write_evaluation_report(ctx$report, run, ctx, truth, gini, market, result)
check(file.exists(ctx$report), "Final evaluation workbook saved")
record_step(run, paste0(step, ".R"), "PASS",
            paste(ctx$class_id, p$submission_mode, length(ctx$roster), "groups;",
                  nrow(result$final), "market survivors; truth MD5", unname(tools::md5sum(ctx$truth_path))))
required <- c("evaluation_results.xlsx", "submission_validation.csv", "validation.csv",
              file.path("submissions", paste0(ctx$roster, ".csv")))
# Original submissions, settings and report remain; these large intermediates
# are reproducible and do not belong in the finalized release.
unlink(file.path(run$directory, "intermediate"), recursive = TRUE)
finalize_run(run, required, TRUE)
message("Class evaluation finalized: ", ctx$report)
