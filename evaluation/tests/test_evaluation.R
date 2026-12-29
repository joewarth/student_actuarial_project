# Small, independent fixture. No actual student database, model or hidden data.
# Run from the repository root:
# Rscript.exe evaluation/tests/test_evaluation.R
source("evaluation/R/00_config.R")
source(file.path(evaluation_dir, "R", "submission_functions.R"))
source(file.path(evaluation_dir, "R", "gini_functions.R"))
source(file.path(evaluation_dir, "R", "market_functions.R"))
source(file.path(evaluation_dir, "R", "report_functions.R"))

ref <- data.frame(policy_id = rep(paste0("P", 1:4), each = 2),
                  vehicle_id = paste0("V", 1:8),
                  account_id = rep(paste0("A", 1:4), each = 2),
                  policy_year = rep(5L, 8),
                  incumbent_premium = rep(70, 8))
truth <- ref[c("policy_id", "vehicle_id", "account_id", "policy_year")]
truth$earned_exposure <- c(1, 1, .5, 1, 1, 1, 1, 1)
truth$ultimate_loss <- rep(c(80, 0), 4)
truth$claim_count <- rep(c(1, 0), 4)

valid <- data.frame(policy_id = rev(ref$policy_id), vehicle_id = rev(ref$vehicle_id),
                    prediction = rev(seq(100, 107)))
temp <- tempfile(fileext = ".csv")
write.csv(valid, temp, row.names = FALSE)
v <- validate_one_submission(temp, ref)
stopifnot(v$report$status == "PASS", identical(v$premium, as.numeric(100:107)))

# Missing key, incorrect policy, duplicated vehicle, missing/nonpositive prices.
bad <- valid
bad$policy_id[1] <- "Wrong"
bad$vehicle_id[2] <- bad$vehicle_id[3]
bad$prediction[3] <- NA
bad$prediction[4] <- -1
write.csv(bad, temp, row.names = FALSE, na = "")
v <- validate_one_submission(temp, ref)
stopifnot(v$report$status == "FAIL", v$report$missing_keys > 0,
          v$report$unexpected_keys > 0, v$report$duplicate_vehicle_rows > 0,
          v$report$invalid_predictions == 2)
write.csv(valid[-1, ], temp, row.names = FALSE)
stopifnot(validate_one_submission(temp, ref)$report$missing_keys == 1L)
unlink(temp)

# A better model than a flat-priced incumbent: check absolute and pairwise
# direction, plus the mini-max column-max ranking.
g <- gini_competition(c(0, 2), c(1, 1),
                      cbind(incumbent = c(10, 10), challenger = c(1, 2)), FALSE)
stopifnot(abs(g$pairwise["challenger", "incumbent"] - .5) < 1e-12,
          g$leaderboard$minimax_rank[g$leaderboard$model == "challenger"] == 1L,
          g$leaderboard$absolute_rank[g$leaderboard$model == "challenger"] == 1L)

# $1 lowballer wins every policy first, so legitimate groups must not be
# removed for temporarily zero market share. The expensive group is removed
# next. A and B survive with policy-level wins of their own.
prices <- cbind(lowball = rep(1, 8), overpriced = rep(1000, 8),
                A = c(40, 80, 60, 60, 80, 80, 80, 80),
                B = c(80, 80, 80, 80, 60, 60, 60, 60))
m <- aggregate_market(ref, truth, prices, seed = 123L)
r <- run_market_competition(m, .25, 1.10, .01, progress = FALSE)
stopifnot(r$rounds == 3L,
          identical(as.character(r$eliminated$model), c("lowball", "overpriced")),
          identical(as.character(r$eliminated$elimination_category),
                    c("Prices Too Low", "Prices Too High")),
          all(r$final$policy_count == 2L), all(r$final$combined_ratio < 1.10),
          sum(r$final$ultimate_loss) == sum(truth$ultimate_loss),
          sum(r$final$written_premium) == 480,
          sum(r$final$earned_premium) == 450,
          m$models[r$final_winner[1]] == "A")
# Tie priorities remain fixed when an unrelated overpriced competitor leaves.
tie_prices <- cbind(A = rep(100, 8), B = rep(100, 8), overpriced = rep(1000, 8))
tie_market <- aggregate_market(ref, truth, tie_prices, 456L)
stopifnot(identical(simulate_round(tie_market, 1:3, .25)$winner,
                    simulate_round(tie_market, 1:2, .25)$winner))
# No remaining viable competitor means no fabricated zero-share winner.
none <- aggregate_market(ref, truth, prices[, "lowball", drop = FALSE], 1L)
none <- run_market_competition(none, .25, 1.10, .01, progress = FALSE)
stopifnot(nrow(none$final) == 0L, is.null(none$final_winner), nrow(none$eliminated) == 1L)
# Optional floor removes a credible book below the configured CR floor.
floor_stats <- data.frame(model = c("A", "B"), policy_count = c(2, 2),
                          market_share = c(.5, .5), combined_ratio = c(.60, .95),
                          mean_policy_quote_full_market = c(100, 100))
decision <- choose_elimination(floor_stats, 1.10, .01, .85)
stopifnot(decision$index == 1L, decision$category == "Prices Too High",
          is.null(choose_elimination(floor_stats, 1.10, .01, NULL)))
stopifnot(length(fmt_pct(numeric(0))) == 0L, length(fmt_dollars(numeric(0))) == 0L,
          grepl("No competitors", html_table(data.frame(model = character()))))
cat("PASS | Submission integrity, Gini orientation, policy quote allocation, short exposure,",
    "extreme price elimination, stable ties, optional floor, empty final market and report formatting.\n")
