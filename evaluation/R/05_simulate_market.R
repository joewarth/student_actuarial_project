# Policy-level market competition. This stage can be rerun independently after
# changing market thresholds; no Gini refit or recalculation is required.
source("evaluation/R/00_config.R")
source(file.path(evaluation_dir, "R", "submission_functions.R"))
source(file.path(evaluation_dir, "R", "market_functions.R"))
source(file.path(evaluation_dir, "R", "report_functions.R"))

data <- load_validated()
truth <- join_evaluation_truth(data$reference)
eligible <- if (include_incumbent_in_market) colnames(data$prices) else
  setdiff(colnames(data$prices), "incumbent")
check(length(eligible) > 0L, "No market competitors.")
market <- aggregate_market(data$reference, truth,
                           data$prices[, eligible, drop = FALSE], tie_seed)
result <- run_market_competition(market, expense_ratio, max_combined_ratio,
                                 min_market_share, min_combined_ratio)
final <- result$final
removed <- result$eliminated
low <- removed[removed$elimination_category == "Prices Too Low", , drop = FALSE]
high <- removed[removed$elimination_category == "Prices Too High", , drop = FALSE]
low <- low[order(low$category_rank), , drop = FALSE]
high <- high[order(high$category_rank), , drop = FALSE]

write.csv(result$history, file.path(output_dir, "market_round_history.csv"), row.names = FALSE, na = "")
write.csv(final, file.path(output_dir, "market_leaderboard.csv"), row.names = FALSE, na = "")
write.csv(low, file.path(output_dir, "market_prices_too_low.csv"), row.names = FALSE, na = "")
write.csv(high, file.path(output_dir, "market_prices_too_high.csv"), row.names = FALSE, na = "")
write.csv(removed, file.path(output_dir, "market_eliminations.csv"), row.names = FALSE, na = "")
for (field in c("market_share_rank", "combined_ratio_rank", "written_premium_rank")) {
  ranked <- final[order(final[[field]], final$model), , drop = FALSE]
  write.csv(ranked, file.path(output_dir, paste0("market_", sub("_rank$", "", field), "_ranking.csv")),
            row.names = FALSE, na = "")
}
# Audit file: assignment of every policy in the final surviving market.
# If all competitors are eliminated there is deliberately no final assignment.
if (length(result$final_winner)) {
  assignment <- data.frame(policy_id = market$policy_id,
                           model = market$models[result$final_winner])
} else {
  assignment <- data.frame(policy_id = character(), model = character())
}
write.csv(assignment, file.path(output_dir, "market_final_policy_assignments.csv"), row.names = FALSE)

summary <- data.frame(mode = submission_mode, include_incumbent = include_incumbent_in_market,
                      initial_competitors = length(eligible), rounds = result$rounds,
                      surviving_competitors = nrow(final), prices_too_low = nrow(low),
                      prices_too_high = nrow(high), market_policies = length(market$policy_id),
                      market_vehicles = sum(market$vehicles),
                      expense_ratio = expense_ratio, max_combined_ratio = max_combined_ratio,
                      min_combined_ratio = if (is.null(min_combined_ratio)) NA_real_ else min_combined_ratio,
                      min_market_share = min_market_share, tie_seed = tie_seed)
write.csv(summary, file.path(output_dir, "market_competition_summary.csv"), row.names = FALSE, na = "")

# Printable exhibit. Eliminated competitors are ranked only within their
# own category by removal order; no fictional survivor rank is assigned.
show_final <- data.frame(
  Model = final$model, Policies = fmt_num(final$policy_count),
  "Market share" = fmt_pct(final$market_share),
  "Share rank" = final$market_share_rank,
  "Written premium" = fmt_dollars(final$written_premium),
  "Premium rank" = final$written_premium_rank,
  "Earned premium" = fmt_dollars(final$earned_premium),
  "Combined ratio" = fmt_pct(final$combined_ratio),
  "CR rank" = final$combined_ratio_rank,
  check.names = FALSE
)
show_removed <- function(tab) {
  data.frame("Removal rank" = tab$category_rank, Model = tab$model, Round = tab$round,
             Policies = fmt_num(tab$policy_count), "Market share" = fmt_pct(tab$market_share),
             "Written premium" = fmt_dollars(tab$written_premium),
             "Combined ratio" = fmt_pct(tab$combined_ratio),
             Reason = tab$elimination_reason, check.names = FALSE)
}
show_rounds <- data.frame(Round = removed$round, Model = removed$model,
                          Category = removed$elimination_category,
                          "Market share" = fmt_pct(removed$market_share),
                          "Combined ratio" = fmt_pct(removed$combined_ratio),
                          Reason = removed$elimination_reason, check.names = FALSE)
tops <- if (nrow(final)) rbind(
  data.frame(Metric = "Market share", Model = final$model[final$market_share_rank == 1],
             Result = fmt_pct(final$market_share[final$market_share_rank == 1])),
  data.frame(Metric = "Combined ratio", Model = final$model[final$combined_ratio_rank == 1],
             Result = fmt_pct(final$combined_ratio[final$combined_ratio_rank == 1])),
  data.frame(Metric = "Written premium", Model = final$model[final$written_premium_rank == 1],
             Result = fmt_dollars(final$written_premium[final$written_premium_rank == 1]))
) else data.frame(Metric = character(), Model = character(), Result = character())

write_report(file.path(output_dir, "market_report.html"), "Simulated market competition",
             paste0(toupper(submission_mode), " submissions | Year 5 | ",
                    fmt_num(length(market$policy_id)), " policies | ", length(eligible),
                    " initial competitors | ", result$rounds, " rounds"),
             c(section("Market viability rules",
                       paste0("<p>Maximum combined ratio: ", fmt_pct(max_combined_ratio),
                              " · Minimum policy market share: ", fmt_pct(min_market_share),
                              " · Minimum combined ratio: ",
                              if (is.null(min_combined_ratio)) "Disabled" else fmt_pct(min_combined_ratio),
                              " · Expense ratio: ", fmt_pct(expense_ratio),
                              " · Incumbent participates: ", if (include_incumbent_in_market) "Yes" else "No",
                              "</p><p>Lowest total policy quote wins all vehicles. Written premium is gross annual quote; earned premium reflects actual covered car-years. ",
                              "Combined ratio includes ultimate losses and expenses as a share of earned premium.</p>")),
               section("Market winners", html_table(tops, "No viable competitors remained.")),
               section("Ranked competitors", html_table(show_final, "No viable competitors remained.")),
               section("Prices Too Low", html_table(show_removed(low))),
               section("Prices Too High", html_table(show_removed(high))),
               section("Elimination sequence",
                       paste0("<p>First removed appears first. Full results for every active plan in every round are in market_round_history.csv.</p>",
                              html_table(show_rounds, "No eliminations.")))))
cat("\n============================================================\n")
cat("POLICY-LEVEL MARKET COMPETITION COMPLETE\n")
cat("============================================================\n")
print(summary, row.names = FALSE)
if (nrow(final)) {
  print(final[c("model", "policy_count", "market_share", "combined_ratio",
                "written_premium", "earned_premium", "market_share_rank",
                "combined_ratio_rank", "written_premium_rank")], row.names = FALSE)
} else cat("No viable market participants; no final rankings assigned.\n")
cat("Reports:", normalizePath(output_dir, winslash = "/"), "\n")
