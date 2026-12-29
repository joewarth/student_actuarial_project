# Final model discrimination competition, independent of the market rules.
source("evaluation/R/00_config.R")
source(file.path(evaluation_dir, "R", "submission_functions.R"))
source(file.path(evaluation_dir, "R", "gini_functions.R"))
source(file.path(evaluation_dir, "R", "report_functions.R"))

data <- load_validated()
truth <- join_evaluation_truth(data$reference)
results <- gini_competition(truth$ultimate_loss, truth$earned_exposure, data$prices)
pairwise <- results$pairwise
lb <- results$leaderboard
minimax <- lb[order(lb$minimax_rank, lb$model), ]
absolute <- lb[order(lb$absolute_rank, lb$model), ]
improvement <- lb[order(lb$improvement_rank, lb$model), ]
tops <- rbind(
  data.frame(leaderboard = "Mini-max", model = minimax$model[minimax$minimax_rank == 1],
             gini = minimax$minimax_gini[minimax$minimax_rank == 1]),
  data.frame(leaderboard = "Absolute Gini", model = absolute$model[absolute$absolute_rank == 1],
             gini = absolute$absolute_gini[absolute$absolute_rank == 1]),
  data.frame(leaderboard = "Ordered Gini vs incumbent", model = improvement$model[improvement$improvement_rank == 1],
             gini = improvement$ordered_gini_vs_incumbent[improvement$improvement_rank == 1])
)
matrix_csv <- data.frame(challenger = rownames(pairwise), as.data.frame(pairwise, check.names = FALSE),
                         check.names = FALSE)
write.csv(matrix_csv, file.path(output_dir, "gini_pairwise_matrix.csv"), row.names = FALSE, na = "")
write.csv(minimax, file.path(output_dir, "gini_leaderboard.csv"), row.names = FALSE)
write.csv(minimax[c("minimax_rank", "model", "minimax_gini", "strongest_challenger")],
          file.path(output_dir, "gini_minimax_leaderboard.csv"), row.names = FALSE)
write.csv(absolute[c("absolute_rank", "model", "absolute_gini", "absolute_gini_difference")],
          file.path(output_dir, "gini_absolute_leaderboard.csv"), row.names = FALSE)
write.csv(improvement[c("improvement_rank", "model", "ordered_gini_vs_incumbent")],
          file.path(output_dir, "gini_vs_incumbent_leaderboard.csv"), row.names = FALSE)
write.csv(tops, file.path(output_dir, "gini_top_models.csv"), row.names = FALSE)

# Concise printable exhibits, with the pairwise direction made explicit.
show_tops <- data.frame(Leaderboard = tops$leaderboard, Model = tops$model,
                        Gini = fmt_num(tops$gini, 5), check.names = FALSE)
show_lb <- data.frame(Model = minimax$model,
                      "Mini-max Gini" = fmt_num(minimax$minimax_gini, 5),
                      "Mini-max rank ↓" = minimax$minimax_rank,
                      "Absolute Gini" = fmt_num(minimax$absolute_gini, 5),
                      "Absolute rank ↓" = minimax$absolute_rank,
                      "Gini vs incumbent" = fmt_num(minimax$ordered_gini_vs_incumbent, 5),
                      "Improvement rank ↓" = minimax$improvement_rank,
                      check.names = FALSE)
show_matrix <- data.frame(Challenger = rownames(pairwise), check.names = FALSE)
for (j in seq_len(ncol(pairwise))) show_matrix[[colnames(pairwise)[j]]] <- fmt_num(pairwise[, j], 4L)
write_report(file.path(output_dir, "gini_report.html"),
             "Model discrimination competition",
             paste0(toupper(submission_mode), " submissions | Year 5 | ",
                    fmt_num(nrow(truth)), " vehicle terms | ",
                    ncol(data$prices), " rating plans including incumbent"),
             c(section("Leading models", html_table(show_tops)),
               section("Complete leaderboard",
                       paste0("<p>Ranks of 1 are best. Mini-max minimizes the maximum ordered Gini of any competing model against the reference. ",
                              "Absolute Gini and ordered improvement over incumbent are maximized.</p>", html_table(show_lb))),
               section("Ordered Gini comparison matrix",
                       paste0("<p>Rows are challengers; columns are reference plans. Positive values indicate improved segmentation relative to the column model. ",
                              "Self comparisons are excluded from the mini-max calculation.</p>", html_table(show_matrix)))))

cat("\n============================================================\n")
cat("YEAR 5 GINI COMPETITION COMPLETE\n")
cat("============================================================\n")
print(tops, row.names = FALSE)
cat("All", nrow(lb), "models retain their Gini ranks regardless of market eligibility.\n")
cat("Exhibits:", normalizePath(output_dir, winslash = "/"), "\n")
