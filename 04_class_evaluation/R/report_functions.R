# One printable results workbook; no duplicate leaderboard exports.
# All figures are already calculated by the R evaluation algorithms.
write_evaluation_report <- function(path, run, ctx, truth, gini, market, result) {
  wb <- createWorkbook()
  title_style <- createStyle(fontName = "Arial", fontSize = 14, textDecoration = "bold",
                             fontColour = "#233B50", border = "bottom", borderColour = "#8C9EAA")
  header_style <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold",
                              fgFill = "#E9EDF0", fontColour = "#233B50",
                              halign = "center", valign = "center", wrapText = TRUE,
                              border = "bottom", borderColour = "#8C9EAA")
  body_style <- createStyle(fontName = "Arial", fontSize = 10, valign = "center")
  note_style <- createStyle(fontName = "Arial", fontSize = 9, fontColour = "#4B5563",
                             wrapText = TRUE, valign = "center")
  pct <- createStyle(numFmt = "0.0%", halign = "right")
  money <- createStyle(numFmt = '"$"#,##0', halign = "right")
  number <- createStyle(numFmt = '#,##0', halign = "right")
  gini_style <- createStyle(numFmt = "0.0000;-0.0000;0.0000", halign = "right")
  subtitle <- paste(ctx$class_id, "|", toupper(run$parameters$submission_mode),
                     "| Year 5:", ctx$effective_date, "to", ctx$expiration_date)

  add_exhibit <- function(sheet, title, data, widths, notes = character(),
                          percent_cols = integer(), dollar_cols = integer(),
                          int_cols = integer(), gini_cols = integer(), empty = "No records.") {
    addWorksheet(wb, sheet, gridLines = FALSE)
    cols <- seq_len(ncol(data))
    writeData(wb, sheet, title, startRow = 1, startCol = 1)
    mergeCells(wb, sheet, cols = cols, rows = 1)
    addStyle(wb, sheet, title_style, rows = 1, cols = cols, gridExpand = TRUE)
    setRowHeights(wb, sheet, rows = 1, heights = 23)
    writeData(wb, sheet, subtitle, startRow = 2, startCol = 1)
    mergeCells(wb, sheet, cols = cols, rows = 2)
    addStyle(wb, sheet, note_style, rows = 2, cols = cols, gridExpand = TRUE)
    setRowHeights(wb, sheet, rows = 2, heights = 17)
    writeData(wb, sheet, data, startRow = 4, startCol = 1,
              headerStyle = header_style, keepNA = FALSE)
    setRowHeights(wb, sheet, rows = 4, heights = 32)
    if (nrow(data)) {
      rows <- 4 + seq_len(nrow(data))
      addStyle(wb, sheet, body_style, rows = rows, cols = cols, gridExpand = TRUE)
      setRowHeights(wb, sheet, rows = rows, heights = 15)
      for (entry in list(list(cols = percent_cols, style = pct),
                         list(cols = dollar_cols, style = money),
                         list(cols = int_cols, style = number),
                         list(cols = gini_cols, style = gini_style))) {
        if (length(entry$cols)) addStyle(wb, sheet, entry$style, rows = rows,
                                        cols = entry$cols, gridExpand = TRUE, stack = TRUE)
      }
    } else {
      writeData(wb, sheet, empty, startRow = 5)
      mergeCells(wb, sheet, cols = cols, rows = 5)
    }
    if (length(notes)) {
      next_row <- max(nrow(data) + 6, 7)
      for (i in seq_along(notes)) {
        row <- next_row + i - 1L
        writeData(wb, sheet, notes[i], startRow = row)
        mergeCells(wb, sheet, cols = cols, rows = row)
        addStyle(wb, sheet, note_style, rows = row, cols = cols, gridExpand = TRUE)
        setRowHeights(wb, sheet, rows = row, heights = 25)
      }
    }
    setColWidths(wb, sheet, cols = cols, widths = widths)
    if (nrow(data) > 20L || ncol(data) > 10L) {
      freezePane(wb, sheet, firstActiveRow = 5, firstActiveCol = 2)
    }
    pageSetup(wb, sheet, orientation = "landscape", paperSize = if (ncol(data) > 12L) 3 else 1,
              fitToWidth = 1, fitToHeight = 0, left = .25, right = .25,
              top = .25, bottom = .25, printTitleRows = 1:4)
  }

  lb <- gini$leaderboard
  lb <- lb[order(lb$minimax_rank, lb$model), ]
  final <- result$final
  dropped <- result$eliminated
  dropped <- dropped[order(dropped$elimination_order), , drop = FALSE]

  winner <- function(metric, model, value, format_value) {
    if (!length(model)) return(data.frame(Metric = metric, Model = "No viable competitors", Result = "—"))
    data.frame(Metric = metric, Model = model, Result = format_value(value))
  }
  gfmt <- function(x) sprintf("%.4f", x)
  pfmt <- function(x) sprintf("%.1f%%", 100*x)
  dfmt <- function(x) paste0("$", formatC(x, digits = 0, format = "f", big.mark = ","))
  winners <- rbind(
    winner("Mini-max Gini¹", lb$model[lb$minimax_rank == 1], lb$minimax_gini[lb$minimax_rank == 1], gfmt),
    winner("Absolute Gini²", lb$model[lb$absolute_rank == 1], lb$absolute_gini[lb$absolute_rank == 1], gfmt),
    winner("Ordered Gini vs incumbent³", lb$model[lb$improvement_rank == 1],
           lb$ordered_gini_vs_incumbent[lb$improvement_rank == 1], gfmt),
    winner("Policy market share", final$model[final$market_share_rank == 1], final$market_share[final$market_share_rank == 1], pfmt),
    winner("Lowest combined ratio", final$model[final$combined_ratio_rank == 1], final$combined_ratio[final$combined_ratio_rank == 1], pfmt),
    winner("Written premium", final$model[final$written_premium_rank == 1], final$written_premium[final$written_premium_rank == 1], dfmt))
  add_exhibit("Winners", "Year 5 pricing competition — leading models", winners,
    c(39, 25, 23),
    c("1. Mini-max: lowest maximum ordered Gini of other challengers against the reference plan.",
      "2. Absolute Gini: ranking by premium against earned exposure and actual ultimate loss.",
      "3. Ordered Gini vs incumbent: challenger/reference price ratio ranking, not the difference in absolute Ginis.",
      sprintf("Market: %s policies; %s vehicles; %d rounds; %d survivors. Incumbent market entry: %s.",
              format(length(market$policy_id), big.mark = ","), format(nrow(truth), big.mark = ","),
              result$rounds, nrow(final), if (run$parameters$include_incumbent_in_market) "Yes" else "No")))

  rankings <- data.frame(Model = lb$model, "Mini-max Gini¹" = lb$minimax_gini,
                         "Mini-max\nrank" = lb$minimax_rank, "Strongest challenger" = lb$strongest_challenger,
                         "Absolute Gini²" = lb$absolute_gini, "Absolute\nrank" = lb$absolute_rank,
                         "Gini vs incumbent³" = lb$ordered_gini_vs_incumbent,
                         "Improvement\nrank" = lb$improvement_rank, check.names = FALSE)
  add_exhibit("Gini rankings", "Model discrimination rankings", rankings,
    c(16, 15, 12, 19, 15, 12, 17, 15),
    c("1. Lowest maximum off-diagonal column Gini ranks first.",
      "2. Highest standalone, exposure-weighted Gini ranks first.",
      "3. Highest ordered Gini relative to incumbent ranks first. Incumbent comparison = 0."),
    int_cols = c(3, 6, 8), gini_cols = c(2, 5, 7))

  mat <- data.frame(Challenger = rownames(gini$pairwise), as.data.frame(gini$pairwise), check.names = FALSE)
  add_exhibit("Gini matrix", "Pairwise ordered Gini coefficients", mat, c(16, rep(12, ncol(mat)-1)),
    c("Rows: challenger plans. Columns: reference plans. Positive Gini favors the challenger.",
      "Self-comparisons are blank and excluded from the mini-max calculation."),
    gini_cols = 2:ncol(mat))

  survivors <- data.frame(Model = final$model, Policies = final$policy_count,
    "Market share¹" = final$market_share, "Share\nrank" = final$market_share_rank,
    "Written premium²" = final$written_premium, "Premium\nrank" = final$written_premium_rank,
    "Earned premium³" = final$earned_premium, "Ultimate losses" = final$ultimate_loss,
    "Combined ratio⁴" = final$combined_ratio, "CR\nrank" = final$combined_ratio_rank,
    check.names = FALSE)
  add_exhibit("Market results", "Market competition — surviving rating plans", survivors,
    c(16, 12, 13, 9, 19, 10, 19, 19, 14, 9),
    c("1. Policies won / all available policies. Lowest total policy quote wins all covered vehicles.",
      "2. Sum of annual vehicle quotes on won policies. 3. Sum of vehicle quotes multiplied by actual earned exposure.",
      "4. (Ultimate losses + expenses) / earned premium.",
      sprintf("Expense ratio: %.1f%%. CR maximum: %.1f%%. CR minimum: %s. Minimum share: %.1f%%.",
              100*ctx$expense_ratio, 100*run$parameters$max_combined_ratio,
              if (is.null(run$parameters$min_combined_ratio)) "Disabled" else pfmt(run$parameters$min_combined_ratio),
              100*run$parameters$min_market_share)),
    percent_cols = c(3, 9), dollar_cols = c(5, 7, 8), int_cols = c(2, 4, 6, 10),
    empty = "No viable competitors remained.")

  eliminated <- data.frame("Removal order" = dropped$elimination_order,
    Category = dropped$elimination_category, "Category rank" = dropped$category_rank,
    Model = dropped$model, "Market share" = dropped$market_share,
    "Written premium" = dropped$written_premium, "Combined ratio" = dropped$combined_ratio,
    Reason = dropped$elimination_reason, check.names = FALSE)
  add_exhibit("Eliminations", "Market competition — eliminated rating plans", eliminated,
    c(13, 21, 13, 16, 15, 20, 16, 34),
    "Results are from each plan's elimination round. Rank 1 means first removed in that category. No survivor rank is assigned.",
    percent_cols = c(5, 7), dollar_cols = 6, int_cols = c(1, 3), empty = "No eliminations.")

  h <- result$history
  rounds <- data.frame(Round = h$round, Model = h$model, Disposition = h$disposition,
    Policies = h$policy_count, "Market share" = h$market_share, "Written premium" = h$written_premium,
    "Earned premium" = h$earned_premium, "Ultimate losses" = h$ultimate_loss,
    "Combined ratio" = h$combined_ratio, check.names = FALSE)
  add_exhibit("Market rounds", "Market competition — round-by-round results", rounds,
    c(9, 16, 16, 13, 14, 19, 19, 19, 15),
    "After one elimination, all policies are requoted by the remaining plans. Zero-premium combined ratios are undefined.",
    percent_cols = c(5, 9), dollar_cols = c(6, 7, 8), int_cols = c(1, 4))
  saveWorkbook(wb, path, overwrite = TRUE)
  stopifnot(file.exists(path), file.info(path)$size > 0,
            identical(getSheetNames(path), c("Winners","Gini rankings","Gini matrix",
                                             "Market results","Eliminations","Market rounds")))
}
