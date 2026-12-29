# Ordered insurance Gini: loss dollars against reference premium dollars,
# ranking risks from low to high challenger/reference annual quote.
# With reference = 1, the horizontal axis is earned exposure ("absolute Gini").
# Ties are grouped explicitly so results don't depend on input row order.
ordered_gini <- function(loss, exposure, challenger, reference) {
  n <- length(loss)
  stopifnot(n > 0L, length(exposure) == n, length(challenger) == n,
            length(reference) == n,
            all(is.finite(loss) & loss >= 0),
            all(is.finite(exposure) & exposure > 0),
            all(is.finite(challenger) & challenger > 0),
            all(is.finite(reference) & reference > 0))
  reference_dollars <- exposure * reference
  total_loss <- sum(loss)
  total_reference <- sum(reference_dollars)
  if (total_loss <= 0 || !is.finite(total_loss) ||
      total_reference <= 0 || !is.finite(total_reference)) {
    stop("Ordered Gini requires positive total loss and reference premium.")
  }
  ratio <- challenger / reference
  stopifnot(all(is.finite(ratio)))
  idx <- order(ratio, method = "radix")
  sorted_ratio <- ratio[idx]
  # Collapse groups of identical relativities before trapezoidal integration.
  group_ends <- c(which(diff(sorted_ratio) != 0), n)
  x <- c(0, cumsum(reference_dollars[idx])[group_ends] / total_reference)
  y <- c(0, cumsum(loss[idx])[group_ends] / total_loss)
  x[length(x)] <- 1
  y[length(y)] <- 1
  1 - sum(diff(x) * (head(y, -1L) + tail(y, -1L)))
}

absolute_gini <- function(loss, exposure, prediction) {
  ordered_gini(loss, exposure, prediction, rep(1, length(loss)))
}

# Basic metric checks: perfect ranking, reversed ranking, ties and invariance
# to the overall price level. The two observations have equal exposure.
stopifnot(
  isTRUE(all.equal(ordered_gini(c(0, 2), c(1, 1), c(1, 2), c(1, 1)), 0.5)),
  isTRUE(all.equal(ordered_gini(c(0, 2), c(1, 1), c(2, 1), c(1, 1)), -0.5)),
  abs(ordered_gini(c(0, 2), c(1, 1), c(1, 1), c(1, 1))) < 1e-12,
  isTRUE(all.equal(ordered_gini(c(0, 2), c(1, 1), c(3, 6), c(5, 5)), 0.5))
)

# Rows are challengers, columns are reference plans. The diagonal is excluded
# from minimax: choose the reference with the smallest maximum gain available
# to any other model. The incumbent-relative column measures the user's
# ordered improvement, not subtraction of two absolute Ginis.
gini_competition <- function(loss, exposure, prices, progress = TRUE) {
  stopifnot(is.matrix(prices), nrow(prices) == length(loss),
            ncol(prices) >= 2L, "incumbent" %in% colnames(prices))
  models <- colnames(prices)
  stopifnot(!anyDuplicated(models))
  m <- length(models)
  pairwise <- matrix(NA_real_, m, m, dimnames = list(models, models))
  absolute <- setNames(numeric(m), models)
  for (i in seq_len(m)) {
    absolute[i] <- absolute_gini(loss, exposure, prices[, i])
    for (j in seq_len(m)) {
      if (i != j) pairwise[i, j] <- ordered_gini(loss, exposure, prices[, i], prices[, j])
    }
    if (progress) cat("Gini reference comparisons complete:", models[i], "\n")
  }
  # Column max is the greatest vulnerability of a reference plan.
  maximum <- apply(pairwise, 2L, max, na.rm = TRUE)
  threat <- vapply(seq_len(m), function(j) {
    idx <- which.max(pairwise[, j])
    models[idx]
  }, character(1))
  improvement <- pairwise[, "incumbent"]
  improvement["incumbent"] <- 0
  results <- data.frame(
    model = models,
    minimax_gini = unname(maximum),
    minimax_rank = rank(round(maximum, 10L), ties.method = "min"),
    strongest_challenger = threat,
    absolute_gini = unname(absolute),
    absolute_rank = rank(-round(absolute, 10L), ties.method = "min"),
    ordered_gini_vs_incumbent = unname(improvement),
    improvement_rank = rank(-round(improvement, 10L), ties.method = "min"),
    absolute_gini_difference = unname(absolute - absolute["incumbent"]),
    stringsAsFactors = FALSE
  )
  # rank() above retains input names on some R releases; discard row names.
  rownames(results) <- NULL
  list(pairwise = pairwise, leaderboard = results)
}
