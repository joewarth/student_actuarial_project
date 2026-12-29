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
