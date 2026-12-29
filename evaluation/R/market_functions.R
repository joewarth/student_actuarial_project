# Policy-level quote competition. All claims and premiums follow the winning
# policy, not individual vehicles. Prices are compared in integer cents.

aggregate_market <- function(ref, truth, prices, seed) {
  stopifnot(nrow(prices) == nrow(ref), nrow(ref) == nrow(truth),
            ncol(prices) >= 1L, !anyDuplicated(colnames(prices)),
            all(ref$vehicle_id == truth$vehicle_id),
            all(ref$policy_id == truth$policy_id))
  policies <- sort(unique(ref$policy_id), method = "radix")
  ix <- match(ref$policy_id, policies)
  cent <- round(prices * 100)
  stopifnot(all(is.finite(cent) & cent > 0), all(colSums(cent) <= 2^53))
  written_cents <- rowsum(cent, ix, reorder = TRUE)
  earned <- rowsum(sweep(cent / 100, 1L, truth$earned_exposure, "*"), ix, reorder = TRUE)
  losses <- as.numeric(rowsum(matrix(truth$ultimate_loss, ncol = 1L), ix, reorder = TRUE))
  claims <- as.numeric(rowsum(matrix(truth$claim_count, ncol = 1L), ix, reorder = TRUE))
  exposures <- as.numeric(rowsum(matrix(truth$earned_exposure, ncol = 1L), ix, reorder = TRUE))
  vehicle_counts <- tabulate(ix, nbins = length(policies))
  stopifnot(identical(rownames(written_cents), as.character(seq_along(policies))),
            identical(dim(written_cents), dim(earned)),
            all(earned > 0), all(earned <= written_cents / 100 + pmax(1e-6, written_cents / 100 * 1e-12)),
            abs(sum(losses) - sum(truth$ultimate_loss)) < 0.02,
            sum(claims) == sum(truth$claim_count),
            abs(sum(exposures) - sum(truth$earned_exposure)) < 1e-5,
            sum(vehicle_counts) == nrow(ref))
  set.seed(seed)
  # Fixed, independent tie priorities for every policy/competitor pair;
  # an unrelated group's removal cannot change a continuing tie.
  priorities <- matrix(runif(length(policies) * ncol(prices)), nrow = length(policies))
  list(policy_id = policies, models = colnames(prices),
       written_cents = written_cents, earned = earned, losses = losses,
       claims = claims, exposures = exposures, vehicles = vehicle_counts,
       tie_priority = priorities, mean_full_market_quote = colMeans(written_cents / 100))
}

simulate_round <- function(market, active, expense_ratio) {
  n <- length(market$policy_id)
  stopifnot(n > 0L, length(active) > 0L)
  best_price <- rep(Inf, n)
  best_priority <- rep(Inf, n)
  winner <- rep(NA_integer_, n)
  for (j in active) {
    price <- market$written_cents[, j]
    priority <- market$tie_priority[, j]
    win <- price < best_price | (price == best_price & priority < best_priority)
    best_price[win] <- price[win]
    best_priority[win] <- priority[win]
    winner[win] <- j
  }
  stopifnot(!anyNA(winner), all(winner %in% active))
  stats <- do.call(rbind, lapply(active, function(j) {
    ids <- which(winner == j)
    written <- sum(market$written_cents[ids, j]) / 100
    earned <- sum(market$earned[ids, j])
    loss <- sum(market$losses[ids])
    expenses <- expense_ratio * earned
    data.frame(model = market$models[j],
               policy_count = length(ids),
               market_share = length(ids) / n,
               vehicle_count = sum(market$vehicles[ids]),
               earned_car_years = sum(market$exposures[ids]),
               claim_count = sum(market$claims[ids]),
               written_premium = written,
               earned_premium = earned,
               ultimate_loss = loss,
               expenses = expenses,
               combined_ratio = if (earned > 0) (loss + expenses) / earned else NA_real_,
               underwriting_profit = earned - loss - expenses,
               mean_policy_quote_full_market = market$mean_full_market_quote[j],
               stringsAsFactors = FALSE)
  }))
  stopifnot(sum(stats$policy_count) == n,
            abs(sum(stats$market_share) - 1) < 1e-10,
            sum(stats$vehicle_count) == sum(market$vehicles),
            sum(stats$claim_count) == sum(market$claims),
            abs(sum(stats$ultimate_loss) - sum(market$losses)) < 0.02,
            abs(sum(stats$earned_car_years) - sum(market$exposures)) < 1e-5,
            abs(sum(stats$written_premium) - sum(best_price) / 100) <
              max(0.02, sum(best_price) / 100 * 1e-12),
            abs(sum(stats$earned_premium) - sum(market$earned[cbind(seq_len(n), winner)])) <
              max(0.02, sum(stats$earned_premium) * 1e-12),
            all(is.na(stats$combined_ratio) == (stats$policy_count == 0L)),
            all(stats$earned_premium <= stats$written_premium + pmax(1e-5, stats$written_premium * 1e-12)))
  list(stats = stats, winner = winner)
}

choose_elimination <- function(stats, max_cr, min_share, min_cr = NULL) {
  # A small/empty book has insufficient credibility to prioritize a CR failure.
  # First remove demonstrably unprofitable competitors with meaningful share.
  meaningful <- stats$policy_count > 0 & stats$market_share >= min_share
  fail_high <- which(meaningful & !is.na(stats$combined_ratio) & stats$combined_ratio > max_cr)
  if (length(fail_high)) {
    i <- fail_high[order(-stats$combined_ratio[fail_high],
                         -stats$market_share[fail_high], stats$model[fail_high])[1L]]
    return(list(index = i, category = "Prices Too Low",
                reason = "Combined ratio above maximum"))
  }
  if (!is.null(min_cr)) {
    fail_floor <- which(meaningful & !is.na(stats$combined_ratio) & stats$combined_ratio < min_cr)
    if (length(fail_floor)) {
      i <- fail_floor[order(stats$combined_ratio[fail_floor],
                            -stats$market_share[fail_floor], stats$model[fail_floor])[1L]]
      return(list(index = i, category = "Prices Too High",
                  reason = "Combined ratio below optional floor"))
    }
  }
  too_small <- which(stats$policy_count == 0L | stats$market_share < min_share)
  if (length(too_small)) {
    # Equal market shares: remove the highest average offered policy price first.
    i <- too_small[order(stats$market_share[too_small],
                         -stats$mean_policy_quote_full_market[too_small],
                         stats$model[too_small])[1L]]
    return(list(index = i, category = "Prices Too High",
                reason = if (stats$policy_count[i] == 0L) "No policies won" else
                  "Market share below minimum"))
  }
  NULL
}

run_market_competition <- function(market, expense_ratio, max_cr, min_share,
                                   min_cr = NULL, progress = TRUE) {
  active <- seq_along(market$models)
  history <- list()
  eliminated <- list()
  final <- NULL
  final_winner <- NULL
  round_no <- 0L
  while (length(active)) {
    round_no <- round_no + 1L
    sim <- simulate_round(market, active, expense_ratio)
    stats <- sim$stats
    decision <- choose_elimination(stats, max_cr, min_share, min_cr)
    stats$round <- round_no
    stats$disposition <- "Continuing"
    stats$elimination_category <- ""
    stats$elimination_reason <- ""
    if (is.null(decision)) {
      stats$disposition <- "Survived"
      history[[round_no]] <- stats
      final <- stats
      final_winner <- sim$winner
      if (progress) cat("Round", round_no, "|", nrow(stats), "viable competitors remain.\n")
      break
    }
    k <- decision$index
    stats$disposition[k] <- "Eliminated"
    stats$elimination_category[k] <- decision$category
    stats$elimination_reason[k] <- decision$reason
    history[[round_no]] <- stats
    dropped <- stats[k, , drop = FALSE]
    dropped$elimination_order <- length(eliminated) + 1L
    eliminated[[length(eliminated) + 1L]] <- dropped
    if (progress) {
      cat("Round", round_no, "| removed", dropped$model, "|", decision$category,
          "|", sprintf("share %.2f%%", 100 * dropped$market_share),
          "|", if (is.na(dropped$combined_ratio)) "CR N/A" else
            sprintf("CR %.2f%%", 100 * dropped$combined_ratio), "\n")
    }
    active <- active[market$models[active] != dropped$model]
    stopifnot(round_no <= length(market$models))
  }
  hist <- do.call(rbind, history)
  if (is.null(final)) {
    final <- hist[FALSE, , drop = FALSE]
    if (progress) cat("No competitor meets all viability requirements.\n")
  }
  if (length(eliminated)) {
    out <- do.call(rbind, eliminated)
  } else {
    out <- hist[FALSE, , drop = FALSE]
    out$elimination_order <- integer(0)
  }
  # Within each category, the first removed is rank 1. Preserve the global
  # elimination order and round as well, but never assign a survivor rank.
  out$category_rank <- integer(nrow(out))
  for (category in c("Prices Too Low", "Prices Too High")) {
    ids <- which(out$elimination_category == category)
    out$category_rank[ids[order(out$elimination_order[ids])]] <- seq_along(ids)
  }
  final$market_share_rank <- rank(-final$market_share, ties.method = "min")
  final$combined_ratio_rank <- rank(final$combined_ratio, ties.method = "min")
  final$written_premium_rank <- rank(-final$written_premium, ties.method = "min")
  final <- final[order(final$market_share_rank, final$model), , drop = FALSE]
  stopifnot(nrow(final) + nrow(out) == length(market$models),
            !anyDuplicated(c(final$model, out$model)),
            all(final$market_share >= min_share & final$policy_count > 0),
            all(final$combined_ratio <= max_cr),
            is.null(min_cr) || all(final$combined_ratio >= min_cr))
  list(history = hist, final = final, eliminated = out,
       final_winner = final_winner, rounds = round_no)
}
