# Generate precisely 15 synthetic placeholder submissions. No hidden losses,
# no evaluation truth, and no trained challenger model is used.
# This script ONLY writes mock CSVs, never genuine submissions.
source("evaluation/R/00_config.R")

check(file.exists(reference_path), "Run 01_prepare_evaluation.R first.")
ref_obj <- readRDS(reference_path)
ref <- ref_obj$reference
check(ref_obj$scoring_year == scoring_year &&
        ref_obj$incumbent_base_rate == incumbent_base_rate &&
        nrow(ref) > 0 && !anyDuplicated(ref$vehicle_id),
      "Reference is stale or invalid. Rerun preparation.")

set.seed(mock_seed)
n <- nrow(ref)
policy_keys <- sort(unique(ref$policy_id), method = "radix")
policy_idx <- match(ref$policy_id, policy_keys)
risk <- ref$incumbent_premium / incumbent_base_rate

# Deliberate extreme prices, aggressive and conservative quotes, plus eleven
# plausible placeholder competitors at varied base levels and risk segmentations.
# No placeholder uses the hidden target. Their profitability is NOT guaranteed.
base <- c(1, 1000000, 455, 1550, 880, 910, 940, 970, 1000, 1030,
          1060, 1100, 1140, 1180, 1210)
exponent <- c(0, 0, 1, 1, .83, 1.05, 1.18, .92, 1.14, .78,
              1.25, .95, 1.12, .84, 1.22)
noise <- c(0, 0, .035, .04, .10, .11, .09, .13, .13, .12,
           .15, .09, .16, .12, .14)
description <- c("Extreme underprice: $1 per vehicle",
                 "Extreme overprice: $1 million per vehicle",
                 "Aggressive base rate", "Conservative base rate",
                 rep("Varied positive risk-based placeholder", 11L))

for (i in seq_len(15L)) {
  if (i <= 2L) {
    price <- rep(base[i], n)
  } else {
    # Correlated policy-level price differences plus modest vehicle variation.
    # The normalization only defines a plausible mean level for a mock quote.
    policy_shift <- rnorm(length(policy_keys), sd = noise[i])
    vehicle_shift <- rnorm(n, sd = noise[i] / 3)
    factor <- risk^exponent[i] * exp(policy_shift[policy_idx] + vehicle_shift)
    price <- base[i] * factor / mean(factor)
  }
  price <- pmax(0.01, round(price * 100) / 100)
  group <- sprintf("mock_group_%02d", i)
  path <- file.path(mock_submission_dir, paste0(group, ".csv"))
  # Reorder one file to demonstrate that validation aligns by keys, not row order.
  ids <- if (i == 15L) sample.int(n) else seq_len(n)
  submission <- data.frame(policy_id = ref$policy_id[ids],
                           vehicle_id = ref$vehicle_id[ids], prediction = price[ids])
  write.csv(submission, path, row.names = FALSE, na = "")
  cat(group, "|", format(n, big.mark = ","), "predictions | mean $",
      sprintf("%.2f", mean(price)), "\n", sep = " ")
}
mock_manifest <- data.frame(model = sprintf("mock_group_%02d", 1:15),
                            scenario = description, intended_base = base,
                            risk_exponent = exponent, policy_noise_sd = noise)
write.csv(mock_manifest, file.path(data_dir, "mock_submission_manifest.csv"), row.names = FALSE)
cat("\nMock submissions saved to:", mock_submission_dir, "\n")
cat("These are placeholder test cases, not genuine student models.\n")
