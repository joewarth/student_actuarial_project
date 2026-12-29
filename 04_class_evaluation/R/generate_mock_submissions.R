# OPTIONAL test-class exercise only. Do not run for actual student submissions.
source("workflow.R")
source("04_class_evaluation/functions.R")
run <- load_run("04_class_evaluation")
p <- run$parameters
ctx <- evaluation_inputs(run)
stopifnot(p$submission_mode == "mock", ctx$class_type == "test")
ref <- read_reference(ctx)
if (length(submission_paths(ctx))) stop("Mock submission folder must be empty.")

set.seed(p$mock_seed)
n <- nrow(ref)
models <- ctx$roster
policy_keys <- sort(unique(ref$policy_id), method = "radix")
policy_index <- match(ref$policy_id, policy_keys)
risk <- ref$incumbent_premium / ctx$incumbent_base_rate

# Explicit stress cases followed by positive, varied risk-based placeholders.
# Their results are not intended as student model performance benchmarks.
base <- c(1, 1000000, 455, 1550, 880, 910, 940, 970, 1000, 1030,
          1060, 1100, 1140, 1180, 1210)
exponent <- c(0, 0, 1, 1, .83, 1.05, 1.18, .92, 1.14, .78,
              1.25, .95, 1.12, .84, 1.22)
noise <- c(0, 0, .035, .04, .10, .11, .09, .13, .13, .12,
           .15, .09, .16, .12, .14)
# For classes larger than 15, cycle only the non-extreme scenarios.
scenario <- c(seq_len(min(15L, length(models))),
              if (length(models) > 15L) rep(5:15, length.out = length(models) - 15L))
for (i in seq_along(models)) {
  j <- scenario[i]
  if (j <= 2L) {
    price <- rep(base[j], n)
  } else {
    shift <- rnorm(length(policy_keys), sd = noise[j])
    factor <- risk^exponent[j] * exp(shift[policy_index] + rnorm(n, sd = noise[j] / 3))
    price <- base[j] * factor / mean(factor)
  }
  price <- pmax(.01, round(price * 100) / 100)
  index <- if (i == length(models)) sample.int(n) else seq_len(n)
  write.csv(data.frame(policy_id = ref$policy_id[index], vehicle_id = ref$vehicle_id[index],
                       prediction = price[index]),
            file.path(ctx$submissions, paste0(models[i], ".csv")), row.names = FALSE)
}
record_step(run, "generate_mock_submissions.R", "PASS",
            paste(length(models), "mock files; seed", p$mock_seed))
message("Generated ", length(models), " mock submissions. No private outcomes accessed.")
