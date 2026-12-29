# =============================================================================
# Tune weighted Tweedie XGBoost in five account-partitioned folds.
# Optuna is called through reticulate; modeling and metrics remain in R.
# Year 5 outcomes are never read. Score prospective features only AFTER tuning.
# =============================================================================

source("instructor_validation/R/00_config.R")
source(file.path(project_dir, "R", "gini_functions.R"))
library(xgboost)
library(reticulate)

check(packageVersion("xgboost") >= "3.0.0",
      "This benchmark requires xgboost >= 3.0.0 for native categorical features.")
check(n_folds == 5L && n_trials >= 1L && n_threads >= 1L,
      "Use five folds and a positive study size/thread count.")
check(reticulate::py_module_available("optuna"),
      "Install Optuna in the Python environment used by reticulate (see README).")
optuna <- reticulate::import("optuna", convert = TRUE)

spec <- readRDS(file.path(output_dir, "feature_spec.rds"))
train <- readRDS(file.path(output_dir, "training_data.rds"))
check(identical(spec$group_id, group_id) &&
        identical(spec$valuation_date, valuation_date) &&
        identical(sort(unique(as.integer(train$policy_year))), as.integer(train_years)),
      "Run preparation for the selected group and valuation date.")
features <- spec$feature_names
check(all(features %in% names(train)) &&
        !any(features %in% c("account_id", "policy_id", "vehicle_id", "policy_year",
                            "target", "earned_exposure", "reported_incurred_loss",
                            "reported_claim_count", "incumbent_premium")),
      "Feature whitelist includes a prohibited field.")
check(all(is.finite(train$target) & train$target >= 0) &&
        all(is.finite(train$earned_exposure) & train$earned_exposure > 0) &&
        all(is.finite(train$incumbent_premium) & train$incumbent_premium > 0) &&
        all(abs(train$target * train$earned_exposure - train$reported_incurred_loss) < 0.005),
      "Invalid training response, exposure or reference premium.")

# All terms of an account are in one fold, including renewals and multiple
# vehicles. Shuffle account IDs once; keep folds fixed for every trial.
set.seed(seed)
accounts <- sort(unique(train$account_id))
shuffled <- sample(accounts, length(accounts), replace = FALSE)
fold_table <- data.frame(account_id = shuffled,
                        fold = rep(seq_len(n_folds), length.out = length(shuffled)))
fold_id <- fold_table$fold[match(train$account_id, fold_table$account_id)]
check(!anyNA(fold_id) && setequal(fold_id, seq_len(n_folds)), "Invalid account fold IDs.")
folds <- lapply(seq_len(n_folds), function(k) which(fold_id == k))
fold_train <- lapply(seq_len(n_folds), function(k) which(fold_id != k))
for (k in seq_len(n_folds)) {
  check(length(intersect(train$account_id[folds[[k]]],
                         train$account_id[fold_train[[k]]])) == 0L,
        "Account overlap between training and validation folds.")
  check(sum(train$reported_incurred_loss[folds[[k]]]) > 0, "Empty-loss validation fold.")
}
write.csv(fold_table, file.path(output_dir, "account_folds.csv"), row.names = FALSE)
fold_summary <- do.call(rbind, lapply(seq_len(n_folds), function(k) {
  i <- folds[[k]]
  data.frame(fold = k, accounts = length(unique(train$account_id[i])),
             terms = length(i), exposure = sum(train$earned_exposure[i]),
             incurred_loss = sum(train$reported_incurred_loss[i]))
}))
print(fold_summary)

# Native categorical factors (especially ZCTA), native NA handling, and a
# weighted pure premium target in dollars per earned car-year.
# A single parent DMatrix is sliced one fold at a time to limit peak RAM.
dm <- xgb.DMatrix(data = as.data.frame(train[, features, drop = FALSE]),
                  label = train$target, weight = train$earned_exposure,
                  missing = NA, nthread = n_threads)

# Preserve native categorical feature types when slicing folds.
dm_types <- getinfo(dm, "feature_type")
check(length(dm_types) == length(features) &&
        all(dm_types[match(spec$categorical_features, features)] == "c"),
      "XGBoost did not recognize all categorical predictors.")
slice_dm <- function(ids) {
  out <- xgb.slice.DMatrix(dm, ids)
  # Restore metadata explicitly if a package version omits it on slicing.
  if (!identical(getinfo(out, "feature_name"), features)) {
    setinfo(out, "feature_name", features)
  }
  if (!identical(getinfo(out, "feature_type"), dm_types)) {
    setinfo(out, "feature_type", dm_types)
  }
  check(identical(getinfo(out, "feature_name"), features) &&
          identical(getinfo(out, "feature_type"), dm_types),
        "DMatrix slice lost feature names or native categorical types.")
  out
}

# Explicitly tune the Tweedie power as part of the model's likelihood.
# The objective optimized by the trees remains reg:tweedie; the Optuna study
# selects hyperparameters by the mean of the five ordered validation Ginis.
suggest_params <- function(trial) {
  list(
    nrounds = as.integer(trial$suggest_int("nrounds", 100L, 400L, step = 25L)),
    tweedie_variance_power = as.numeric(trial$suggest_float("tweedie_variance_power", 1.15, 1.90)),
    max_depth = as.integer(trial$suggest_int("max_depth", 3L, 8L)),
    eta = as.numeric(trial$suggest_float("eta", 0.025, 0.15, log = TRUE)),
    min_child_weight = as.numeric(trial$suggest_float("min_child_weight", 10, 500, log = TRUE)),
    subsample = as.numeric(trial$suggest_float("subsample", 0.65, 1)),
    colsample_bytree = as.numeric(trial$suggest_float("colsample_bytree", 0.65, 1)),
    lambda = as.numeric(trial$suggest_float("lambda", 0.1, 50, log = TRUE)),
    alpha = as.numeric(trial$suggest_float("alpha", 0.001, 10, log = TRUE))
  )
}

xgb_params <- function(hyper, run_seed) {
  c(list(objective = "reg:tweedie", tree_method = "hist",
         nthread = n_threads, seed = run_seed, verbosity = 0L,
         disable_default_eval_metric = 1L),
    hyper[setdiff(names(hyper), "nrounds")])
}

cross_validate <- function(hyper) {
  pred <- rep(NA_real_, nrow(train))
  ginis <- numeric(n_folds)
  for (k in seq_len(n_folds)) {
    id <- folds[[k]]
    dfit <- slice_dm(fold_train[[k]])
    dval <- slice_dm(id)
    check(isTRUE(all.equal(as.numeric(getinfo(dfit, "weight")),
                           train$earned_exposure[fold_train[[k]]], tolerance = 1e-6)),
          "Exposure weights did not survive DMatrix slicing.")
    fit <- xgb.train(params = xgb_params(hyper, seed + k), data = dfit,
                     nrounds = hyper$nrounds, verbose = 0)
    pp <- as.numeric(predict(fit, dval))
    check(length(pp) == length(id) && all(is.finite(pp) & pp > 0),
          "Nonpositive or invalid Tweedie predictions.")
    pred[id] <- pp
    ginis[k] <- ordered_gini(train$reported_incurred_loss[id],
                             train$earned_exposure[id], pp,
                             train$incumbent_premium[id])
    rm(dfit, dval, fit)
    invisible(gc(verbose = FALSE))
    cat(sprintf("    fold %d | ordered Gini: %.5f\n", k, ginis[k]))
  }
  check(!anyNA(pred), "Every training term must receive one out-of-fold prediction.")
  list(value = mean(ginis), fold_ginis = ginis, predictions = pred)
}

# The ask/tell API avoids passing an R callback onto a Python thread.
# Single sequential TPE optimizer; XGBoost itself uses multiple CPU threads.
study <- optuna$create_study(direction = "maximize",
                             sampler = optuna$samplers$TPESampler(seed = seed))
study$enqueue_trial(list(nrounds = 200L, tweedie_variance_power = 1.5,
                         max_depth = 5L, eta = 0.06, min_child_weight = 50,
                         subsample = 0.85, colsample_bytree = 0.85,
                         lambda = 1, alpha = 0.01))

trials <- vector("list", n_trials)
best_value <- -Inf
best_hyper <- NULL
best_oof <- NULL
best_trial <- NA_integer_
cat("\nOptuna trials:", n_trials, "| folds per trial:", n_folds,
    "| XGBoost threads:", n_threads, "\n")
for (i in seq_len(n_trials)) {
  trial <- study$ask()
  hyper <- suggest_params(trial)
  cat(sprintf("\nTrial %d / %d | p = %.3f | depth = %d | rounds = %d\n",
              i, n_trials, hyper$tweedie_variance_power, hyper$max_depth, hyper$nrounds))
  start <- Sys.time()
  cv <- cross_validate(hyper)
  study$tell(trial, as.numeric(cv$value))

  fold_results <- as.list(setNames(cv$fold_ginis, paste0("gini_fold_", seq_len(n_folds))))
  trials[[i]] <- as.data.frame(c(list(trial = as.integer(trial$number),
                                    mean_ordered_gini = cv$value),
                               hyper, fold_results,
                               list(seconds = as.numeric(difftime(Sys.time(), start, units = "secs")))))
  write.csv(do.call(rbind, trials[seq_len(i)]),
            file.path(output_dir, "optuna_trials.csv"), row.names = FALSE)
  if (cv$value > best_value) {
    best_value <- cv$value
    best_hyper <- hyper
    best_oof <- cv$predictions
    best_trial <- as.integer(trial$number)
    # Checkpoint the best completed trial after each improvement.
    saveRDS(list(trial = best_trial, mean_ordered_gini = best_value, hyperparameters = best_hyper),
            file.path(output_dir, "best_cv_params.rds"))
  }
  cat(sprintf("  Mean %.5f | best %.5f\n", cv$value, best_value))
  rm(cv)
}

check(abs(as.numeric(study$best_value) - best_value) < 1e-10,
      "Optuna's best objective value failed to reconcile.")
cat("\nBest trial:", best_trial, "| Mean fold ordered Gini:", round(best_value, 5), "\n")
print(best_hyper)

# Out-of-fold performance is the tuning diagnostic, not the final holdout.
oof <- data.frame(account_id = train$account_id, policy_id = train$policy_id,
                  vehicle_id = train$vehicle_id, policy_year = train$policy_year,
                  fold = fold_id, exposure = train$earned_exposure,
                  reported_incurred_loss = train$reported_incurred_loss,
                  incumbent_premium = train$incumbent_premium, challenger_pp = best_oof)
saveRDS(oof, file.path(output_dir, "best_oof_predictions.rds"))
cv_summary <- data.frame(
  metric = c("mean_fold_ordered_gini", "pooled_oof_ordered_gini",
             "pooled_oof_absolute_incumbent", "pooled_oof_absolute_challenger"),
  value = c(best_value,
            ordered_gini(oof$reported_incurred_loss, oof$exposure, oof$challenger_pp, oof$incumbent_premium),
            absolute_gini(oof$reported_incurred_loss, oof$exposure, oof$incumbent_premium),
            absolute_gini(oof$reported_incurred_loss, oof$exposure, oof$challenger_pp))
)
write.csv(cv_summary, file.path(output_dir, "best_cv_summary.csv"), row.names = FALSE)
print(cv_summary)

# Lock the final model: identical selected hyperparameters, fit on all Y1-Y4.
model <- xgb.train(params = xgb_params(best_hyper, seed), data = dm,
                   nrounds = best_hyper$nrounds, verbose = 0)
xgb.save(model, file.path(output_dir, "student_proxy_xgb.ubj"))
write.csv(xgb.importance(model = model),
          file.path(output_dir, "feature_importance.csv"), row.names = FALSE)
saveRDS(list(group_id = group_id, valuation_date = valuation_date,
             hyperparameters = best_hyper, best_trial = best_trial,
             best_cv_gini = best_value, seed = seed, n_folds = n_folds,
             feature_names = features, factor_levels = spec$factor_levels),
        file.path(output_dir, "fitted_model_metadata.rds"))

# Only now read Year 5 feature data; not the evaluation target.
rm(dm, train, oof, best_oof)
invisible(gc(verbose = FALSE))
score <- readRDS(file.path(output_dir, "scoring_features.rds"))
check(!anyDuplicated(score$vehicle_id) &&
        all(score$policy_year == scoring_year) &&
        all(features %in% names(score)), "Invalid Year 5 scoring population.")
for (field in spec$categorical_features) {
  check(identical(levels(score[[field]]), spec$factor_levels[[field]]),
        paste("Mismatched factor levels:", field))
}
dscore <- xgb.DMatrix(as.data.frame(score[, features, drop = FALSE]),
                      missing = NA, nthread = n_threads)
check(identical(getinfo(dscore, "feature_name"), features) &&
        identical(getinfo(dscore, "feature_type"), dm_types),
      "Scoring DMatrix does not match training feature types and order.")
prediction <- as.numeric(predict(model, dscore))
check(length(prediction) == nrow(score) && all(is.finite(prediction) & prediction > 0),
      "Invalid prospective Tweedie predictions.")

predictions <- data.frame(vehicle_id = score$vehicle_id, policy_id = score$policy_id,
                          account_id = score$account_id, policy_year = score$policy_year,
                          incumbent_premium = score$incumbent_premium,
                          challenger_pp = prediction)
write.csv(predictions, file.path(output_dir, "year5_predictions.csv"), row.names = FALSE)
cat("\n============================================================\n")
cat("MODEL TUNED AND PROSPECTIVE PREDICTIONS SAVED\n")
cat("============================================================\n")
cat("Year 5 vehicles scored:", format(nrow(predictions), big.mark = ","), "\n")
cat("No base rate adjustment applied. No hidden outcomes accessed.\n")
cat("Run 03_evaluate_year5.R for the final evaluation.\n")
