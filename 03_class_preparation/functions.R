# Instructor-only helpers for class preparation.

class_inputs <- function(run) {
  p <- run$parameters
  seeds <- p$group_seeds
  stopifnot(length(p$class_type) == 1L, p$class_type %in% c("test", "live"),
            is.character(p$reuse_from_version), length(p$reuse_from_version) == 1L,
            !is.na(p$reuse_from_version),
            length(p$class_id) == 1L, grepl("^[A-Za-z0-9_-]+$", p$class_id),
            length(p$year4_sample_rate) == 1L, is.finite(p$year4_sample_rate),
            p$year4_sample_rate > 0, p$year4_sample_rate < 1,
            length(seeds) > 0L, !is.null(names(seeds)), !anyDuplicated(names(seeds)),
            all(grepl("^group_[0-9]{2,}$", names(seeds))),
            all(is.finite(seeds)), all(seeds == trunc(seeds)),
            all(seeds >= 0 & seeds <= .Machine$integer.max), !anyDuplicated(seeds))
  base <- run$inputs[["02_baseline_development"]]
  stopifnot(file.exists(file.path(base, "FINALIZED")))
  base_config <- dget(file.path(base, "run_config.R"))
  stopifnot(identical(base_config$input_versions[["01_population_simulation"]],
                      run$input_versions[["01_population_simulation"]]),
            identical(as.integer(base_config$parameters$baseline_years), 1:3),
            base_config$parameters$update_year == 4L,
            base_config$parameters$evaluation_year == 5L)
  out <- list(
    base = base, baseline = file.path(base, "data", "baseline.sqlite"),
    pool = file.path(base, "private", "history_pool.sqlite"),
    evaluation = file.path(base, "data", "year5_features.sqlite"),
    old_work = file.path(base, "old_work"),
    groups = file.path(run$directory, "groups"))
  stopifnot(all(file.exists(unlist(out[c("baseline", "pool", "evaluation")]))))
  out
}

# An explicit whitelist: no truth, extracts, run metadata, or other instructor files.
reference_files <- c(
  "indications/R/01_pull_indication_data.R",
  "indications/sql/01_incurred_loss_triangle.sql",
  "indications/sql/02_claim_count_triangle.sql",
  "indications/sql/03_loss_valuation_summary.sql",
  "indications/workbooks/indication_baseline.xlsx",
  "indications/workbooks/indication_template.xlsx",
  "model/R/01_prepare_model_data.R",
  "model/R/02_fit_incumbent_model.R",
  "model/R/03_score_incumbent_model.R",
  "model/R/incumbent_scoring_functions.R",
  "model/sql/00_policy_year_scope.sql",
  "model/sql/01_vehicle_policy.sql",
  "model/sql/02_driver_summary.sql",
  "model/sql/03_vehicle_losses.sql",
  "model/incumbent/incumbent_ols_model.rds",
  "model/incumbent/incumbent_pricing_exhibit.csv"
)
package_files <- c("data/history.sqlite", "data/evaluation.sqlite",
                   file.path("old_work", reference_files))

# Exact student table/column whitelist, independent of SQLite source DDL.
feature_schema <- list(
  accounts = "account_id",
  policy_terms = c("policy_id", "account_id", "policy_year", "effective_date",
    "expiration_date", "credit_score", "payment_plan", "autopay_ind", "multi_policy_ind",
    "bi_limit_per_person", "bi_limit_per_accident", "pd_limit"),
  vehicles = c("vehicle_id", "policy_id", "vehicle_age", "vehicle_value", "body_type",
    "annual_mileage", "vehicle_use", "performance_class", "safety_class", "zip_code",
    "full_coverage_ind"),
  drivers = c("driver_id", "policy_id", "driver_age", "marital_status"),
  driver_history = c("driver_id", "policy_id", "event_id", "event_type", "event_date"))
history_schema <- feature_schema
history_schema$vehicles <- c(feature_schema$vehicles, "coverage_effective_date",
                             "coverage_expiration_date", "earned_exposure")
history_schema$claims <- c("claim_id", "vehicle_id", "policy_id", "accident_date", "report_date")
history_schema$claim_transactions <- c("transaction_id", "claim_id", "transaction_date",
  "transaction_sequence", "transaction_type", "paid_loss_change", "case_reserve_change", "claim_status")
keys <- list(accounts = "account_id", policy_terms = "policy_id",
             vehicles = c("policy_id", "vehicle_id"), drivers = c("policy_id", "driver_id"),
             driver_history = c("policy_id", "driver_id", "event_id"),
             claims = "claim_id", claim_transactions = "transaction_id")

schema_matches <- function(con, schema) {
  objects <- dbGetQuery(con, "SELECT type, name FROM sqlite_master WHERE name NOT LIKE 'sqlite_%'")
  if (any(!objects$type %in% c("table", "index")) ||
      !setequal(objects$name[objects$type == "table"], names(schema))) return(FALSE)
  all(vapply(names(schema), function(table) {
    info <- dbGetQuery(con, paste0("PRAGMA table_info(", table, ")"))
    pk <- info[info$pk > 0, , drop = FALSE]
    identical(info$name, schema[[table]]) &&
      identical(pk$name[order(pk$pk)], keys[[table]])
  }, logical(1)))
}

copy_one <- function(from, to) {
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(from, to, overwrite = FALSE)) stop("Could not copy: ", from, call. = FALSE)
}

year4_accounts <- function(pool_path) {
  con <- dbConnect(SQLite(), pool_path, flags = SQLITE_RO)
  on.exit(dbDisconnect(con))
  dbGetQuery(con, "SELECT DISTINCT account_id FROM policy_terms WHERE policy_year = 4 ORDER BY account_id")$account_id
}

draw_accounts <- function(frame, seed, rate) {
  set.seed(seed)
  n <- as.integer(round(length(frame) * rate))
  stopifnot(n > 0L, n < length(frame))
  frame[sample.int(length(frame), n, replace = FALSE)]
}

# The connection holds the destination as main, plus the source pool.
# All selection tables are temporary and can never appear in the student file.
prepare_selection <- function(con, pool_path, sample_accounts, cutoff) {
  stopifnot(file.exists(pool_path))
  dbExecute(con, "ATTACH DATABASE ? AS pool", params = list(pool_path))
  dbExecute(con, "CREATE TEMP TABLE selected_year4 (account_id TEXT PRIMARY KEY)")
  if (length(sample_accounts)) {
    dbExecute(con, "INSERT INTO temp.selected_year4 (account_id) VALUES (?)",
              params = list(sample_accounts))
  }
  dbExecute(con, paste(
    "CREATE TEMP TABLE chosen_policies AS",
    "SELECT p.policy_id, p.account_id FROM pool.policy_terms p",
    "LEFT JOIN temp.selected_year4 y ON p.account_id = y.account_id",
    "WHERE p.policy_year BETWEEN 1 AND 3 OR (p.policy_year = 4 AND y.account_id IS NOT NULL)"))
  dbExecute(con, "CREATE UNIQUE INDEX temp.idx_chosen_policy ON chosen_policies(policy_id)")
  dbExecute(con, paste(
    "CREATE TEMP TABLE chosen_accounts AS SELECT DISTINCT account_id FROM temp.chosen_policies"))
  dbExecute(con, "CREATE UNIQUE INDEX temp.idx_chosen_account ON chosen_accounts(account_id)")
  dbExecute(con, paste(
    "CREATE TEMP TABLE chosen_claims AS SELECT c.claim_id FROM pool.claims c",
    "JOIN temp.chosen_policies p ON c.policy_id = p.policy_id WHERE c.report_date <= ?"),
    params = list(cutoff))
  dbExecute(con, "CREATE UNIQUE INDEX temp.idx_chosen_claim ON chosen_claims(claim_id)")
  cutoff_sql <- as.character(dbQuoteString(con, cutoff))
  c(accounts = "SELECT a.* FROM pool.accounts a JOIN temp.chosen_accounts s USING (account_id)",
    policy_terms = "SELECT p.* FROM pool.policy_terms p JOIN temp.chosen_policies s USING (policy_id)",
    vehicles = "SELECT v.* FROM pool.vehicles v JOIN temp.chosen_policies s USING (policy_id)",
    drivers = "SELECT d.* FROM pool.drivers d JOIN temp.chosen_policies s USING (policy_id)",
    driver_history = "SELECT h.* FROM pool.driver_history h JOIN temp.chosen_policies s USING (policy_id)",
    claims = "SELECT c.* FROM pool.claims c JOIN temp.chosen_claims s USING (claim_id)",
    claim_transactions = paste("SELECT t.* FROM pool.claim_transactions t",
      "JOIN temp.chosen_claims s USING (claim_id) WHERE t.transaction_date <=", cutoff_sql))
}

# Reuse the finalized pool's relational constraints and indexes, NOT its data file.
build_history <- function(path, pool_path, sample_accounts, cutoff) {
  con <- dbConnect(SQLite(), path)
  on.exit(dbDisconnect(con))
  dbExecute(con, "PRAGMA foreign_keys = ON")
  queries <- prepare_selection(con, pool_path, sample_accounts, cutoff)
  ddl <- dbGetQuery(con, "SELECT type, name, sql FROM pool.sqlite_master WHERE sql IS NOT NULL")
  stopifnot(setequal(ddl$name[ddl$type == "table"], names(history_schema)),
            all(ddl$type %in% c("table", "index")))
  dbWithTransaction(con, {
    for (table in names(history_schema)) {
      dbExecute(con, ddl$sql[ddl$type == "table" & ddl$name == table])
      dbExecute(con, paste("INSERT INTO main.", table, " ", queries[[table]], sep = ""))
    }
    for (sql in ddl$sql[ddl$type == "index"]) dbExecute(con, sql)
  })
  stopifnot(schema_matches(con, history_schema),
            nrow(dbGetQuery(con, "PRAGMA foreign_key_check")) == 0L)
}

# Exact SQL set comparison, including NULL and REAL values, plus row counts.
# Primary keys are checked separately by schema_matches().
same_selection <- function(con, table, expected_sql) {
  sql <- paste0("WITH expected AS (", expected_sql, "), ",
    "missing AS (SELECT * FROM expected EXCEPT SELECT * FROM main.", table, "), ",
    "extra AS (SELECT * FROM main.", table, " EXCEPT SELECT * FROM expected) ",
    "SELECT (SELECT COUNT(*) FROM missing) AS missing, ",
    "(SELECT COUNT(*) FROM extra) AS extra")
  result <- dbGetQuery(con, sql)
  result$missing == 0 && result$extra == 0
}

date_bounds <- function(paths) {
  read_end <- function(path) {
    con <- dbConnect(SQLite(), path, flags = SQLITE_RO)
    on.exit(dbDisconnect(con))
    dbGetQuery(con, "SELECT MAX(expiration_date) AS cutoff FROM policy_terms")$cutoff
  }
  c(baseline = read_end(paths$baseline), update = read_end(paths$pool))
}

# Persistent audit, with no per-check console spam.
class_checks <- function(run, step) {
  path <- file.path(run$directory, "validation.csv")
  rows <- if (file.exists(path)) read.csv(path, colClasses = "character") else NULL
  if (!is.null(rows)) rows <- rows[rows$step != step, , drop = FALSE]
  function(ok, group, label, expected = "TRUE", actual = isTRUE(ok)) {
    rows <<- rbind(rows, data.frame(step = step, group = group, check = label,
      expected = as.character(expected), actual = as.character(actual),
      status = if (isTRUE(ok)) "PASS" else "FAIL"))
    write.csv(rows, path, row.names = FALSE)
    if (!isTRUE(ok)) {
      record_step(run, paste0(step, ".R"), "FAIL", paste(group, label))
      stop(group, ": ", label, ". Review ", path, call. = FALSE)
    }
    invisible(TRUE)
  }
}
