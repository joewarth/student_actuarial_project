# =============================================================================
# 02_build_student_databases.R
# INSTRUCTOR ONLY -- convert validated student-facing RDS bundles into SQLite.
#
# From the project root (all generated groups, or a specific group):
#   Rscript.exe student_data/R/02_build_student_databases.R
#   Rscript.exe student_data/R/02_build_student_databases.R group_01
#
# Inputs: student_data/data/output/ only.
# Outputs: student_data/data/sqlite/
#   common/baseline.sqlite
#   common/year5_features.sqlite
#   groups/<group_id>/history.sqlite
#
# Never read instructor-only outcomes or sampling manifests. Existing databases
# are verified and reused, never silently overwritten. The historical bundle is
# cumulative; do not append the baseline database to it.
# =============================================================================

if (!requireNamespace("DBI", quietly = TRUE) ||
    !requireNamespace("RSQLite", quietly = TRUE)) {
  stop("Install DBI and RSQLite in the project renv environment before proceeding.",
       call. = FALSE)
}
library(here)

input_root <- here("student_data", "data", "output")
database_root <- here("student_data", "data", "sqlite")

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(paste("FAILED:", message), call. = FALSE)
}
qident <- function(con, x) as.character(DBI::dbQuoteIdentifier(con, x))

# =============================================================================
# 1. Explicit student database schema
# =============================================================================

# Names and ordering match the approved RDS whitelist from script 01.
# SQLite dates are stored as ISO YYYY-MM-DD TEXT for reliable SQL comparisons.
# Missing rating characteristics are SQL NULL, not zero or a sentinel.
# Monetary values are stored in dollars as REAL, preserving source precision.
TEXT <- "TEXT"
INTEGER <- "INTEGER"
REAL <- "REAL"
DATE <- "DATE"                 # Logical R type; physically SQLite TEXT.

schemas <- list(
  accounts = c(account_id = TEXT),
  policy_terms = c(
    policy_id = TEXT, account_id = TEXT, policy_year = INTEGER,
    effective_date = DATE, expiration_date = DATE, credit_score = INTEGER,
    payment_plan = TEXT, autopay_ind = INTEGER, multi_policy_ind = INTEGER,
    bi_limit_per_person = INTEGER, bi_limit_per_accident = INTEGER,
    pd_limit = INTEGER
  ),
  vehicles = c(
    vehicle_id = TEXT, policy_id = TEXT, vehicle_age = INTEGER,
    vehicle_value = REAL, body_type = TEXT, annual_mileage = INTEGER,
    vehicle_use = TEXT, performance_class = TEXT, safety_class = TEXT,
    zip_code = TEXT, full_coverage_ind = INTEGER
  ),
  drivers = c(
    driver_id = TEXT, policy_id = TEXT, driver_age = INTEGER,
    marital_status = TEXT
  ),
  driver_history = c(
    driver_id = TEXT, policy_id = TEXT, event_id = TEXT,
    event_type = TEXT, event_date = DATE
  ),
  claims = c(
    claim_id = TEXT, vehicle_id = TEXT, policy_id = TEXT,
    accident_date = DATE, report_date = DATE
  ),
  claim_transactions = c(
    transaction_id = TEXT, claim_id = TEXT, transaction_date = DATE,
    transaction_sequence = INTEGER, transaction_type = TEXT,
    paid_loss_change = REAL, case_reserve_change = REAL, claim_status = TEXT
  )
)

historical_vehicle_fields <- c(coverage_effective_date = DATE,
                               coverage_expiration_date = DATE,
                               earned_exposure = REAL)

primary_keys <- list(
  accounts = "account_id",
  policy_terms = "policy_id",
  vehicles = c("policy_id", "vehicle_id"),
  drivers = c("policy_id", "driver_id"),
  driver_history = c("policy_id", "driver_id", "event_id"),
  claims = "claim_id",
  claim_transactions = "transaction_id"
)

nullable <- list(
  policy_terms = "credit_score",
  vehicles = c("annual_mileage", "vehicle_value"),
  drivers = "marital_status"
)

table_constraints <- list(
  accounts = character(),
  policy_terms = c(
    "FOREIGN KEY (account_id) REFERENCES accounts(account_id)",
    "CHECK (policy_year BETWEEN 1 AND 5)",
    "CHECK (effective_date <= expiration_date)",
    "CHECK (credit_score BETWEEN 300 AND 850)",
    "CHECK (autopay_ind IN (0, 1))",
    "CHECK (multi_policy_ind IN (0, 1))",
    "CHECK (bi_limit_per_person > 0)",
    "CHECK (bi_limit_per_accident >= bi_limit_per_person)",
    "CHECK (pd_limit > 0)"
  ),
  vehicles = c(
    "FOREIGN KEY (policy_id) REFERENCES policy_terms(policy_id)",
    "CHECK (vehicle_age >= 0)",
    "CHECK (vehicle_value > 0)",
    "CHECK (annual_mileage > 0)",
    "CHECK (zip_code GLOB '[0-9][0-9][0-9][0-9][0-9]')",
    "CHECK (full_coverage_ind IN (0, 1))"
  ),
  drivers = c(
    "FOREIGN KEY (policy_id) REFERENCES policy_terms(policy_id)",
    "CHECK (driver_age >= 16)"
  ),
  driver_history = c(
    "FOREIGN KEY (policy_id, driver_id) REFERENCES drivers(policy_id, driver_id)",
    "CHECK (event_type IN ('at_fault_accident', 'minor_violation', 'major_violation'))"
  ),
  claims = c(
    "FOREIGN KEY (policy_id, vehicle_id) REFERENCES vehicles(policy_id, vehicle_id)",
    "CHECK (accident_date <= report_date)"
  ),
  claim_transactions = c(
    "FOREIGN KEY (claim_id) REFERENCES claims(claim_id)",
    "UNIQUE (claim_id, transaction_sequence)",
    "CHECK (transaction_sequence >= 1)",
    "CHECK (paid_loss_change >= 0)",
    "CHECK (claim_status IN ('open', 'closed'))",
    "CHECK (transaction_type IN ('first_notice', 'payment_and_review', 'reserve_review', 'closure'))"
  )
)

historical_vehicle_constraints <- c(
  "CHECK (coverage_effective_date <= coverage_expiration_date)",
  "CHECK (earned_exposure > 0 AND earned_exposure <= 1)"
)

# Support the typical student SQL joins, prior history calculations, and
# accident/valuation-date filters. Primary key and UNIQUE indexes are automatic.
indexes <- list(
  policy_terms = c("CREATE INDEX idx_policy_account ON policy_terms(account_id)",
                   "CREATE INDEX idx_policy_year ON policy_terms(policy_year)"),
  vehicles = "CREATE INDEX idx_vehicle_id ON vehicles(vehicle_id)",
  drivers = "CREATE INDEX idx_driver_id ON drivers(driver_id)",
  driver_history = "CREATE INDEX idx_driver_history_date ON driver_history(driver_id, event_date)",
  claims = c("CREATE INDEX idx_claim_vehicle ON claims(policy_id, vehicle_id)",
             "CREATE INDEX idx_claim_report ON claims(report_date)",
             "CREATE INDEX idx_claim_accident ON claims(accident_date)"),
  claim_transactions = "CREATE INDEX idx_transaction_date ON claim_transactions(transaction_date, claim_id)"
)

bundle_schema <- function(historical) {
  selected <- schemas
  if (historical) {
    selected$vehicles <- c(selected$vehicles, historical_vehicle_fields)
  } else {
    selected$claims <- NULL
    selected$claim_transactions <- NULL
  }
  selected
}

# =============================================================================
# 2. Load and normalize the already validated student tables
# =============================================================================

# The explicit conversion also makes the read-back comparison type-stable.
# No rating information or loss amount is changed here. Integer conversion
# fails rather than silently rounding/truncating a fractional source value.
normalize_table <- function(data, schema, name) {
  check(identical(names(data), names(schema)),
        paste(name, "contains exactly the approved columns in expected order"))
  out <- as.data.frame(data, stringsAsFactors = FALSE)
  for (field in names(schema)) {
    values <- out[[field]]
    typ <- schema[[field]]
    if (typ == DATE) {
      raw <- if (inherits(values, "Date")) format(values, "%Y-%m-%d") else as.character(values)
      # Use the format explicitly so malformed input can never be guessed.
      parsed <- as.Date(raw, format = "%Y-%m-%d")
      check(all(is.na(raw) | (!is.na(parsed) & format(parsed, "%Y-%m-%d") == raw)),
            paste(name, field, "contains only valid ISO dates"))
      out[[field]] <- raw
    } else if (typ == TEXT) {
      out[[field]] <- as.character(values)
    } else if (typ == INTEGER) {
      num <- suppressWarnings(as.numeric(values))
      check(all(is.na(values) | (is.finite(num) & num == trunc(num) &
                                  num >= -.Machine$integer.max &
                                  num <= .Machine$integer.max)),
            paste(name, field, "is integer-valued"))
      out[[field]] <- as.integer(num)
    } else if (typ == REAL) {
      num <- suppressWarnings(as.numeric(values))
      check(all(is.na(values) | is.finite(num)), paste(name, field, "is finite numeric"))
      out[[field]] <- num
    } else {
      stop("Unknown schema type: ", typ, call. = FALSE)
    }
  }
  nonmissing <- setdiff(names(schema), nullable[[name]])
  check(!anyNA(out[nonmissing]), paste(name, "has no missing required fields"))
  check(!anyNA(out[primary_keys[[name]]]) && !anyDuplicated(out[primary_keys[[name]]]),
        paste(name, "primary key is unique and nonmissing"))
  rownames(out) <- NULL
  out
}

load_bundle <- function(path, historical) {
  selected <- bundle_schema(historical)
  check(dir.exists(path), paste("Input bundle exists:", path))
  expected_files <- paste0(names(selected), ".rds")
  actual_files <- list.files(path, pattern = "[.]rds$", ignore.case = TRUE)
  check(setequal(actual_files, expected_files),
        paste("No extra or missing RDS files in", path))
  out <- lapply(names(selected), function(nm) {
    normalize_table(readRDS(file.path(path, paste0(nm, ".rds"))), selected[[nm]], nm)
  })
  names(out) <- names(selected)
  out
}

# =============================================================================
# 3. Create relational tables and write rows
# =============================================================================

create_sql <- function(con, table, schema, historical) {
  fields <- names(schema)
  physical <- ifelse(schema == DATE, TEXT, schema)
  required <- !fields %in% nullable[[table]]
  columns <- paste(qident(con, fields), physical, ifelse(required, "NOT NULL", ""))
  pk <- paste0("PRIMARY KEY (", paste(qident(con, primary_keys[[table]]), collapse = ", "), ")")
  constraints <- table_constraints[[table]]
  if (historical && table == "vehicles") {
    constraints <- c(constraints, historical_vehicle_constraints)
  }
  paste0("CREATE TABLE ", qident(con, table),
         " (", paste(c(columns, pk, constraints), collapse = ", "), ")")
}

write_database <- function(con, bundle, historical) {
  selected <- bundle_schema(historical)
  DBI::dbWithTransaction(con, {
    for (table in names(selected)) {
      DBI::dbExecute(con, create_sql(con, table, selected[[table]], historical))
      written <- DBI::dbAppendTable(con, table, bundle[[table]])
      check(as.numeric(written) == nrow(bundle[[table]]), paste("Inserted all rows into", table))
      cat("  Loaded", table, ":", format(nrow(bundle[[table]]), big.mark = ","), "\n")
    }
    for (table in names(selected)) {
      for (sql in indexes[[table]]) DBI::dbExecute(con, sql)
    }
  })
}

# =============================================================================
# 4. Validate the actual SQLite files
# =============================================================================

# Full row-by-row round-trip comparisons verify dates, all student features,
# NULLs and dollar amounts, not merely row counts. Tables are sorted by primary
# key for comparison; database queries do not otherwise guarantee row order.
canonical <- function(data, key) {
  idx <- do.call(order, c(unname(as.list(data[key])), list(method = "radix")))
  data <- data[idx, , drop = FALSE]
  rownames(data) <- NULL
  data
}

validate_database <- function(con, bundle, historical, cutoff = NULL, expected_years) {
  selected <- bundle_schema(historical)
  check(setequal(DBI::dbListTables(con), names(selected)), "Database table whitelist matches")
  check(nrow(DBI::dbGetQuery(con, "PRAGMA foreign_key_check")) == 0L,
        "All database foreign keys are valid")
  ok <- DBI::dbGetQuery(con, "PRAGMA integrity_check")
  check(nrow(ok) == 1L && identical(as.character(ok[[1L]]), "ok"),
        "SQLite integrity check passed")

  # Compare the actual on-disk schema and every value against the student RDS.
  for (table in names(selected)) {
    info <- DBI::dbGetQuery(con, paste0("PRAGMA table_info(", qident(con, table), ")"))
    physical <- ifelse(selected[[table]] == DATE, TEXT, selected[[table]])
    check(identical(info$name, names(selected[[table]])) &&
            identical(as.character(info$type), unname(physical)),
          paste(table, "SQL column names and types match whitelist"))
    pk_fields <- info$name[order(info$pk)][sort(info$pk) > 0]
    check(identical(pk_fields, primary_keys[[table]]), paste(table, "SQL primary key matches"))
    check(all(info$notnull == as.integer(!info$name %in% nullable[[table]])),
          paste(table, "SQL NULL constraints match the approved fields"))

    sql <- paste("SELECT * FROM", qident(con, table))
    loaded <- normalize_table(DBI::dbGetQuery(con, sql), selected[[table]], table)
    expected <- canonical(bundle[[table]], primary_keys[[table]])
    observed <- canonical(loaded, primary_keys[[table]])
    # SQLite REAL preserves doubles; NULLs return as NA; dates are ISO TEXT.
    check(identical(observed, expected), paste(table, "all values match the RDS source"))
    cat("  PASS |", table, "|", format(nrow(observed), big.mark = ","), "rows\n")
    rm(loaded, observed, expected)
  }

  year_lookup <- DBI::dbGetQuery(con, "SELECT DISTINCT policy_year FROM policy_terms ORDER BY policy_year")
  check(identical(as.integer(year_lookup$policy_year), as.integer(expected_years)),
        "Policy-year scope matches intended dataset")
  prior_events <- DBI::dbGetQuery(con, paste(
    "SELECT COUNT(*) AS invalid FROM driver_history h",
    "JOIN policy_terms p ON h.policy_id = p.policy_id",
    "WHERE h.event_date >= p.effective_date",
    "OR h.event_date < date(p.effective_date, '-3 years')"
  ))
  check(prior_events$invalid[[1L]] == 0, "Driver history contains only prior three-year events")

  if (historical) {
    cutoff <- format(as.Date(cutoff), "%Y-%m-%d")
    # Independent SQL valuation-date and transaction-balance checks.
    invalid_claims <- DBI::dbGetQuery(con, paste(
      "SELECT COUNT(*) AS invalid FROM claims c",
      "JOIN vehicles v ON c.policy_id = v.policy_id AND c.vehicle_id = v.vehicle_id",
      "WHERE c.report_date > ? OR c.accident_date < v.coverage_effective_date",
      "OR c.accident_date > v.coverage_expiration_date"
    ), params = list(cutoff))
    invalid_transactions <- DBI::dbGetQuery(con, paste(
      "SELECT COUNT(*) AS invalid FROM claim_transactions t",
      "JOIN claims c ON t.claim_id = c.claim_id",
      "WHERE t.transaction_date > ? OR t.transaction_date < c.report_date"
    ), params = list(cutoff))
    check(invalid_claims$invalid[[1L]] == 0 && invalid_transactions$invalid[[1L]] == 0,
          "Claims and transactions respect the historical valuation cutoff")
    balances <- DBI::dbGetQuery(con, paste(
      "SELECT COUNT(*) AS invalid FROM (",
      "SELECT claim_id, SUM(ROUND(case_reserve_change * 100)) AS outstanding",
      "FROM claim_transactions GROUP BY claim_id HAVING outstanding < 0)"
    ))
    check(balances$invalid[[1L]] == 0, "Historical case reserve balances are nonnegative")
    incurred <- DBI::dbGetQuery(con, paste(
      "SELECT SUM(paid_loss_change) AS paid_loss,",
      "SUM(case_reserve_change) AS outstanding_case_reserve,",
      "SUM(paid_loss_change + case_reserve_change) AS reported_incurred",
      "FROM claim_transactions"
    ))
    cat("  Reported incurred loss: $",
        format(round(incurred$reported_incurred, 2), big.mark = ",", scientific = FALSE),
        "\n", sep = "")
  } else {
    check(!any(c("claims", "claim_transactions") %in% DBI::dbListTables(con)) &&
            !any(names(historical_vehicle_fields) %in% DBI::dbListFields(con, "vehicles")),
          "Year 5 contains no claim or realized exposure fields")
    cat("  PASS | Prospective feature-only evaluation database\n")
  }
}

# =============================================================================
# 5. Build or verify an existing database without overwriting
# =============================================================================

build_one <- function(input_path, database_path, historical, cutoff = NULL, expected_years) {
  cat("\n============================================================\n")
  cat("Database:", database_path, "\n")
  cat("============================================================\n")
  bundle <- load_bundle(input_path, historical)
  dir.create(dirname(database_path), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(database_path)) {
    # Reruns verify an existing database and keep it unchanged. In particular,
    # do not overwrite a later database enriched with incumbent premium fields.
    cat("Existing database found; verifying rather than overwriting.\n")
    con <- DBI::dbConnect(RSQLite::SQLite(), dbname = database_path,
                          flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    validate_database(con, bundle, historical, cutoff, expected_years)
  } else {
    # Work on a temporary SQLite file in the destination directory. Only rename
    # to the final filename after successful commit, validation and disconnect.
    temp_db <- tempfile("student_", tmpdir = dirname(database_path), fileext = ".sqlite")
    con <- DBI::dbConnect(RSQLite::SQLite(), dbname = temp_db)
    on.exit({
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
      unlink(c(temp_db, paste0(temp_db, c("-journal", "-wal", "-shm"))))
    }, add = TRUE)
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
    check(DBI::dbGetQuery(con, "PRAGMA foreign_keys")[[1L]][1L] == 1L,
          "SQLite foreign key enforcement enabled")
    write_database(con, bundle, historical)
    validate_database(con, bundle, historical, cutoff, expected_years)
    DBI::dbDisconnect(con)
    check(!file.exists(database_path), "Destination still does not exist")
    if (!file.rename(temp_db, database_path)) stop("Could not install: ", database_path, call. = FALSE)
  }
  cat("PASS |", basename(database_path), "|",
      round(file.info(database_path)$size / 1024^2, 1), "MiB\n")
  invisible(TRUE)
}

# =============================================================================
# 6. Execute for requested group(s)
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
group_root <- file.path(input_root, "groups")
if (!dir.exists(group_root)) stop("Generate student RDS bundles first.", call. = FALSE)
available_groups <- sort(list.dirs(group_root, recursive = FALSE, full.names = FALSE))
available_groups <- available_groups[
  dir.exists(file.path(group_root, available_groups, "history"))]
if (length(args)) {
  check(all(args %in% available_groups), "Requested group IDs exist")
  groups <- unique(args)
} else {
  groups <- available_groups
}
check(length(groups) > 0L, "At least one group has been generated")

# Determine historical cutoffs from scheduled term dates in the common baseline
# and common scoring features. No private simulation outputs are read.
baseline_input <- file.path(input_root, "common", "baseline")
evaluation_input <- file.path(input_root, "common", "year5_features")
baseline_policy <- readRDS(file.path(baseline_input, "policy_terms.rds"))
evaluation_policy <- readRDS(file.path(evaluation_input, "policy_terms.rds"))
baseline_cutoff <- max(baseline_policy$expiration_date)
history_cutoff <- min(evaluation_policy$effective_date) - 1
rm(baseline_policy, evaluation_policy)

build_one(baseline_input, file.path(database_root, "common", "baseline.sqlite"),
          TRUE, baseline_cutoff, 1:3)
build_one(evaluation_input, file.path(database_root, "common", "year5_features.sqlite"),
          FALSE, expected_years = 5L)

for (group in groups) {
  build_one(file.path(group_root, group, "history"),
            file.path(database_root, "groups", group, "history.sqlite"),
            TRUE, history_cutoff, 1:4)
}

cat("\n============================================================\n")
cat("ALL STUDENT DATABASES VALIDATED\n")
cat("============================================================\n")
cat("Common baseline and Year 5 databases plus", length(groups), "historical group database(s).\n")
cat("Original student RDS files were not modified.\n")
cat("Instructor-only targets and manifests were not read or exported.\n")
cat("Saved to:", database_root, "\n")
