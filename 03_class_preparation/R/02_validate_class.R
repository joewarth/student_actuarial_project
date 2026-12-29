# Validate every student file and freeze the class when the full roster is ready.
library(DBI)
library(RSQLite)

source("workflow.R")
source("03_class_preparation/functions.R")
run <- load_run("03_class_preparation")
p <- run$parameters
paths <- class_inputs(run)
step <- "02_validate_class"
check <- class_checks(run, step)

roster <- names(p$group_seeds)
frame <- year4_accounts(paths$pool)
cutoffs <- date_bounds(paths)
baseline_cutoff <- unname(cutoffs["baseline"])
update_cutoff <- unname(cutoffs["update"])
expected_sample <- as.integer(round(length(frame) * p$year4_sample_rate))
expected_files <- sort(package_files)
reference_hash <- unname(tools::md5sum(file.path(paths$old_work, reference_files)))
evaluation_hash <- unname(tools::md5sum(paths$evaluation))

# Scope and integrity of the previously validated source databases.
check(identical(sort(list.dirs(paths$groups, recursive = FALSE, full.names = FALSE)),
                sort(roster)), "class", "All and only configured groups exist")
check(!anyNA(reference_hash) && !is.na(evaluation_hash),
      "class", "All inherited reference files exist")

# Verify the original Y1-3 view of the full updated pool. The same selection
# is used to construct every group, hence every group preserves the baseline.
validate_baseline <- function() {
  con <- dbConnect(SQLite(), paths$baseline, flags = SQLITE_RO)
  on.exit(dbDisconnect(con))
  check(schema_matches(con, history_schema), "baseline", "Approved historical schema")
  queries <- prepare_selection(con, paths$pool, character(), baseline_cutoff)
  for (table in names(history_schema)) {
    check(same_selection(con, table, queries[[table]]), "baseline",
          paste(table, "original valuation exactly reproducible from updated pool"))
  }
}
validate_baseline()

# The common evaluation file must contain only prospective features.
evaluation_counts <- function() {
  con <- dbConnect(SQLite(), paths$evaluation, flags = SQLITE_RO)
  on.exit(dbDisconnect(con))
  check(schema_matches(con, feature_schema), "evaluation",
        "Exact five-table prospective schema; no claim or realized exposure fields")
  check(nrow(dbGetQuery(con, "PRAGMA foreign_key_check")) == 0L &&
          identical(dbGetQuery(con, "PRAGMA integrity_check")[[1]], "ok"),
        "evaluation", "SQLite integrity and relationships")
  years <- dbGetQuery(con, "SELECT DISTINCT policy_year FROM policy_terms")$policy_year
  check(identical(as.integer(years), 5L), "evaluation", "Year 5 only")
  check(dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM driver_history h",
    "JOIN policy_terms p USING (policy_id) WHERE h.event_date >= p.effective_date",
    "OR h.event_date < date(p.effective_date, '-3 years')"))$n == 0,
    "evaluation", "All driving events predate inception")
  dbGetQuery(con, paste("SELECT (SELECT COUNT(*) FROM accounts) AS accounts,",
    "(SELECT COUNT(*) FROM vehicles) AS vehicles"))
}
eval_counts <- evaluation_counts()

validate_group <- function(group) {
  folder <- file.path(paths$groups, group)
  check(identical(sort(list.files(folder, recursive = TRUE, all.files = TRUE)),
                  expected_files), group, "Exact student file whitelist")
  check(identical(unname(tools::md5sum(file.path(folder, "old_work", reference_files))),
                  reference_hash), group, "All inherited work matches finalized baseline")
  check(identical(unname(tools::md5sum(file.path(folder, "data", "evaluation.sqlite"))),
                  evaluation_hash), group, "Common prospective database is byte-identical")
  con <- dbConnect(SQLite(), file.path(folder, "data", "history.sqlite"), flags = SQLITE_RO)
  on.exit(dbDisconnect(con))
  check(schema_matches(con, history_schema), group, "Exact historical database schema")
  check(nrow(dbGetQuery(con, "PRAGMA foreign_key_check")) == 0L &&
          identical(dbGetQuery(con, "PRAGMA integrity_check")[[1]], "ok"),
        group, "SQLite integrity and relationships")
  years <- dbGetQuery(con, "SELECT DISTINCT policy_year FROM policy_terms ORDER BY policy_year")$policy_year
  check(identical(as.integer(years), 1:4), group, "Only Years 1-4")
  sampled <- draw_accounts(frame, p$group_seeds[[group]], p$year4_sample_rate)
  actual_accounts <- dbGetQuery(con, "SELECT DISTINCT account_id FROM policy_terms WHERE policy_year = 4")$account_id
  check(length(actual_accounts) == expected_sample && setequal(actual_accounts, sampled),
        group, "Year 4 sample exactly reproduces its configured seed",
        expected_sample, length(actual_accounts))

  queries <- prepare_selection(con, paths$pool, sampled, update_cutoff)
  for (table in names(history_schema)) {
    check(same_selection(con, table, queries[[table]]), group,
          paste(table, "all rows match selected history pool at update valuation"))
  }
  check(dbGetQuery(con, "SELECT COUNT(*) AS n FROM claims WHERE report_date > ?",
                   params = list(update_cutoff))$n == 0 &&
          dbGetQuery(con, "SELECT COUNT(*) AS n FROM claim_transactions WHERE transaction_date > ?",
                     params = list(update_cutoff))$n == 0,
        group, "No claim information after historical valuation")
  check(dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM driver_history h",
    "JOIN policy_terms p USING (policy_id) WHERE h.event_date >= p.effective_date",
    "OR h.event_date < date(p.effective_date, '-3 years')"))$n == 0,
    group, "All driving events predate inception")

  counts <- dbGetQuery(con, paste(
    "SELECT (SELECT COUNT(*) FROM accounts) AS history_accounts,",
    "(SELECT COUNT(*) FROM policy_terms) AS history_policies,",
    "(SELECT COUNT(*) FROM vehicles) AS history_vehicles,",
    "(SELECT COUNT(*) FROM claims) AS reported_claims,",
    "(SELECT SUM(paid_loss_change + case_reserve_change) FROM claim_transactions) AS reported_incurred"))
  data.frame(class_type = p$class_type, class_id = p$class_id, group = group,
             year4_seed = p$group_seeds[[group]], year4_eligible_accounts = length(frame),
             year4_sample_accounts = length(actual_accounts),
             year4_sample_rate = length(actual_accounts) / length(frame),
             counts, evaluation_accounts = eval_counts$accounts,
             evaluation_vehicles = eval_counts$vehicles,
             valuation_date = update_cutoff, row.names = NULL)
}

summary <- do.call(rbind, lapply(roster, validate_group))
# Distinct seeds should create different samples, but explicitly detect any
# accidental identical samples (without storing extra account manifests).
samples <- lapply(p$group_seeds, function(seed) sort(draw_accounts(frame, seed, p$year4_sample_rate)))
distinct_samples <- TRUE
if (length(samples) > 1L) {
  for (i in 2:length(samples)) {
    for (j in seq_len(i - 1L)) {
      if (identical(samples[[i]], samples[[j]])) distinct_samples <- FALSE
    }
  }
}
check(distinct_samples, "class", "Every group has a distinct Year 4 account sample")
write.csv(summary, file.path(run$directory, "class_summary.csv"), row.names = FALSE)
required <- c("class_summary.csv", "validation.csv",
  unlist(lapply(roster, function(group) file.path("groups", group, package_files))))
record_step(run, paste0(step, ".R"), "PASS", paste(p$class_type, p$class_id))
finalize_run(run, required, TRUE)
message("Class finalized: ", run$directory)
message("Class: ", p$class_id, " (", p$class_type, "); groups: ", length(roster))
