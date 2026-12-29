# Stage the common inherited work and extract loss experience.
library(readxl)

source("workflow.R")
source("02_baseline_development/functions.R")
run <- load_run("02_baseline_development")
step <- "03_prepare_baseline_work"
check <- baseline_checks(run, step)

# The supplied workbook is specifically designed for the original three years.
check(identical(as.integer(run$parameters$baseline_years), 1:3),
      "Original experience period", "1:3", paste(run$parameters$baseline_years, collapse = ":"))
check(file.exists(file.path(run$directory, "data", "baseline.sqlite")),
      "Baseline database exists")

template <- file.path(run$root, "02_baseline_development", "templates", "old_work")
destination <- file.path(run$directory, "old_work")
files <- list.files(template, recursive = TRUE, full.names = FALSE)
check(length(files) > 0, "Inherited template files exist")
for (rel in files) {
  from <- file.path(template, rel)
  to <- file.path(destination, rel)
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  # Preserve any workbook already edited in this active run.
  if (!file.exists(to)) {
    if (!file.copy(from, to)) stop("Unable to copy ", rel)
  }
}

run_reference(run, "indications/R/01_pull_indication_data.R")
paths <- paste_inputs(run)

check(all(file.exists(unlist(paths[c("workbook", "loss", "count", "valuation")]))),
      "Workbook and three loss extracts exist")
record_step(run, paste0(step, ".R"), "PASS")
message("Workbook: ", paths$workbook)
message("Next: fit and rerate the incumbent. If the initial loss and count extracts differ, ")
message("paste the updated loss data into the workbook before continuing.")
