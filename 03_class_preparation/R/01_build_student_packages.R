# Build or replace selected student packages in the active draft class.
library(DBI)
library(RSQLite)

source("workflow.R")
source("03_class_preparation/functions.R")
run <- load_run("03_class_preparation")
p <- run$parameters
paths <- class_inputs(run)

# Generation scope is operational; all simulation settings remain frozen.
config <- dget("03_class_preparation/config.R")
stopifnot(identical(config$parameters, p),
          identical(config$input_versions, run$input_versions))
roster <- names(p$group_seeds)
selected <- config$groups_to_build
if (identical(selected, "all")) selected <- roster
stopifnot(length(selected) > 0L, !anyDuplicated(selected), all(selected %in% roster))
frame <- year4_accounts(paths$pool)
cutoff <- unname(date_bounds(paths)["update"])
stopifnot(all(file.exists(file.path(paths$old_work, reference_files))))

# Optional reuse of unaffected groups from a prior finalized release. The old
# release is never edited. A changed seed requires rebuilding that group.
previous <- NULL
if (nzchar(p$reuse_from_version)) {
  previous <- read_run(workflow_paths(run$module), p$reuse_from_version)
  stopifnot(file.exists(file.path(previous$directory, "FINALIZED")),
            identical(previous$input_versions, run$input_versions),
            identical(previous$parameters$class_id, p$class_id),
            identical(previous$parameters$class_type, p$class_type),
            identical(previous$parameters$year4_sample_rate, p$year4_sample_rate))
}

dir.create(paths$groups, recursive = TRUE, showWarnings = FALSE)
# Do not retain stale validation if a rebuild is interrupted.
unlink(file.path(run$directory, c("validation.csv", "class_summary.csv")))
record_step(run, "build_scope", "INFO",
            paste(p$class_type, p$class_id, paste(selected, collapse = ", ")))

# All output is staged first. Only a complete new group replaces its draft.
install_group <- function(group, reuse = FALSE) {
  destination <- file.path(paths$groups, group)
  staging <- tempfile(paste0(group, "_"), tmpdir = run$directory)
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  if (reuse) {
    source_group <- file.path(previous$directory, "groups", group)
    # Older releases may contain the now-discontinued student README.
    source_files <- setdiff(list.files(source_group, recursive = TRUE, all.files = TRUE), "README.md")
    stopifnot(identical(sort(source_files), sort(package_files)))
    for (rel in package_files) copy_one(file.path(source_group, rel), file.path(staging, rel))
  } else {
    dir.create(file.path(staging, "data"))
    sampled <- draw_accounts(frame, p$group_seeds[[group]], p$year4_sample_rate)
    build_history(file.path(staging, "data", "history.sqlite"), paths$pool, sampled, cutoff)
    copy_one(paths$evaluation, file.path(staging, "data", "evaluation.sqlite"))
    for (rel in reference_files) {
      copy_one(file.path(paths$old_work, rel), file.path(staging, "old_work", rel))
    }
  }
  stopifnot(identical(sort(list.files(staging, recursive = TRUE, all.files = TRUE)),
                      sort(package_files)))

  # Replace only this managed group directory; keep all other packages intact.
  backup <- NULL
  if (dir.exists(destination)) {
    backup <- tempfile(paste0(group, "_previous_"), tmpdir = run$directory)
    if (!file.rename(destination, backup)) stop("Could not move the old draft: ", destination)
  }
  if (!file.rename(staging, destination)) {
    if (!is.null(backup) && !file.rename(backup, destination)) {
      stop("Could not restore the prior group at: ", backup)
    }
    stop("Could not install group: ", destination)
  }
  if (!is.null(backup)) unlink(backup, recursive = TRUE)
  record_step(run, "build_group", "PASS", paste(group, "seed", p$group_seeds[[group]],
    if (reuse) paste("reused from", previous$version) else "built"))
  message(if (reuse) "Reused: " else "Built: ", group)
}

# Recover other requested roster members from the previous release if eligible.
if (!is.null(previous)) {
  for (group in setdiff(roster, selected)) {
    if (!dir.exists(file.path(paths$groups, group))) {
      if (!group %in% names(previous$parameters$group_seeds) ||
          p$group_seeds[[group]] != previous$parameters$group_seeds[[group]]) {
        message("Not reusable; build explicitly: ", group)
      } else {
        install_group(group, reuse = TRUE)
      }
    }
  }
}
for (group in selected) install_group(group)

record_step(run, "01_build_student_packages.R", "PASS",
            paste("Groups:", paste(selected, collapse = ", ")))
message("Student packages: ", paths$groups)
message("Class: ", p$class_id, " (", p$class_type, ")")
message("Run 02_validate_class.R to validate the full roster and finalize.")
