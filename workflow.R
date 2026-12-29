# Shared instructor workflow utilities. All paths are relative to the project root.
# Base R only; no package installation is required.

modules <- c("01_population_simulation", "02_baseline_development",
             "03_class_preparation", "04_class_evaluation")

valid_version <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    grepl("^[0-9]{8}_v[1-9][0-9]*$", x)
}

workflow_paths <- function(module, root = ".") {
  if (!module %in% modules) stop("Unknown workflow: ", module)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  folder <- file.path(root, module)
  if (!dir.exists(folder)) stop("Workflow directory not found: ", folder)
  list(root = root, module = module, output = file.path(folder, "output"),
       config = file.path(folder, "config.R"),
       active = file.path(folder, ".active_run"))
}

git_state <- function(root) {
  if (!nzchar(Sys.which("git"))) return(c(commit = NA_character_, dirty = NA_character_))
  git <- function(args) {
    suppressWarnings(system2("git", c("-C", shQuote(root), args),
                             stdout = TRUE, stderr = FALSE))
  }
  commit <- git(c("rev-parse", "HEAD"))
  if (!length(commit) || !is.null(attr(commit, "status"))) {
    return(c(commit = NA_character_, dirty = NA_character_))
  }
  status <- git(c("status", "--porcelain"))
  c(commit = commit[1L], dirty = if (is.null(attr(status, "status")))
    as.character(length(status) > 0L) else NA_character_)
}

read_run <- function(paths, version) {
  if (!valid_version(version)) stop("Use a version such as 20261229_v1.")
  folder <- file.path(paths$output, version)
  snapshot <- file.path(folder, "run_config.R")
  if (!file.exists(snapshot)) stop("Not an initialized run: ", folder)
  settings <- dget(snapshot)
  if (!identical(settings$module, paths$module) ||
      !identical(settings$version, version)) stop("Run configuration does not match its folder.")
  settings$directory <- folder
  settings$root <- paths$root
  settings$inputs <- setNames(
    file.path(paths$root, names(settings$input_versions), "output",
              unname(settings$input_versions)), names(settings$input_versions))
  settings
}

# Each event is appended to the same persistent run manifest.
record_step <- function(run, step, status = "PASS", note = "") {
  if (file.exists(file.path(run$directory, "FINALIZED"))) {
    stop("This run is finalized and cannot be changed.")
  }
  git <- git_state(run$root)
  event <- data.frame(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
    step = step, status = status, note = note,
    git_commit = unname(git["commit"]), git_dirty = unname(git["dirty"])
  )
  path <- file.path(run$directory, "run_manifest.csv")
  write.table(event, path, sep = ",", row.names = FALSE,
              col.names = !file.exists(path), append = file.exists(path),
              na = "")
  invisible(run)
}

initialize_run <- function(module, root = ".") {
  paths <- workflow_paths(module, root)
  config <- dget(paths$config)
  mode <- match.arg(config$mode, c("new", "resume", "restart"))
  version <- config$version
  inputs <- config$input_versions

  # Confirm all required inputs are explicitly named and finalized.
  if (length(inputs)) {
    if (is.null(names(inputs)) || anyDuplicated(names(inputs)) ||
        !all(names(inputs) %in% modules[seq_len(match(module, modules) - 1L)])) {
      stop("Input versions must name earlier workflows.")
    }
    for (upstream in names(inputs)) {
      input <- read_run(workflow_paths(upstream, root), inputs[[upstream]])
      if (!file.exists(file.path(input$directory, "FINALIZED"))) {
        stop("Finalize the upstream run first: ", upstream, "/", input$version)
      }
    }
  }

  dir.create(paths$output, showWarnings = FALSE, recursive = TRUE)
  if (mode == "new") {
    if (!identical(version, "")) stop("For a new run, leave version blank.")
    today <- format(Sys.Date(), "%Y%m%d")
    existing <- list.dirs(paths$output, recursive = FALSE, full.names = FALSE)
    matching <- grep(paste0("^", today, "_v[1-9][0-9]*$"), existing, value = TRUE)
    next_number <- if (length(matching)) max(as.integer(sub(".*_v", "", matching))) + 1L else 1L
    version <- paste0(today, "_v", next_number)
  } else {
    previous <- read_run(paths, version)
    if (file.exists(file.path(previous$directory, "FINALIZED"))) {
      stop("Finalized run is protected. Start a new version.")
    }
    if (mode == "resume") {
      if (!identical(inputs, previous$input_versions) ||
          !identical(config$parameters, previous$parameters)) {
        stop("Settings changed. Restore the saved settings, restart, or start a new version.")
      }
      record_step(previous, "initialize", "RESUMED")
      writeLines(version, paths$active)
      message("Resumed: ", previous$directory)
      return(invisible(previous))
    }
    # Only restart a recognized, unfinalized run within the module's output folder.
    folder <- normalizePath(previous$directory, winslash = "/", mustWork = TRUE)
    output <- normalizePath(paths$output, winslash = "/", mustWork = TRUE)
    if (!identical(dirname(folder), output) || !identical(basename(folder), version)) {
      stop("Refusing to delete a folder outside the expected run location.")
    }
    if (unlink(folder, recursive = TRUE) != 0L || dir.exists(folder)) {
      stop("Could not clear existing run: ", folder)
    }
  }

  folder <- file.path(paths$output, version)
  if (!dir.create(folder, showWarnings = FALSE)) stop("Could not create a new run folder: ", folder)
  settings <- list(
    module = module, version = version,
    started_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
    initialization_mode = mode, input_versions = inputs,
    parameters = config$parameters,
    r_version = R.version.string,
    renv_lock_md5 = if (file.exists(file.path(paths$root, "renv.lock")))
      unname(tools::md5sum(file.path(paths$root, "renv.lock"))) else NA_character_
  )
  dput(settings, file.path(folder, "run_config.R"))
  run <- read_run(paths, version)
  record_step(run, "initialize", if (mode == "restart") "RESTARTED" else "CREATED")
  writeLines(version, paths$active)
  message("Active run: ", folder)
  invisible(run)
}

# Processing scripts use the saved settings, never the mutable module config.
load_run <- function(module, root = ".") {
  paths <- workflow_paths(module, root)
  if (!file.exists(paths$active)) stop("Initialize this workflow first: ", module)
  run <- read_run(paths, readLines(paths$active, warn = FALSE))
  if (file.exists(file.path(run$directory, "FINALIZED"))) {
    stop("Active run is finalized. Start a new version before processing.")
  }
  run
}

# Call only after the module-specific final validation has passed.
finalize_run <- function(run, required_outputs, validation_passed) {
  if (!isTRUE(validation_passed) || !length(required_outputs) ||
      !all(file.exists(file.path(run$directory, required_outputs)))) {
    stop("Final validation or required outputs are incomplete.")
  }
  record_step(run, "finalize", "PASS")
  writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"),
             file.path(run$directory, "FINALIZED"))
  invisible(run)
}
