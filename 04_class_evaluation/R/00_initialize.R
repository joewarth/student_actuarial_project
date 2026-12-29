# Initialize deliberately when a finalized class is ready for evaluation.
source("workflow.R")
source("04_class_evaluation/functions.R")
config <- dget("04_class_evaluation/config.R")
if (!valid_version(config$input_versions[["03_class_preparation"]])) {
  stop("Set the finalized class version in 04_class_evaluation/config.R first.", call. = FALSE)
}
# Never silently wipe the only copy of received submissions.
if (identical(config$mode, "restart")) {
  draft <- read_run(workflow_paths("04_class_evaluation"), config$version)
  if (length(list.files(file.path(draft$directory, "submissions"), all.files = TRUE, no.. = TRUE))) {
    stop("Back up or move submitted files before restarting this draft.", call. = FALSE)
  }
}
# Validate cross-module references before allocating a new evaluation run.
paths <- workflow_paths("04_class_evaluation")
preview <- list(parameters = config$parameters, input_versions = config$input_versions,
                inputs = setNames(file.path(paths$root, names(config$input_versions), "output",
                                             unname(config$input_versions)),
                                  names(config$input_versions)),
                root = paths$root, directory = paths$output)
invisible(evaluation_inputs(preview))
run <- initialize_run("04_class_evaluation")
ctx <- evaluation_inputs(run)
dir.create(ctx$submissions, recursive = TRUE, showWarnings = FALSE)
message("Place one CSV per group in: ", ctx$submissions)
