# Isolated smoke test: no project data is touched.
source("workflow.R")
root <- tempfile("workflow-test-")
dir.create(root)
module <- modules[1L]
dir.create(file.path(root, module))
config_path <- file.path(root, module, "config.R")

configure <- function(mode, version = "", seed = 42L) {
  dput(list(mode = mode, version = version, input_versions = character(),
            parameters = list(seed = seed)), config_path)
}

configure("new")
first <- initialize_run(module, root)
stopifnot(valid_version(first$version), identical(first$parameters$seed, 42L))
file.create(file.path(first$directory, "example.csv"))

configure("resume", first$version)
resumed <- initialize_run(module, root)
stopifnot(identical(first$version, resumed$version),
          file.exists(file.path(resumed$directory, "example.csv")),
          identical(load_run(module, root)$version, first$version))

configure("resume", first$version, seed = 99L)
stopifnot(inherits(try(initialize_run(module, root), silent = TRUE), "try-error"),
          file.exists(file.path(first$directory, "example.csv")))

configure("restart", first$version)
restarted <- initialize_run(module, root)
stopifnot(identical(restarted$version, first$version),
          !file.exists(file.path(restarted$directory, "example.csv")))

file.create(file.path(restarted$directory, "example.csv"))
finalize_run(restarted, "example.csv", TRUE)
stopifnot(file.exists(file.path(restarted$directory, "FINALIZED")),
          inherits(try(initialize_run(module, root), silent = TRUE), "try-error"),
          file.exists(file.path(restarted$directory, "example.csv")))

configure("new")
second <- initialize_run(module, root)
stopifnot(!identical(first$version, second$version),
          file.exists(file.path(first$directory, "FINALIZED")))

# Verify later modules may reference a finalized upstream version only.
later <- modules[2L]
dir.create(file.path(root, later))
later_cfg <- file.path(root, later, "config.R")
dput(list(mode = "new", version = "",
          input_versions = setNames(second$version, module),
          parameters = list()), later_cfg)
stopifnot(inherits(try(initialize_run(later, root), silent = TRUE), "try-error"))
dput(list(mode = "new", version = "",
          input_versions = setNames(first$version, module),
          parameters = list()), later_cfg)
later_run <- initialize_run(later, root)
stopifnot(identical(unname(later_run$inputs), first$directory))

unlink(root, recursive = TRUE)
cat("PASS | New, resume, restart, settings consistency, finalization protection and upstream versions\n")
