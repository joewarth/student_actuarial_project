# =============================================================================
# 03_build_student_packages.R
# INSTRUCTOR ONLY -- assemble distributable student packages from validated
# SQLite databases and shared student-facing templates.
#
# Run from the project root:
#   Rscript.exe student_data/R/03_build_student_packages.R
#   Rscript.exe student_data/R/03_build_student_packages.R group_01
#
# No simulation outputs, instructor files, or existing student work are changed.
# =============================================================================

library(here)

database_root <- here("student_data", "data", "sqlite")
template_root <- here("student_data", "templates")
package_root <- here("student_package")

# Only these directories are populated from shared instructor-prepared templates.
# Output folders are created empty. The data folder is populated ONLY from the
# two specifically approved SQLite files; the instructor baseline stays private.
template_folders <- c("indications/R", "indications/workbooks",
                      "model/R", "model/incumbent")
package_folders <- c("data", template_folders, "indications/output", "model/output")

check <- function(condition, message) {
  if (!isTRUE(condition)) stop(paste("FAILED:", message), call. = FALSE)
}

# =============================================================================
# 1. Identify completed group databases
# =============================================================================

groups_root <- file.path(database_root, "groups")
common_evaluation <- file.path(database_root, "common", "year5_features.sqlite")

check(dir.exists(groups_root), "Run database construction first")
check(file.exists(common_evaluation), "Common Year 5 feature database exists")

available_groups <- sort(list.dirs(groups_root, full.names = FALSE, recursive = FALSE))
available_groups <- available_groups[
  file.exists(file.path(groups_root, available_groups, "history.sqlite"))
]

args <- commandArgs(trailingOnly = TRUE)
groups <- if (length(args)) unique(args) else available_groups
check(length(groups) > 0L && all(groups %in% available_groups),
      "Requested groups have validated historical databases")
check(all(grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", groups)),
      "Group folder names are valid")

# =============================================================================
# 2. Create the shared template staging area
# =============================================================================

# As each course component is built, add ONLY student-facing files to these
# template folders. A future run copies them into each group package.
# Never place the simulation scripts, actual outcomes, diagnostics, or raw
# data in the template staging area.
for (folder in template_folders) {
  dir.create(file.path(template_root, folder), recursive = TRUE, showWarnings = FALSE)
}

readme_source <- file.path(template_root, "README.md")
if (!file.exists(readme_source)) {
  writeLines(c(
    "# Actuarial Pricing Capstone",
    "",
    "This package contains the data and working folders for the actuarial",
    "rate indication and predictive modeling components.",
    "",
    "## Data",
    "",
    "- `data/history.sqlite`: Historical experience through Policy Year 4.",
    "- `data/year5_features.sqlite`: Feature-only prospective evaluation data.",
    "",
    "## Workflow",
    "",
    "1. Complete the actuarial indication in `indications/`.",
    "2. Use your selected actuarial assumptions to develop a model in `model/`.",
    "",
    "Detailed instructions, scripts and workbooks will be added as the course",
    "materials are completed."
  ), readme_source)
}

# Collect only student-facing template file types from explicitly allowed
# subdirectories. In particular, do not export arbitrary RDS, SQLite, CSV,
# credential or environment files from the instructor working directories.
# Extend this list deliberately later if an approved model artifact requires it.
allowed_extensions <- c("r", "rmd", "qmd", "md", "txt", "xlsx", "xlsm",
                        "pdf", "docx", "html", "png", "jpg", "jpeg")

template_relative_paths <- "README.md"
for (folder in template_folders) {
  src_dir <- file.path(template_root, folder)
  files <- list.files(src_dir, recursive = TRUE, full.names = FALSE,
                      all.files = FALSE, include.dirs = FALSE)
  if (length(files)) {
    files <- files[!dir.exists(file.path(src_dir, files))]
    check(all(tolower(tools::file_ext(files)) %in% allowed_extensions),
          paste("Unexpected file type in shared template folder", folder))
    template_relative_paths <- c(template_relative_paths, file.path(folder, files))
  }
}
template_sources <- file.path(template_root, template_relative_paths)

# =============================================================================
# 3. Prepare copy plan and verify source files
# =============================================================================

# Preflight every requested group before modifying a package. Repeated runs
# reuse identical files and add new templates. If an existing file differs,
# stop instead of overwriting a student's work or an older released database.
copy_plan <- do.call(rbind, lapply(groups, function(group) {
  dest <- file.path(package_root, group)
  data.frame(
    group = group,
    source = c(file.path(groups_root, group, "history.sqlite"),
               common_evaluation, template_sources),
    destination = file.path(dest, c("data/history.sqlite",
                                    "data/year5_features.sqlite",
                                    template_relative_paths)),
    stringsAsFactors = FALSE
  )
}))

check(all(file.exists(copy_plan$source)), "All planned source files exist")
check(!anyDuplicated(copy_plan$destination), "Copy destinations are unique")

source_paths <- unique(copy_plan$source)
source_hashes <- tools::md5sum(source_paths)
check(!anyNA(source_hashes), "Source file checksums are available")
copy_plan$md5 <- unname(source_hashes[match(copy_plan$source, source_paths)])
check(!anyNA(copy_plan$md5), "Every copy has an expected checksum")

# Reject extra files in any existing student data folder. Do not delete them.
for (group in groups) {
  existing_data_dir <- file.path(package_root, group, "data")
  existing_data <- if (dir.exists(existing_data_dir)) {
    list.files(existing_data_dir, all.files = TRUE, no.. = TRUE)
  } else character()
  check(all(existing_data %in% c("history.sqlite", "year5_features.sqlite")),
        paste("Unexpected files in existing student data folder:", group))
}

exists <- file.exists(copy_plan$destination)
if (any(exists)) {
  existing_hashes <- unname(tools::md5sum(copy_plan$destination[exists]))
  conflicts <- which(exists)[is.na(existing_hashes) | existing_hashes != copy_plan$md5[exists]]
  if (length(conflicts)) {
    stop("Existing package files differ from the prepared versions:\n",
         paste(copy_plan$destination[conflicts], collapse = "\n"),
         "\nArchive or move the old package before rebuilding. No files overwritten.",
         call. = FALSE)
  }
}

# =============================================================================
# 4. Create folders and copy verified files
# =============================================================================

for (group in groups) {
  for (folder in package_folders) {
    dir.create(file.path(package_root, group, folder),
               recursive = TRUE, showWarnings = FALSE)
  }
}

copy_verified <- function(source, destination, expected_hash) {
  if (file.exists(destination)) return("unchanged")

  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  temp_path <- tempfile("package_", tmpdir = dirname(destination))
  on.exit(if (file.exists(temp_path)) unlink(temp_path), add = TRUE)

  check(file.copy(source, temp_path, overwrite = FALSE),
        paste("Copied", basename(source)))
  check(identical(unname(tools::md5sum(temp_path)), expected_hash),
        paste("Copied file checksum matches", basename(source)))
  check(!file.exists(destination), paste("Destination remains unused:", destination))
  check(file.rename(temp_path, destination), paste("Installed", destination))
  "copied"
}

copy_plan$status <- vapply(seq_len(nrow(copy_plan)), function(i) {
  copy_verified(copy_plan$source[i], copy_plan$destination[i], copy_plan$md5[i])
}, character(1L))

# =============================================================================
# 5. Final package validation
# =============================================================================

check(all(file.exists(copy_plan$destination)), "All planned files exist")
check(identical(unname(tools::md5sum(copy_plan$destination)), copy_plan$md5),
      "All packaged files are byte-identical to approved source files")

for (group in groups) {
  dest <- file.path(package_root, group)
  check(all(dir.exists(file.path(dest, package_folders))), paste(group, "has all required folders"))
  check(setequal(list.files(file.path(dest, "data"), all.files = TRUE, no.. = TRUE),
                c("history.sqlite", "year5_features.sqlite")),
        paste(group, "has exactly the two approved SQLite databases"))
  cat("PASS |", group, "|", dest, "\n")
}

cat("\n============================================================\n")
cat("ALL STUDENT PACKAGES ASSEMBLED AND VERIFIED\n")
cat("============================================================\n")
cat("Groups:", length(groups), "\n")
cat("Files copied:", sum(copy_plan$status == "copied"), "\n")
cat("Existing identical files reused:", sum(copy_plan$status == "unchanged"), "\n")
cat("Shared template files supplied:", length(template_relative_paths), "\n")
cat("Template staging area:", template_root, "\n")
cat("Student packages:", package_root, "\n")
cat("No instructor-only data or simulation scripts were copied.\n")
