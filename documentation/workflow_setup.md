# Workflow setup and versioning

This is the first step of the refactor. Extract this scaffold into the existing
repository root. It adds new modules and does not move, delete or change the
existing simulation, data, models, workbooks or evaluation code.

## Execution order

1. Population simulation — normally run once.
2. Baseline development — normally run once per frozen population.
3. Class preparation — run for each class offering.
4. Class evaluation — run for each completed class offering.

Each module contains a configuration file, numbered R scripts and an output
directory that is created on demand. SQL folders and temporary data are added
only when needed.

## Initialize

Edit the relevant module's `config.R`, then run its
`R/00_initialize.R` from the repository root. No command-line parameters
are required.

| Mode | Version | Behavior |
|---|---|---|
| new | Blank | Allocate today's next available version (YYYYMMDD_vN). |
| resume | Existing version | Continue an unfinished version without deleting outputs. |
| restart | Existing version | Empty an unfinished version and recreate it in place. |

Restart is deliberately destructive. It is limited to a recognized,
unfinalized version in the selected module. Do not use it if the prior draft's
outputs need to be retained.

A finalized version can be referenced as an upstream input, but cannot be
resumed or restarted. Use a new version instead.

Only run initialization deliberately. Never call it from a processing script.
The active-run pointer persists across terminal sessions; an individual script
does not allocate a new date/version. If the workflow continues on another day,
the original allocated directory remains active. To change the active run,
initialize explicitly using resume.

Upstream versions must be selected in the configuration file. Do not
automatically select the most recently modified output. At this scaffold stage,
only the population workflow can be initialized immediately; downstream modules
require finalized upstream outputs.

## Run contents

- `run_config.R`: saved version, upstream versions, shared parameters, start
  time, R version and renv lockfile checksum (when present).
- `run_manifest.csv`: dated execution events, notes, Git commit and dirty
  working-tree indicator (when Git is available).
- `intermediate/`: optional run-specific scratch data, created by processing
  scripts if required. Not a permanent release artifact.
- Final module deliverables and validation exhibits.
- `FINALIZED`: marks a validated release and protects it from restart.

The folder date is the date on which the version was first allocated. A
deliberate restart preserves that folder name but records a new start time.
The active pointer and generated output directories are ignored by Git.
Back up finalized runs in a separate private archive; Git ignore rules do
not back up any data.

## Processing-script convention

1. Load any packages.
2. Source the common workflow utilities and load the active run.
3. Define step-specific parameters or use shared parameters from the saved run.
4. Read inputs, perform calculations and write outputs.
5. Save meaningful validation results and record the completed step.

A future processing script will begin with:

```r
library(dplyr)

source("workflow.R")
run <- load_run("01_population_simulation")

# Parameters come from run$parameters and step-specific settings.
# Write outputs into run$directory, not a newly allocated folder.
```

After successful processing and its substantive checks, it may call
`record_step(run, "01_build_geography.R", "PASS")`. Any change to an earlier
step must be followed by rerunning the affected downstream steps.

The final validation script will protect the version using
`finalize_run(run, required_outputs, validation_passed)`, with the required
outputs and validation result defined in that module. The scaffold does not
declare any actual simulation or baseline outputs complete.

For a reproducible final release, commit the source and shared configurations
before running the finalized workflow. Code changed without committing is
flagged in the manifest, not recoverable from a commit ID alone.

## Check the initialization behavior

From the root:

```powershell
Rscript.exe .\tests\test_workflow.R
```

This fixture creates a temporary project, exercises new, resume and restart,
and checks finalized-version protection. It never accesses the live modules.
