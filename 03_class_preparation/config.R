# Class setup: change these settings BEFORE initializing a new version.
# A test class is for checking the workflow only. Use "live" for a real offering.
# Each group has its own fixed seed; add groups by extending this named vector.

list(
  mode = "new",                       # new, resume, restart
  version = "",                       # blank for new; existing version for resume/restart
  input_versions = c(
    `01_population_simulation` = "20261229_v1",
    `02_baseline_development` = "20261229_v1"
  ),
  parameters = list(
    class_type = "test",              # test or live
    class_id = "workflow_test",       # e.g. "2027_spring" for a real offering
    year4_sample_rate = 0.70,
    group_seeds = c(group_01 = 42001L, group_02 = 42002L),
    reuse_from_version = ""            # optional previous finalized version of this class
  ),
  # Operational selection: change this without reinitializing a draft.
  # "all" builds every group; c("group_02") builds only that group.
  groups_to_build = "all"
)
