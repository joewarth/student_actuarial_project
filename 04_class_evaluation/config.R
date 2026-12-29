# Select a finalized class only once submissions are ready.
# All assumptions are frozen in the version's run_config.R.
list(
  mode = "new",                       # new, resume, restart
  version = "",
  input_versions = c(
    `01_population_simulation` = "20261229_v1",
    `02_baseline_development` = "20261229_v1",
    `03_class_preparation` = ""       # enter the actual finalized class version
  ),
  parameters = list(
    submission_mode = "live",         # live for live class; mock for test class only
    include_incumbent_in_market = FALSE,
    incumbent_rate_basis = "current", # current or selected, from frozen baseline
    max_combined_ratio = 1.10,
    min_combined_ratio = NULL,         # optional floor, e.g. 0.85
    min_market_share = 0.01,
    tie_seed = 20261229L,
    mock_seed = 42029L,
    warn_price_below = 10,
    warn_price_above = 10000
  )
)
