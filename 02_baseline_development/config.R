# Select the frozen population explicitly.
# Initialize once with mode = "new". To resume an interrupted workflow, set
# mode = "resume" and version to the existing YYYYMMDD_vN directory.
list(
  mode = "new",
  version = "",
  input_versions = c(`01_population_simulation` = "20261229_v1"),
  parameters = list(
    baseline_years = 1:3,
    update_year = 4L,
    evaluation_year = 5L,
    baseline_sample_rate = 0.70,
    baseline_seed = 1301L,
    data_quality_seed = 1302L,
    credit_missing_rate = 0.08,
    mileage_missing_rate = 0.05,
    mileage_swap_rate = 0.08,
    value_missing_rate = 0.03,
    marital_missing_rate = 0.02,
    current_base_rate = 700
  )
)
