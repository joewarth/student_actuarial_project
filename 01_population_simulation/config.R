# Population simulation settings. The current scaffold run is still empty.
# After restarting it once, change mode to "resume" for subsequent initialization.

list(
  mode = "resume",
  version = "20261229_v1",
  input_versions = character(),
  parameters = list(
    state = "OH",
    state_fips = "39",
    acs_year = 2024L,
    first_calendar_year = 2022L,
    policy_years = 5L,
    initial_accounts = 200000L,
    geography_source_snapshot = "",  # Optional archived geography_inputs.rds.
    seeds = c(
      accounts = 20261222L,
      account_evolution = 20261222L,
      policy_terms = 20261222L,
      households = 20261223L,
      household_members = 20261223L,
      drivers = 20261224L,
      vehicles = 20261223L,
      household_characteristics = 20261223L,
      policy_characteristics = 20261223L,
      driver_violations = 1112L,
      claim_frequency = 1201L,
      claim_severity = 1202L,
      total_loss = 1203L,
      driver_accidents = 1204L,
      claim_transactions = 1205L
    )
  )
)
