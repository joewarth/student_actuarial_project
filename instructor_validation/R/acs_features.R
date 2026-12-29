# Public 2020-2024 ACS 5-year estimates at ZCTA (not the hidden tract data).
# https://api.census.gov/data/2024/acs/acs5/variables.html
# No geographic information from the instructor population is used.
get_zcta_features <- function(zips, year, cache_dir) {
  zips <- sort(unique(as.character(zips)))
  stopifnot(all(grepl("^[0-9]{5}$", zips)))
  path <- file.path(cache_dir, paste0("acs_zcta_", year, ".rds"))
  if (file.exists(path)) {
    cached <- readRDS(path)
    if (all(zips %in% cached$zip_code)) {
      return(cached[match(zips, cached$zip_code), , drop = FALSE])
    }
  }

  # Age bands for male/female population younger than 25.
  under25 <- c(sprintf("B01001_%03d", 3:10),
               sprintf("B01001_%03d", 27:34))
  vars <- c(
    population = "B01003_001",
    median_household_income = "B19013_001",
    poverty_universe = "B17001_001",
    poverty_count = "B17001_002",
    civilian_labor_force = "B23025_003",
    unemployed = "B23025_005",
    median_age = "B01002_001",
    tenure_total = "B25003_001",
    owner_occupied = "B25003_002",
    avg_household_size = "B25010_001",
    households = "B08201_001",
    no_vehicle = "B08201_002",
    one_vehicle = "B08201_003",
    two_vehicles = "B08201_004",
    three_vehicles = "B08201_005",
    four_plus_vehicles = "B08201_006",
    workers = "B08301_001",
    drive_alone = "B08301_003",
    public_transit = "B08301_010",
    work_from_home = "B08301_021",
    commute_workers = "B08303_001",
    total_commute_minutes = "B08013_001",
    setNames(under25, paste0("under25_", seq_along(under25)))
  )

  # Pull ZCTAs nationally, not a state filter: ZCTAs can cross state borders.
  # Chunk the API calls, then retain only the ZCTAs in the student databases.
  groups <- split(vars, ceiling(seq_along(vars) / 20))
  # split() can drop names on some inputs; restore the mapping explicitly.
  raw <- lapply(groups, function(v) {
    v <- setNames(as.character(v), names(vars)[match(v, vars)])
    tbl <- tidycensus::get_acs(geography = "zcta", variables = v,
                              year = year, survey = "acs5", output = "wide",
                              geometry = FALSE)
    est <- paste0(names(v), "E")
    check(all(est %in% names(tbl)), "Unexpected ACS estimate column names.")
    tbl <- as.data.frame(tbl[tbl$GEOID %in% zips, c("GEOID", est)])
    names(tbl) <- c("zip_code", names(v))
    for (field in names(v)) {
      x <- as.numeric(tbl[[field]])
      # Bad/suppressed ACS estimate codes are negative for these quantities.
      x[!is.finite(x) | x < 0] <- NA_real_
      tbl[[field]] <- x
    }
    check(!anyDuplicated(tbl$zip_code), "Duplicate ZCTA ACS estimates.")
    tbl
  })
  acs <- Reduce(function(a,b) dplyr::full_join(a,b,by="zip_code"), raw)

  # Land area, not total (water-inclusive) geometry area.
  options(tigris_use_cache = TRUE)
  shape <- tigris::zctas(cb = FALSE, year = year,
                       starts_with = unique(substr(zips, 1, 2)),
                       progress_bar = FALSE)
  land <- sf::st_drop_geometry(shape)
  zip_field <- intersect(c("ZCTA5CE20", "ZCTA5CE", "GEOID20", "GEOID"), names(land))[1]
  land_field <- intersect(c("ALAND20", "ALAND"), names(land))[1]
  check(!is.na(zip_field) && !is.na(land_field), "Could not identify Census ZCTA land area.")
  land <- data.frame(zip_code = as.character(land[[zip_field]]),
                     land_sq_km = as.numeric(land[[land_field]]) / 1e6)
  land <- land[land$zip_code %in% zips, , drop = FALSE]
  check(!anyDuplicated(land$zip_code), "Duplicate ZCTA land area records.")
  acs <- data.frame(zip_code = zips) |>
    dplyr::left_join(acs, by = "zip_code", relationship = "one-to-one") |>
    dplyr::left_join(land, by = "zip_code", relationship = "one-to-one")

  rate <- function(n, d) {
    out <- n / d
    out[!is.finite(out) | is.na(d) | d <= 0] <- NA_real_
    out
  }
  out <- data.frame(
    zip_code = acs$zip_code,
    acs_population = acs$population,
    acs_population_density = rate(acs$population, acs$land_sq_km),
    acs_median_household_income = acs$median_household_income,
    acs_poverty_rate = rate(acs$poverty_count, acs$poverty_universe),
    acs_unemployment_rate = rate(acs$unemployed, acs$civilian_labor_force),
    acs_median_age = acs$median_age,
    acs_share_under25 = rate(rowSums(acs[paste0("under25_", seq_along(under25))]), acs$population),
    acs_owner_occupancy_rate = rate(acs$owner_occupied, acs$tenure_total),
    acs_avg_household_size = acs$avg_household_size,
    acs_pct_no_vehicle = rate(acs$no_vehicle, acs$households),
    acs_pct_one_vehicle = rate(acs$one_vehicle, acs$households),
    acs_pct_two_vehicles = rate(acs$two_vehicles, acs$households),
    acs_pct_three_vehicles = rate(acs$three_vehicles, acs$households),
    acs_pct_four_plus_vehicles = rate(acs$four_plus_vehicles, acs$households),
    acs_drive_alone_rate = rate(acs$drive_alone, acs$workers),
    acs_public_transit_rate = rate(acs$public_transit, acs$workers),
    acs_work_from_home_rate = rate(acs$work_from_home, acs$workers),
    acs_mean_commute_time = rate(acs$total_commute_minutes, acs$commute_workers)
  )
  # Preserve absent estimates as missing, never join to a confidential tract.
  # Stop if there is a systemic source problem rather than silently omit geography.
  check(mean(!is.na(out$acs_population)) >= 0.95,
        "Fewer than 95% of student ZCTAs match the ACS population estimates.")
  saveRDS(out, path)
  out
}
