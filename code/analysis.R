# ============================================================
# Stats II Final Project
# NYC Executed Residential Evictions, Neighborhood Vulnerability,
# and Spatial Clustering, 2021-2025
# Author: Xinyue (Selene) Gou
#
# Optimized analysis pipeline:
#   1) Describe executed residential eviction/legal possession trends
#   2) Assign records to census tracts primarily by latitude/longitude
#   3) Diagnose match quality and use a non-ambiguous tract-code fallback
#   4) Map tract rates and test global/local spatial clustering
#   5) Estimate negative binomial regression models with an exposure offset
#
# Notes:
# - The outcome is executed formal residential eviction/legal possession
#   records. It does not measure filings or informal forced moves.
# - ACS tract characteristics use 2019-2023 ACS 5-year estimates and are
#   treated as time-invariant across the 2021-2025 count panel.
# - Set CENSUS_API_KEY in the environment; do not store it in this script.
# ============================================================

# ------------------------------------------------------------
# 0. Packages and configuration
# ------------------------------------------------------------

required_packages <- c(
  "tidyverse", "readxl", "janitor", "lubridate", "tidycensus",
  "tigris", "sf", "spdep", "MASS", "broom", "scales", "viridis"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Install required packages before running: ",
    paste(missing_packages, collapse = ", ")
  )
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(janitor)
  library(lubridate)
  library(tidycensus)
  library(tigris)
  library(sf)
  library(spdep)
  library(broom)
  library(scales)
  library(viridis)
})

options(tigris_use_cache = TRUE)
options(scipen = 999)
sf::sf_use_s2(TRUE)

project_dir <- normalizePath(
  Sys.getenv("EVICTION_PROJECT_DIR", unset = getwd()),
  mustWork = TRUE
)
eviction_file <- Sys.getenv(
  "EVICTION_FILE",
  unset = file.path(project_dir, "data", "Evictions_20260526.xlsx")
)
out_dir <- Sys.getenv(
  "OUT_DIR",
  unset = file.path(project_dir, "outputs", "generated")
)
acs_fallback_file <- Sys.getenv(
  "ACS_FALLBACK_FILE",
  unset = file.path(project_dir, "data", "acs_tract_predictors_2019_2023.csv")
)
use_existing_acs <- tolower(Sys.getenv("USE_EXISTING_ACS", unset = "false")) %in%
  c("true", "1", "yes")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

study_years <- 2021:2025
acs_year <- 2023
state_fips <- "36"
nyc_counties <- c("005", "047", "061", "081", "085")

borough_crosswalk <- tibble(
  borough = c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND"),
  borough_label = c("Bronx", "Brooklyn", "Manhattan", "Queens", "Staten Island"),
  county_fips = nyc_counties
)

export_background <- theme(
  plot.background = element_rect(fill = "white", color = NA),
  panel.background = element_rect(fill = "white", color = NA)
)

api_key <- Sys.getenv("CENSUS_API_KEY")
if (nzchar(api_key)) {
  tidycensus::census_api_key(api_key, install = FALSE, overwrite = TRUE)
}

if (!file.exists(eviction_file)) {
  stop(
    "Eviction input file was not found: ", eviction_file,
    "\nDownload the iCloud file locally or set EVICTION_FILE to the input path."
  )
}

# ------------------------------------------------------------
# 1. Read and clean NYC executed eviction records
# ------------------------------------------------------------

if (str_detect(str_to_lower(eviction_file), "\\.xlsx$")) {
  evictions_raw <- readxl::read_excel(eviction_file) %>% janitor::clean_names()
} else if (str_detect(str_to_lower(eviction_file), "\\.csv$")) {
  evictions_raw <- readr::read_csv(eviction_file, show_col_types = FALSE) %>%
    janitor::clean_names()
} else {
  stop("Input must be an .xlsx or .csv eviction file.")
}

required_eviction_columns <- c(
  "executed_date", "residential_commercial", "borough", "census_tract",
  "latitude", "longitude"
)

missing_eviction_columns <- setdiff(required_eviction_columns, names(evictions_raw))
if (length(missing_eviction_columns) > 0) {
  stop(
    "Eviction input is missing required columns: ",
    paste(missing_eviction_columns, collapse = ", ")
  )
}

parse_executed_date <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(as.Date(x))
  }
  parsed <- suppressWarnings(lubridate::mdy(x))
  missing_date <- is.na(parsed)
  parsed[missing_date] <- suppressWarnings(
    lubridate::ymd(x[missing_date])
  )
  as.Date(parsed)
}

evictions_clean <- evictions_raw %>%
  mutate(
    record_id = row_number(),
    executed_date = parse_executed_date(executed_date),
    year = lubridate::year(executed_date),
    month = lubridate::floor_date(executed_date, "month"),
    borough = str_to_upper(str_squish(as.character(borough))),
    residential_commercial = str_to_title(
      str_squish(as.character(residential_commercial))
    ),
    latitude = suppressWarnings(as.numeric(latitude)),
    longitude = suppressWarnings(as.numeric(longitude)),
    census_tract = suppressWarnings(as.numeric(census_tract))
  ) %>%
  left_join(borough_crosswalk, by = "borough")

evictions_study <- evictions_clean %>%
  filter(
    residential_commercial == "Residential",
    !is.na(executed_date),
    year %in% study_years,
    !is.na(county_fips)
  )

study_sample_summary <- tibble(
  statistic = c(
    "Input records",
    "Residential records in study years",
    "First included execution date",
    "Last included execution date"
  ),
  value = c(
    as.character(nrow(evictions_raw)),
    as.character(nrow(evictions_study)),
    as.character(min(evictions_study$executed_date, na.rm = TRUE)),
    as.character(max(evictions_study$executed_date, na.rm = TRUE))
  )
)

write_csv(
  study_sample_summary,
  file.path(out_dir, "table_01_study_sample_summary.csv")
)

# ------------------------------------------------------------
# 2. Descriptive trends using all residential study records
# ------------------------------------------------------------

city_year <- evictions_study %>%
  count(year, name = "executed_records") %>%
  complete(
    year = study_years,
    fill = list(executed_records = 0)
  ) %>%
  arrange(year) %>%
  mutate(
    change_from_prior_year = executed_records - lag(executed_records),
    percent_change_from_prior_year = (
      executed_records / lag(executed_records) - 1
    ) * 100
  )

borough_year <- evictions_study %>%
  count(borough_label, year, name = "executed_records") %>%
  complete(
    borough_label = borough_crosswalk$borough_label,
    year = study_years,
    fill = list(executed_records = 0)
  ) %>%
  arrange(borough_label, year)

borough_total <- borough_year %>%
  group_by(borough_label) %>%
  summarise(
    executed_records_2021_2025 = sum(executed_records),
    percent_citywide = executed_records_2021_2025 /
      sum(evictions_study$year %in% study_years) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(executed_records_2021_2025))

city_month <- evictions_study %>%
  count(month, name = "executed_records") %>%
  complete(
    month = seq(
      as.Date("2021-01-01"),
      as.Date("2025-12-01"),
      by = "month"
    ),
    fill = list(executed_records = 0)
  ) %>%
  arrange(month)

write_csv(city_year, file.path(out_dir, "table_02_citywide_evictions_by_year.csv"))
write_csv(borough_year, file.path(out_dir, "table_03_borough_evictions_by_year.csv"))
write_csv(borough_total, file.path(out_dir, "table_04_borough_evictions_total.csv"))
write_csv(city_month, file.path(out_dir, "table_05_citywide_evictions_by_month.csv"))

p_city_year <- ggplot(city_year, aes(year, executed_records)) +
  geom_line(linewidth = 1, color = "#2C5282") +
  geom_point(size = 2.7, color = "#2C5282") +
  scale_x_continuous(breaks = study_years) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Executed Residential Eviction Records in New York City",
    subtitle = "All residential execution records in the source file, 2021-2025",
    x = NULL,
    y = "Executed records",
    caption = "Source: NYC Open Data Evictions; author calculations."
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold")) +
  export_background

p_borough_year <- ggplot(
  borough_year,
  aes(year, executed_records, color = borough_label)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  facet_wrap(~ borough_label, scales = "free_y") +
  scale_x_continuous(breaks = study_years) +
  scale_y_continuous(labels = label_comma()) +
  guides(color = "none") +
  labs(
    title = "Executed Residential Eviction Records by Borough",
    subtitle = "All residential execution records in the source file, 2021-2025",
    x = NULL,
    y = "Executed records",
    caption = "Source: NYC Open Data Evictions; author calculations."
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold")) +
  export_background

p_city_month <- ggplot(city_month, aes(month, executed_records)) +
  geom_line(linewidth = 0.7, color = "#2C5282") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Monthly Executed Residential Eviction Records in New York City",
    subtitle = "2021-2025",
    x = NULL,
    y = "Executed records",
    caption = "Source: NYC Open Data Evictions; author calculations."
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold")) +
  export_background

ggsave(
  file.path(out_dir, "fig_01_citywide_evictions_by_year.png"),
  p_city_year, width = 8, height = 5, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_02_borough_evictions_by_year.png"),
  p_borough_year, width = 10, height = 7, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_03_citywide_evictions_by_month.png"),
  p_city_month, width = 9, height = 5, dpi = 300
)

# ------------------------------------------------------------
# 3. Download ACS predictors and NYC tract geography
# ------------------------------------------------------------

acs_vars <- c(
  total_households = "B25003_001",
  renter_households = "B25003_003",
  poverty_total = "B17001_001",
  poverty_count = "B17001_002",
  median_income = "B19013_001",
  total_pop = "B03002_001",
  black_pop = "B03002_004",
  latino_pop = "B03002_012",
  rent_burden_total = "B25070_001",
  rent_30_35 = "B25070_007",
  rent_35_40 = "B25070_008",
  rent_40_50 = "B25070_009",
  rent_50_plus = "B25070_010"
)

get_acs_predictors <- function() {
  tidycensus::get_acs(
    geography = "tract",
    state = "NY",
    county = nyc_counties,
    variables = acs_vars,
    year = acs_year,
    survey = "acs5",
    output = "wide",
    geometry = FALSE,
    cache_table = TRUE
  ) %>%
    clean_names() %>%
    transmute(
      geoid,
      tract_name = name,
      county_fips = str_sub(geoid, 3, 5),
      total_households = total_households_e,
      renter_households = renter_households_e,
      renter_share = renter_households_e / total_households_e,
      poverty_rate = poverty_count_e / poverty_total_e,
      pct_black_latino = (black_pop_e + latino_pop_e) / total_pop_e,
      median_income = median_income_e,
      rent_burden_30plus = (
        rent_30_35_e + rent_35_40_e + rent_40_50_e + rent_50_plus_e
      ) / rent_burden_total_e,
      severe_rent_burden_50plus = rent_50_plus_e / rent_burden_total_e
    )
}

load_acs_fallback <- function(path) {
  if (!file.exists(path)) {
    stop("ACS download failed and no fallback ACS table was found: ", path)
  }
  message("Using previously saved ACS predictor table: ", path)
  readr::read_csv(path, show_col_types = FALSE) %>%
    transmute(
      geoid = as.character(geoid),
      tract_name = name,
      county_fips = str_sub(as.character(geoid), 3, 5),
      total_households,
      renter_households,
      renter_share,
      poverty_rate,
      pct_black_latino,
      median_income,
      rent_burden_30plus = NA_real_,
      severe_rent_burden_50plus = NA_real_
    )
}

acs_data <- if (use_existing_acs) {
  load_acs_fallback(acs_fallback_file)
} else {
  tryCatch(
    get_acs_predictors(),
    error = function(e) {
      message("ACS download failed: ", conditionMessage(e))
      load_acs_fallback(acs_fallback_file)
    }
  )
}

acs_data <- acs_data %>%
  mutate(
    across(
      c(
        renter_share, poverty_rate, pct_black_latino,
        rent_burden_30plus, severe_rent_burden_50plus
      ),
      ~ if_else(is.nan(.x) | is.infinite(.x), NA_real_, .x)
    ),
    median_income = if_else(median_income < 0, NA_real_, median_income)
  ) %>%
  left_join(
    borough_crosswalk %>% select(county_fips, borough_label),
    by = "county_fips"
  )

include_rent_burden <- any(!is.na(acs_data$rent_burden_30plus))
acs_specification <- if_else(
  include_rent_burden,
  "Fresh ACS query including rent-burden measures",
  "Saved ACS table; rent-burden measure unavailable in this run"
)

tract_shapes <- tigris::tracts(
  state = "NY",
  county = nyc_counties,
  year = acs_year,
  cb = TRUE,
  class = "sf"
) %>%
  clean_names() %>%
  select(geoid, geometry) %>%
  st_transform(4326) %>%
  st_make_valid()

acs_tracts <- tract_shapes %>%
  left_join(acs_data, by = "geoid")

write_csv(
  acs_data,
  file.path(out_dir, "table_06_acs_tract_predictors_2019_2023.csv")
)

# ------------------------------------------------------------
# 4. Assign eviction records to tracts: spatial join first
# ------------------------------------------------------------

evictions_with_coords <- evictions_study %>%
  filter(
    !is.na(latitude),
    !is.na(longitude),
    between(latitude, 40.0, 41.2),
    between(longitude, -75.0, -72.5)
  )

eviction_points <- st_as_sf(
  evictions_with_coords,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE
)

spatial_assignments <- eviction_points %>%
  st_join(
    tract_shapes %>% select(geoid),
    join = st_within,
    left = TRUE
  ) %>%
  st_drop_geometry() %>%
  select(record_id, geoid_spatial = geoid)

# ------------------------------------------------------------
# 5. Validated numeric tract-code fallback and ambiguity audit
# ------------------------------------------------------------

valid_tract_codes <- acs_data %>%
  transmute(
    county_fips,
    tract_code = str_sub(geoid, 6, 11),
    geoid
  )

tract_candidates <- evictions_study %>%
  filter(!is.na(census_tract), !is.na(county_fips)) %>%
  distinct(county_fips, census_tract) %>%
  mutate(
    tract_num = as.integer(round(census_tract)),
    candidate_implied_decimal = str_pad(
      as.character(tract_num),
      width = 6,
      side = "left",
      pad = "0"
    ),
    candidate_whole_tract = str_pad(
      as.character(tract_num * 100),
      width = 6,
      side = "left",
      pad = "0"
    )
  ) %>%
  pivot_longer(
    cols = starts_with("candidate_"),
    names_to = "candidate_type",
    values_to = "tract_code"
  ) %>%
  distinct(county_fips, census_tract, candidate_type, tract_code) %>%
  left_join(valid_tract_codes, by = c("county_fips", "tract_code")) %>%
  filter(!is.na(geoid))

tract_candidate_audit <- tract_candidates %>%
  group_by(county_fips, census_tract) %>%
  summarise(
    valid_candidate_count = n_distinct(geoid),
    candidate_geoids = str_c(sort(unique(geoid)), collapse = "; "),
    .groups = "drop"
  ) %>%
  mutate(
    tract_code_status = case_when(
      valid_candidate_count == 1 ~ "Unique validated fallback",
      valid_candidate_count > 1 ~ "Ambiguous - spatial assignment required",
      TRUE ~ "Unmatched"
    )
  )

unambiguous_fallback <- tract_candidates %>%
  inner_join(
    tract_candidate_audit %>%
      filter(valid_candidate_count == 1) %>%
      select(county_fips, census_tract),
    by = c("county_fips", "census_tract")
  ) %>%
  distinct(county_fips, census_tract, geoid) %>%
  rename(geoid_fallback = geoid)

ambiguous_tract_values <- tract_candidate_audit %>%
  filter(valid_candidate_count > 1)

evictions_geo <- evictions_study %>%
  left_join(spatial_assignments, by = "record_id") %>%
  left_join(
    unambiguous_fallback,
    by = c("county_fips", "census_tract")
  ) %>%
  left_join(
    tract_candidate_audit %>%
      select(county_fips, census_tract, valid_candidate_count, tract_code_status),
    by = c("county_fips", "census_tract")
  ) %>%
  mutate(
    valid_candidate_count = replace_na(valid_candidate_count, 0L),
    tract_code_status = replace_na(tract_code_status, "No valid tract-code match"),
    geoid_final = coalesce(geoid_spatial, geoid_fallback),
    geoid_source = case_when(
      !is.na(geoid_spatial) ~ "Spatial join from coordinates",
      is.na(geoid_spatial) & !is.na(geoid_fallback) ~
        "Non-ambiguous validated tract-code fallback",
      valid_candidate_count > 1 ~
        "Unresolved ambiguous tract code without spatial match",
      TRUE ~ "Unmatched"
    ),
    spatial_fallback_agree = case_when(
      !is.na(geoid_spatial) & !is.na(geoid_fallback) ~
        geoid_spatial == geoid_fallback,
      TRUE ~ NA
    )
  )

assignment_summary <- evictions_geo %>%
  summarise(
    total_residential_records = n(),
    coordinate_records = sum(record_id %in% spatial_assignments$record_id),
    spatially_assigned_records = sum(!is.na(geoid_spatial)),
    fallback_assigned_records = sum(
      is.na(geoid_spatial) & !is.na(geoid_fallback)
    ),
    final_assigned_records = sum(!is.na(geoid_final)),
    final_unmatched_records = sum(is.na(geoid_final)),
    final_match_rate = final_assigned_records / total_residential_records,
    records_with_both_assignments = sum(
      !is.na(geoid_spatial) & !is.na(geoid_fallback)
    ),
    assignments_in_agreement = sum(spatial_fallback_agree, na.rm = TRUE),
    assignments_in_conflict = sum(!spatial_fallback_agree, na.rm = TRUE)
  )

assignment_by_source <- evictions_geo %>%
  count(geoid_source, name = "records") %>%
  mutate(percent_of_study_records = records / nrow(evictions_geo) * 100) %>%
  arrange(desc(records))

assignment_by_borough <- evictions_geo %>%
  group_by(borough_label) %>%
  summarise(
    total_records = n(),
    matched_records = sum(!is.na(geoid_final)),
    unmatched_records = sum(is.na(geoid_final)),
    match_rate = matched_records / total_records,
    .groups = "drop"
  )

assignment_conflicts <- evictions_geo %>%
  filter(spatial_fallback_agree %in% FALSE) %>%
  count(
    borough_label, census_tract, geoid_spatial, geoid_fallback,
    name = "records",
    sort = TRUE
  )

ambiguous_record_summary <- evictions_geo %>%
  filter(valid_candidate_count > 1) %>%
  count(
    borough_label, county_fips, census_tract, geoid_source,
    name = "records",
    sort = TRUE
  )

write_csv(
  tract_candidate_audit,
  file.path(out_dir, "table_07_tract_code_candidate_audit.csv")
)
write_csv(
  ambiguous_tract_values,
  file.path(out_dir, "table_08_ambiguous_tract_values.csv")
)
write_csv(
  ambiguous_record_summary,
  file.path(out_dir, "table_09_ambiguous_record_resolution.csv")
)
write_csv(
  assignment_summary,
  file.path(out_dir, "table_10_geoid_assignment_summary.csv")
)
write_csv(
  assignment_by_source,
  file.path(out_dir, "table_11_geoid_assignment_by_source.csv")
)
write_csv(
  assignment_by_borough,
  file.path(out_dir, "table_12_geoid_assignment_by_borough.csv")
)
write_csv(
  assignment_conflicts,
  file.path(out_dir, "table_13_spatial_vs_fallback_conflicts.csv")
)

# ------------------------------------------------------------
# 6. Create eligible tract samples and balanced panels
# ------------------------------------------------------------

mapped_evictions <- evictions_geo %>%
  filter(!is.na(geoid_final)) %>%
  count(geoid = geoid_final, year, name = "executed_records")

# Mapping/spatial sample only requires a valid renter-household denominator.
# Included tracts with no assigned eviction records are true zero-count tracts
# within the tract-linked analysis.
spatial_eligible_tracts <- acs_tracts %>%
  filter(
    !is.na(renter_households),
    renter_households > 0
  )

spatial_panel <- spatial_eligible_tracts %>%
  st_drop_geometry() %>%
  select(
    geoid, tract_name, borough_label, county_fips, renter_households
  ) %>%
  tidyr::crossing(year = study_years) %>%
  left_join(mapped_evictions, by = c("geoid", "year")) %>%
  mutate(
    executed_records = replace_na(executed_records, 0L),
    annual_rate_per_1000_renter_households =
      executed_records / renter_households * 1000
  )

# Regression sample requires complete ACS predictor data.
regression_predictors_required <- c(
  "renter_share", "poverty_rate", "pct_black_latino", "median_income"
)
if (include_rent_burden) {
  regression_predictors_required <- c(
    regression_predictors_required,
    "rent_burden_30plus"
  )
}

regression_eligible_tracts <- acs_tracts %>%
  filter(
    !is.na(renter_households),
    renter_households > 0,
    !is.na(borough_label)
  ) %>%
  filter(if_all(all_of(regression_predictors_required), ~ !is.na(.x)))

regression_panel <- regression_eligible_tracts %>%
  st_drop_geometry() %>%
  select(
    geoid, tract_name, borough_label, county_fips, total_households,
    renter_households, renter_share, poverty_rate, pct_black_latino,
    median_income, rent_burden_30plus, severe_rent_burden_50plus
  ) %>%
  tidyr::crossing(year = study_years) %>%
  left_join(mapped_evictions, by = c("geoid", "year")) %>%
  mutate(
    executed_records = replace_na(executed_records, 0L),
    annual_rate_per_1000_renter_households =
      executed_records / renter_households * 1000,
    renter_share_10 = renter_share * 10,
    poverty_rate_10 = poverty_rate * 10,
    pct_black_latino_10 = pct_black_latino * 10,
    rent_burden_30plus_10 = rent_burden_30plus * 10,
    median_income_10k = median_income / 10000,
    borough_label = factor(borough_label),
    year = factor(year)
  )

analytic_sample_flow <- tibble(
  sample = c(
    "All residential records, descriptive trends",
    "Records assigned to a tract",
    "Records retained in spatial rate panel",
    "Records retained in complete-case regression panel",
    "Tracts eligible for spatial rates",
    "Tracts eligible for regression",
    "Regression tract-year observations"
  ),
  value = c(
    nrow(evictions_study),
    sum(!is.na(evictions_geo$geoid_final)),
    sum(spatial_panel$executed_records),
    sum(regression_panel$executed_records),
    n_distinct(spatial_panel$geoid),
    n_distinct(regression_panel$geoid),
    nrow(regression_panel)
  )
)

write_csv(
  analytic_sample_flow,
  file.path(out_dir, "table_14_analytic_sample_flow.csv")
)
write_csv(
  spatial_panel,
  file.path(out_dir, "data_01_spatial_tract_year_panel.csv")
)
write_csv(
  regression_panel,
  file.path(out_dir, "data_02_regression_tract_year_panel.csv")
)

# ------------------------------------------------------------
# 7. Tract-level and borough-level rates for maps/results
# ------------------------------------------------------------

tract_5year <- spatial_panel %>%
  group_by(geoid) %>%
  summarise(
    tract_name = first(tract_name),
    borough_label = first(borough_label),
    county_fips = first(county_fips),
    renter_households = first(renter_households),
    executed_records_2021_2025 = sum(executed_records),
    five_year_rate_per_1000_renter_households =
      executed_records_2021_2025 / renter_households * 1000,
    .groups = "drop"
  )

tract_5year_sf <- spatial_eligible_tracts %>%
  select(geoid, geometry) %>%
  left_join(tract_5year, by = "geoid")

tract_year_sf <- spatial_eligible_tracts %>%
  select(geoid, geometry) %>%
  left_join(spatial_panel, by = "geoid")

borough_rate_summary <- spatial_panel %>%
  group_by(borough_label, year) %>%
  summarise(
    executed_records = sum(executed_records),
    renter_households = sum(renter_households),
    annual_rate_per_1000_renter_households =
      executed_records / renter_households * 1000,
    .groups = "drop"
  )

tract_rate_summary <- tract_5year %>%
  summarise(
    eligible_tracts = n(),
    tracts_with_assigned_executions = sum(executed_records_2021_2025 > 0),
    tracts_with_zero_assigned_executions = sum(executed_records_2021_2025 == 0),
    assigned_executed_records = sum(executed_records_2021_2025),
    median_five_year_rate = median(
      five_year_rate_per_1000_renter_households
    ),
    mean_five_year_rate = mean(
      five_year_rate_per_1000_renter_households
    ),
    p95_five_year_rate = quantile(
      five_year_rate_per_1000_renter_households, 0.95
    ),
    max_five_year_rate = max(
      five_year_rate_per_1000_renter_households
    )
  )

top_tract_rates <- tract_5year %>%
  arrange(desc(five_year_rate_per_1000_renter_households)) %>%
  slice_head(n = 20)

write_csv(
  tract_5year,
  file.path(out_dir, "table_15_tract_five_year_eviction_rates.csv")
)
write_csv(
  borough_rate_summary,
  file.path(out_dir, "table_16_borough_annual_eviction_rates.csv")
)
write_csv(
  tract_rate_summary,
  file.path(out_dir, "table_17_tract_rate_summary.csv")
)
write_csv(
  top_tract_rates,
  file.path(out_dir, "table_18_top_20_tract_rates.csv")
)

p_borough_rate <- ggplot(
  borough_rate_summary,
  aes(year, annual_rate_per_1000_renter_households, color = borough_label)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = study_years) +
  scale_y_continuous(labels = label_number(accuracy = 0.1)) +
  labs(
    title = "Tract-Linked Executed Residential Eviction Rate by Borough",
    subtitle = "Annual assigned records per 1,000 ACS renter households, 2021-2025",
    x = NULL,
    y = "Records per 1,000 renter households",
    color = NULL,
    caption = paste(
      "Rates use records assigned to ACS tracts by spatial join or",
      "validated fallback; ACS 2019-2023 renter households."
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom") +
  export_background

rate_cap_95 <- quantile(
  tract_5year$five_year_rate_per_1000_renter_households,
  probs = 0.95,
  na.rm = TRUE
)

tract_5year_plot <- tract_5year_sf %>%
  mutate(
    mapped_rate = pmin(
      five_year_rate_per_1000_renter_households,
      rate_cap_95
    )
  )

p_tract_map <- ggplot(tract_5year_plot) +
  geom_sf(aes(fill = mapped_rate), color = "grey88", linewidth = 0.03) +
  scale_fill_viridis_c(
    option = "inferno",
    direction = -1,
    labels = label_number(accuracy = 1),
    limits = c(0, rate_cap_95),
    name = "Five-year records\nper 1,000 renter\nhouseholds"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Executed Residential Eviction Rate by NYC Census Tract",
    subtitle = "Tract-linked executed records, 2021-2025",
    caption = paste(
      "Note: Color scale capped at the 95th percentile for readability.",
      "Rates use ACS 2019-2023 renter households."
    )
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  ) +
  export_background

year_cap_95 <- quantile(
  spatial_panel$annual_rate_per_1000_renter_households,
  probs = 0.95,
  na.rm = TRUE
)

tract_year_plot <- tract_year_sf %>%
  mutate(
    mapped_rate = pmin(
      annual_rate_per_1000_renter_households,
      year_cap_95
    )
  )

p_year_maps <- ggplot(tract_year_plot) +
  geom_sf(aes(fill = mapped_rate), color = NA) +
  facet_wrap(~ year, ncol = 3) +
  scale_fill_viridis_c(
    option = "inferno",
    direction = -1,
    labels = label_number(accuracy = 1),
    limits = c(0, year_cap_95),
    name = "Annual records\nper 1,000 renter\nhouseholds"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Annual Executed Residential Eviction Rates by Census Tract",
    subtitle = "Tract-linked executed records, 2021-2025",
    caption = paste(
      "Note: Common color scale capped at the annual 95th percentile.",
      "Rates use ACS 2019-2023 renter households."
    )
  ) +
  theme_void(base_size = 10) +
  theme(plot.title = element_text(face = "bold"), legend.position = "right") +
  export_background

ggsave(
  file.path(out_dir, "fig_04_borough_annual_eviction_rates.png"),
  p_borough_rate, width = 9, height = 5.5, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_05_tract_five_year_eviction_rate_map.png"),
  p_tract_map, width = 9, height = 7, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_06_tract_annual_eviction_rate_maps.png"),
  p_year_maps, width = 12, height = 8.5, dpi = 300
)

# ------------------------------------------------------------
# 8. Spatial clustering: Global Moran's I and Local Moran/LISA
# ------------------------------------------------------------

moran_data <- tract_5year_sf %>%
  filter(
    !is.na(five_year_rate_per_1000_renter_households),
    is.finite(five_year_rate_per_1000_renter_households)
  ) %>%
  arrange(geoid)

neighbors_queen <- spdep::poly2nb(moran_data, queen = TRUE)
weights_queen <- spdep::nb2listw(
  neighbors_queen,
  style = "W",
  zero.policy = TRUE
)

neighbor_check <- moran_data %>%
  st_drop_geometry() %>%
  transmute(
    geoid,
    borough_label,
    n_neighbors = spdep::card(neighbors_queen)
  )

global_moran <- spdep::moran.test(
  moran_data$five_year_rate_per_1000_renter_households,
  listw = weights_queen,
  zero.policy = TRUE
)

set.seed(123)
global_moran_mc <- spdep::moran.mc(
  moran_data$five_year_rate_per_1000_renter_households,
  listw = weights_queen,
  nsim = 999,
  zero.policy = TRUE
)

global_moran_table <- tibble(
  sample = "All tracts with valid renter-household denominator",
  tracts = nrow(moran_data),
  morans_i = unname(global_moran$estimate[["Moran I statistic"]]),
  expected_i = unname(global_moran$estimate[["Expectation"]]),
  variance = unname(global_moran$estimate[["Variance"]]),
  z_value = unname(global_moran$statistic),
  analytic_p_value = global_moran$p.value,
  permutation_p_value_999 = global_moran_mc$p.value
)

# Sensitivity test limits unstable rates from very small denominators.
moran_sensitivity <- tract_5year_sf %>%
  filter(
    renter_households >= 100,
    !is.na(five_year_rate_per_1000_renter_households),
    is.finite(five_year_rate_per_1000_renter_households)
  ) %>%
  arrange(geoid)

neighbors_sensitivity <- spdep::poly2nb(moran_sensitivity, queen = TRUE)
weights_sensitivity <- spdep::nb2listw(
  neighbors_sensitivity,
  style = "W",
  zero.policy = TRUE
)
moran_test_sensitivity <- spdep::moran.test(
  moran_sensitivity$five_year_rate_per_1000_renter_households,
  listw = weights_sensitivity,
  zero.policy = TRUE
)

moran_sensitivity_table <- tibble(
  sample = "Sensitivity: tracts with at least 100 renter households",
  tracts = nrow(moran_sensitivity),
  morans_i = unname(moran_test_sensitivity$estimate[["Moran I statistic"]]),
  expected_i = unname(moran_test_sensitivity$estimate[["Expectation"]]),
  z_value = unname(moran_test_sensitivity$statistic),
  p_value = moran_test_sensitivity$p.value
)

local_moran_matrix <- spdep::localmoran(
  moran_data$five_year_rate_per_1000_renter_households,
  listw = weights_queen,
  zero.policy = TRUE
)

moran_lisa <- moran_data %>%
  mutate(
    rate_z = as.numeric(scale(five_year_rate_per_1000_renter_households)),
    lag_rate_z = spdep::lag.listw(weights_queen, rate_z, zero.policy = TRUE),
    local_i = local_moran_matrix[, "Ii"],
    local_p_value = local_moran_matrix[, "Pr(z != E(Ii))"],
    lisa_cluster = case_when(
      local_p_value <= 0.05 & rate_z > 0 & lag_rate_z > 0 ~ "High-High",
      local_p_value <= 0.05 & rate_z < 0 & lag_rate_z < 0 ~ "Low-Low",
      local_p_value <= 0.05 & rate_z > 0 & lag_rate_z < 0 ~ "High-Low",
      local_p_value <= 0.05 & rate_z < 0 & lag_rate_z > 0 ~ "Low-High",
      TRUE ~ "Not significant"
    ),
    lisa_cluster = factor(
      lisa_cluster,
      levels = c(
        "High-High", "Low-Low", "High-Low",
        "Low-High", "Not significant"
      )
    )
  )

lisa_cluster_summary <- moran_lisa %>%
  st_drop_geometry() %>%
  count(lisa_cluster, name = "tracts") %>%
  mutate(percent_of_spatial_sample = tracts / nrow(moran_lisa) * 100)

moran_scatter_data <- moran_lisa %>% st_drop_geometry()

p_moran_scatter <- ggplot(moran_scatter_data, aes(rate_z, lag_rate_z)) +
  geom_point(alpha = 0.3, size = 1, color = "grey30") +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, color = "#2C5282") +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  labs(
    title = "Moran Scatterplot of NYC Executed Eviction Rates",
    subtitle = paste0(
      "Global Moran's I = ",
      round(global_moran_table$morans_i, 3),
      ", p < .001"
    ),
    x = "Standardized five-year eviction rate",
    y = "Spatial lag of standardized rate",
    caption = "Queen contiguity, row-standardized weights; tract-linked records, 2021-2025."
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold")) +
  export_background

p_lisa <- ggplot(moran_lisa) +
  geom_sf(aes(fill = lisa_cluster), color = "white", linewidth = 0.02) +
  scale_fill_manual(
    values = c(
      "High-High" = "#B2182B",
      "Low-Low" = "#2166AC",
      "High-Low" = "#EF8A62",
      "Low-High" = "#67A9CF",
      "Not significant" = "grey88"
    ),
    drop = FALSE,
    name = "LISA cluster"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Local Moran's I Clusters of Executed Eviction Rates",
    subtitle = "Exploratory clusters using p <= .05, 2021-2025",
    caption = paste(
      "Note: Local tests are exploratory and not corrected for multiple comparisons.",
      "Rates use tract-linked records."
    )
  ) +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), legend.position = "right") +
  export_background

local_moran_sensitivity_matrix <- spdep::localmoran(
  moran_sensitivity$five_year_rate_per_1000_renter_households,
  listw = weights_sensitivity,
  zero.policy = TRUE
)

moran_lisa_sensitivity <- moran_sensitivity %>%
  mutate(
    rate_z = as.numeric(scale(five_year_rate_per_1000_renter_households)),
    lag_rate_z = spdep::lag.listw(weights_sensitivity, rate_z, zero.policy = TRUE),
    local_i = local_moran_sensitivity_matrix[, "Ii"],
    local_p_value = local_moran_sensitivity_matrix[, "Pr(z != E(Ii))"],
    lisa_cluster = case_when(
      local_p_value <= 0.05 & rate_z > 0 & lag_rate_z > 0 ~ "High-High",
      local_p_value <= 0.05 & rate_z < 0 & lag_rate_z < 0 ~ "Low-Low",
      local_p_value <= 0.05 & rate_z > 0 & lag_rate_z < 0 ~ "High-Low",
      local_p_value <= 0.05 & rate_z < 0 & lag_rate_z > 0 ~ "Low-High",
      TRUE ~ "Not significant"
    ),
    lisa_cluster = factor(
      lisa_cluster,
      levels = c(
        "High-High", "Low-Low", "High-Low",
        "Low-High", "Not significant"
      )
    )
  )

lisa_sensitivity_summary <- moran_lisa_sensitivity %>%
  st_drop_geometry() %>%
  count(lisa_cluster, name = "tracts") %>%
  mutate(percent_of_spatial_sample = tracts / nrow(moran_lisa_sensitivity) * 100)

p_moran_scatter_sensitivity <- ggplot(
  moran_lisa_sensitivity %>% st_drop_geometry(),
  aes(rate_z, lag_rate_z)
) +
  geom_point(alpha = 0.3, size = 1, color = "grey30") +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, color = "#2C5282") +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  labs(
    title = "Moran Scatterplot of NYC Executed Eviction Rates",
    subtitle = paste0(
      "Sensitivity sample (100+ renter households): Global Moran's I = ",
      round(moran_sensitivity_table$morans_i, 3),
      ", p < .001"
    ),
    x = "Standardized five-year eviction rate",
    y = "Spatial lag of standardized rate",
    caption = "Queen contiguity, row-standardized weights; tract-linked records, 2021-2025."
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold")) +
  export_background

p_lisa_sensitivity <- ggplot(moran_lisa_sensitivity) +
  geom_sf(aes(fill = lisa_cluster), color = "white", linewidth = 0.02) +
  scale_fill_manual(
    values = c(
      "High-High" = "#B2182B",
      "Low-Low" = "#2166AC",
      "High-Low" = "#EF8A62",
      "Low-High" = "#67A9CF",
      "Not significant" = "grey88"
    ),
    drop = FALSE,
    name = "LISA cluster"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Local Moran's I Clusters of Executed Eviction Rates",
    subtitle = "Sensitivity sample: tracts with at least 100 renter households",
    caption = paste(
      "Note: Local tests are exploratory and not corrected for multiple comparisons.",
      "Rates use tract-linked records, 2021-2025."
    )
  ) +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), legend.position = "right") +
  export_background

write_csv(
  neighbor_check,
  file.path(out_dir, "table_19_moran_neighbor_check.csv")
)
write_csv(
  global_moran_table,
  file.path(out_dir, "table_20_global_morans_i.csv")
)
write_csv(
  moran_sensitivity_table,
  file.path(out_dir, "table_21_global_morans_i_sensitivity.csv")
)
write_csv(
  moran_lisa %>% st_drop_geometry(),
  file.path(out_dir, "table_22_local_moran_lisa_clusters.csv")
)
write_csv(
  lisa_cluster_summary,
  file.path(out_dir, "table_23_lisa_cluster_summary.csv")
)
write_csv(
  moran_lisa_sensitivity %>% st_drop_geometry(),
  file.path(out_dir, "table_23b_lisa_clusters_minimum_100_renter_households.csv")
)
write_csv(
  lisa_sensitivity_summary,
  file.path(out_dir, "table_23c_lisa_cluster_summary_minimum_100_renter_households.csv")
)

ggsave(
  file.path(out_dir, "fig_07_moran_scatterplot.png"),
  p_moran_scatter, width = 7.5, height = 5.5, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_08_lisa_cluster_map.png"),
  p_lisa, width = 9, height = 7, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_07b_moran_scatterplot_minimum_100_renter_households.png"),
  p_moran_scatter_sensitivity, width = 7.5, height = 5.5, dpi = 300
)
ggsave(
  file.path(out_dir, "fig_08b_lisa_cluster_map_minimum_100_renter_households.png"),
  p_lisa_sensitivity, width = 9, height = 7, dpi = 300
)

# ------------------------------------------------------------
# 9. Count distribution and negative binomial regression
# ------------------------------------------------------------

count_distribution <- regression_panel %>%
  summarise(
    observations = n(),
    tracts = n_distinct(geoid),
    assigned_executed_records = sum(executed_records),
    mean_count = mean(executed_records),
    variance_count = var(executed_records),
    variance_to_mean_ratio = variance_count / mean_count,
    maximum_count = max(executed_records),
    zero_count_observations = sum(executed_records == 0),
    zero_percent = mean(executed_records == 0) * 100
  )

p_count_hist <- ggplot(regression_panel, aes(executed_records)) +
  geom_histogram(binwidth = 1, boundary = 0, color = "white", fill = "#2C5282") +
  scale_x_continuous(labels = label_comma()) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Distribution of Tract-Year Executed Eviction Counts",
    subtitle = "Complete-case regression sample, 2021-2025",
    x = "Executed records",
    y = "Tract-year observations",
    caption = "Source: NYC Open Data Evictions and ACS 2019-2023; author calculations."
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold")) +
  export_background

housing_terms <- "renter_share_10"
primary_terms <- c(
  "renter_share_10",
  "poverty_rate_10",
  "pct_black_latino_10",
  "median_income_10k"
)
if (include_rent_burden) {
  housing_terms <- c(housing_terms, "rent_burden_30plus_10")
  primary_terms <- append(primary_terms, "rent_burden_30plus_10", after = 1)
}

model_formula_base <- as.formula(
  paste(
    "executed_records ~",
    paste(housing_terms, collapse = " + "),
    "+ offset(log(renter_households))"
  )
)
model_formula_vulnerability <- as.formula(
  paste(
    "executed_records ~",
    paste(primary_terms, collapse = " + "),
    "+ offset(log(renter_households))"
  )
)
model_formula_adjusted <- as.formula(
  paste(
    "executed_records ~",
    paste(primary_terms, collapse = " + "),
    "+ borough_label + year + offset(log(renter_households))"
  )
)

model_poisson <- glm(
  model_formula_adjusted,
  family = poisson(link = "log"),
  data = regression_panel
)

poisson_dispersion <- sum(
  residuals(model_poisson, type = "pearson")^2
) / model_poisson$df.residual

model_nb_housing <- MASS::glm.nb(
  model_formula_base,
  data = regression_panel
)
model_nb_vulnerability <- MASS::glm.nb(
  model_formula_vulnerability,
  data = regression_panel
)
model_nb_adjusted <- MASS::glm.nb(
  model_formula_adjusted,
  data = regression_panel
)

model_fit <- tibble(
  model = c(
    "Poisson adjusted",
    "NB housing",
    "NB vulnerability",
    "NB adjusted primary"
  ),
  aic = c(
    AIC(model_poisson),
    AIC(model_nb_housing),
    AIC(model_nb_vulnerability),
    AIC(model_nb_adjusted)
  ),
  bic = c(
    BIC(model_poisson),
    BIC(model_nb_housing),
    BIC(model_nb_vulnerability),
    BIC(model_nb_adjusted)
  ),
  poisson_dispersion_ratio = c(poisson_dispersion, NA, NA, NA),
  observations = nrow(regression_panel)
)

tidy_nb_model <- function(model, model_name) {
  broom::tidy(model, exponentiate = TRUE, conf.int = TRUE) %>%
    mutate(
      model = model_name,
      percent_change = (estimate - 1) * 100
    ) %>%
    select(
      model, term, estimate, conf.low, conf.high,
      p.value, percent_change
    )
}

nb_all_models_irr <- bind_rows(
  tidy_nb_model(model_nb_housing, "NB housing"),
  tidy_nb_model(model_nb_vulnerability, "NB vulnerability"),
  tidy_nb_model(model_nb_adjusted, "NB adjusted primary")
)

term_labels <- c(
  renter_share_10 = "Renter share (+10 percentage points)",
  rent_burden_30plus_10 = "Rent-burdened renter share (+10 percentage points)",
  poverty_rate_10 = "Poverty rate (+10 percentage points)",
  pct_black_latino_10 = "Black/Latino share (+10 percentage points)",
  median_income_10k = "Median household income (+$10,000)"
)

primary_predictors <- broom::tidy(
  model_nb_adjusted,
  exponentiate = TRUE,
  conf.int = TRUE
) %>%
  filter(term %in% primary_terms) %>%
  mutate(
    predictor = recode(term, !!!term_labels),
    irr = estimate,
    percent_change = (irr - 1) * 100,
    interpretation = case_when(
      irr >= 1 ~ paste0(
        round(percent_change, 1),
        "% higher expected executed eviction rate"
      ),
      TRUE ~ paste0(
        round(abs(percent_change), 1),
        "% lower expected executed eviction rate"
      )
    )
  ) %>%
  select(
    predictor, irr, conf.low, conf.high, p.value,
    percent_change, interpretation
  )

regression_model_specification <- tibble(
  item = c(
    "Outcome",
    "Unit of analysis",
    "Exposure offset",
    "Primary model",
    "Controls",
    "ACS measurement period",
    "ACS predictor specification",
    "Poisson dispersion ratio"
  ),
  value = c(
    "Tract-year executed residential eviction/legal possession records",
    "Census tract-year, 2021-2025",
    "Log renter households",
    "Negative binomial regression",
    "Borough and year fixed effects",
    "ACS 2019-2023 5-year estimates",
    acs_specification,
    as.character(round(poisson_dispersion, 2))
  )
)

write_csv(
  count_distribution,
  file.path(out_dir, "table_24_regression_count_distribution.csv")
)
write_csv(
  model_fit,
  file.path(out_dir, "table_25_regression_model_fit.csv")
)
write_csv(
  nb_all_models_irr,
  file.path(out_dir, "table_26_negative_binomial_all_models_irr.csv")
)
write_csv(
  primary_predictors,
  file.path(out_dir, "table_27_negative_binomial_primary_predictors.csv")
)
write_csv(
  regression_model_specification,
  file.path(out_dir, "table_28_regression_model_specification.csv")
)
ggsave(
  file.path(out_dir, "fig_09_regression_count_distribution.png"),
  p_count_hist, width = 7.5, height = 5.5, dpi = 300
)

# Optional Word-ready primary results tables.
if (
  requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)
) {
  word_regression_table <- primary_predictors %>%
    transmute(
      Predictor = predictor,
      IRR = round(irr, 3),
      `95% CI` = paste0(round(conf.low, 3), " - ", round(conf.high, 3)),
      `p-value` = case_when(
        p.value < 0.001 ~ "< .001",
        TRUE ~ format(round(p.value, 3), nsmall = 3)
      ),
      `% change` = paste0(round(percent_change, 1), "%")
    )

  primary_fit <- model_fit %>%
    filter(model == "NB adjusted primary")

  word_fit_table <- tibble(
    Statistic = c("Observations", "AIC", "BIC", "Poisson dispersion ratio"),
    Value = c(
      as.character(primary_fit$observations),
      as.character(round(primary_fit$aic, 1)),
      as.character(round(primary_fit$bic, 1)),
      as.character(round(poisson_dispersion, 2))
    )
  )

  ft_primary <- flextable::flextable(word_regression_table) %>%
    flextable::autofit() %>%
    flextable::bold(part = "header") %>%
    flextable::set_caption(
      "Negative Binomial Regression Predicting Executed Residential Eviction Counts"
    )

  ft_fit <- flextable::flextable(word_fit_table) %>%
    flextable::autofit() %>%
    flextable::bold(part = "header") %>%
    flextable::set_caption("Model Fit and Specification")

  regression_doc <- officer::read_docx() %>%
    officer::body_add_par("Regression Results", style = "heading 1") %>%
    officer::body_add_par(
      paste(
        "Incident rate ratios are from the primary negative binomial model.",
        "The outcome is tract-year executed residential eviction/legal",
        "possession records; the model uses log renter households as an offset",
        "and includes borough and year fixed effects."
      ),
      style = "Normal"
    ) %>%
    flextable::body_add_flextable(ft_primary) %>%
    officer::body_add_par("", style = "Normal") %>%
    flextable::body_add_flextable(ft_fit)

  print(
    regression_doc,
    target = file.path(out_dir, "table_29_regression_results_word_ready.docx")
  )
}

# ------------------------------------------------------------
# 10. Create a concise run summary
# ------------------------------------------------------------

run_summary <- tibble(
  result = c(
    "Residential executed records in study period",
    "Records assigned to tracts",
    "Final GEOID assignment rate",
    "Spatial-rate eligible tracts",
    "Regression observations",
    "Global Moran's I",
    "Global Moran's I p-value",
    "Poisson dispersion ratio",
    "Primary negative binomial AIC"
  ),
  value = c(
    as.character(nrow(evictions_study)),
    as.character(assignment_summary$final_assigned_records),
    scales::percent(assignment_summary$final_match_rate, accuracy = 0.1),
    as.character(nrow(tract_5year)),
    as.character(nrow(regression_panel)),
    as.character(round(global_moran_table$morans_i, 3)),
    format(global_moran_table$analytic_p_value, scientific = TRUE),
    as.character(round(poisson_dispersion, 2)),
    as.character(round(AIC(model_nb_adjusted), 1))
  )
)

write_csv(
  run_summary,
  file.path(out_dir, "table_30_run_summary.csv")
)

message("Analysis complete. Outputs saved to: ", out_dir)
