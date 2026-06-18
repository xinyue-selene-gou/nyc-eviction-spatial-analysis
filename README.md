# NYC Evictions, Neighborhood Vulnerability, and Spatial Clustering

This repository contains a reproducible spatial analysis of **executed residential eviction/legal-possession records in New York City, 2021-2025**. It links address-level eviction coordinates to Census tracts, merges tract-level American Community Survey characteristics, maps eviction rates, tests spatial clustering, and estimates negative binomial count models.

The project is designed to make the geographic linkage auditable. It does not simply trust the source census-tract field: coordinates are used as the primary assignment, numeric tract codes are validated only as a fallback, and disagreements are exported for review.

## Project Highlights

- Cleaned **49,666** residential execution records from NYC Open Data.
- Assigned **46,895 records (94.4%)** to Census tracts.
- Assigned **46,894 records spatially** with latitude/longitude.
- Audited **1,482 conflicts** between coordinate-based and source-code assignments.
- Built a balanced panel of **2,228 tracts across 2021-2025**.
- Estimated rates per 1,000 renter households using ACS denominators.
- Tested Global Moran's I and mapped Local Moran/LISA clusters.
- Modeled **10,960 tract-year observations** with negative binomial regression.

## Research Questions

1. How did executed residential evictions change across NYC from 2021 through 2025?
2. How were tract-level eviction rates distributed across the city?
3. Did high and low eviction-rate tracts cluster spatially?
4. How were neighborhood housing and socioeconomic characteristics associated with tract-year eviction counts?

## Data Integration Workflow

```mermaid
flowchart LR
    A["NYC eviction records"] --> B["Clean dates, boroughs, coordinates"]
    B --> C["Convert coordinates to sf points"]
    D["2023 Census tract polygons"] --> E["Point-in-polygon spatial join"]
    C --> E
    B --> F["Validate numeric tract-code candidates"]
    D --> F
    E --> G["Choose spatial GEOID first"]
    F --> G
    G --> H["Aggregate records by GEOID and year"]
    I["2019-2023 ACS tract estimates"] --> J["Merge attributes by 11-digit GEOID"]
    D --> J
    J --> K["Expand eligible tracts across 2021-2025"]
    H --> L["Left join counts; replace missing counts with zero"]
    K --> L
    L --> M["Rates, maps, Moran's I/LISA, regression"]
```

### 1. Coordinate-based tract assignment

Records with plausible NYC coordinates are converted to `sf` point features in WGS 84 (`EPSG:4326`). The Census tract polygons are transformed to the same coordinate reference system and validated. A point-in-polygon join assigns the tract GEOID:

```r
spatial_assignments <- eviction_points %>%
  st_join(
    tract_shapes %>% select(geoid),
    join = st_within,
    left = TRUE
  )
```

`st_within` is used because each eviction point should fall inside one tract polygon. Coordinates are preferred to the source tract field because the audit found many records where the numeric field disagreed with the point location.

### 2. Validated tract-code fallback

The source tract value is numeric and can lose the implied decimal structure used in six-digit Census tract codes. For each borough/county and source value, the script creates two possible encodings:

- left-pad the value to six digits
- multiply by 100 and then left-pad to six digits

Candidates are retained only if they match a real GEOID in the ACS tract universe. A fallback is allowed only when exactly one valid candidate exists. Ambiguous values are never guessed.

Final assignment follows:

```r
geoid_final = coalesce(geoid_spatial, geoid_fallback)
```

This preserves the coordinate assignment whenever available and uses the source field only for an unambiguous unmatched record.

### 3. ACS attribute merge

ACS estimates and tract polygons share the same 11-digit GEOID. The workflow first attaches ACS variables to tract geometry:

```r
acs_tracts <- tract_shapes %>%
  left_join(acs_data, by = "geoid")
```

Evictions are then aggregated to `GEOID x year`. Eligible ACS tracts are crossed with all five study years before counts are joined:

```r
spatial_panel <- eligible_tracts %>%
  crossing(year = 2021:2025) %>%
  left_join(mapped_evictions, by = c("geoid", "year")) %>%
  mutate(executed_records = replace_na(executed_records, 0L))
```

Creating the balanced panel first is essential. A direct inner join would retain only tract-years with an observed eviction and would incorrectly remove meaningful zero-count observations.

For a fuller explanation, see [docs/SPATIAL_JOIN_WORKFLOW.md](docs/SPATIAL_JOIN_WORKFLOW.md).

## Selected Findings

- Recorded executions increased from 160 in 2021 to 17,821 in 2025; interpretation must account for the pandemic-era eviction moratorium and legal backlog.
- The main tract sample contained 2,228 tracts and 46,761 assigned records.
- Global Moran's I was positive and statistically significant. The estimate increased substantially after excluding tracts with fewer than 100 renter households, showing that small denominators materially affect rate-based spatial statistics.
- The count distribution was strongly overdispersed, supporting negative binomial rather than Poisson regression.
- Regression results are associational, not causal. They should also be interpreted in light of ACS timing, record-level match coverage, and the distinction between executed evictions and filings or informal displacement.

## Selected Outputs

### Five-year tract eviction rates

![Executed residential eviction rate by NYC Census tract](outputs/figures/fig_05_tract_five_year_eviction_rate_map.png)

### Local Moran/LISA sensitivity analysis

![Local Moran clusters among tracts with at least 100 renter households](outputs/figures/fig_08b_lisa_cluster_map_minimum_100_renter_households.png)

## Repository Structure

```text
.
|-- code/
|   `-- analysis.R
|-- data/
|   |-- README.md
|   `-- acs_tract_predictors_2019_2023.csv
|-- docs/
|   |-- NYC_Eviction_Spatial_Analysis_Gou.pdf
|   `-- SPATIAL_JOIN_WORKFLOW.md
|-- outputs/
|   |-- figures/
|   `-- tables/
`-- README.md
```

## Reproduce the Analysis

1. Download the NYC Open Data eviction export described in [data/README.md](data/README.md).
2. Save it as `data/Evictions_20260526.xlsx`, or set `EVICTION_FILE`.
3. Optionally set `CENSUS_API_KEY`.
4. From the repository root, run:

```r
source("code/analysis.R")
```

The complete regenerated output set will be written to `outputs/generated/`.

## Tools

R, `sf`, `tidycensus`, `tigris`, `spdep`, `tidyverse`, `MASS`, `broom`, `ggplot2`

## Report

[Read the final project paper](docs/NYC_Eviction_Spatial_Analysis_Gou.pdf)

## Author

Xinyue (Selene) Gou  
M.S. Quantitative Methods in the Social Sciences, CUNY Graduate Center
