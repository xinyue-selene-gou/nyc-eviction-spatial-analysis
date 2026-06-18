# Spatial Join and ACS Merge: Technical Workflow

## Why the linkage requires two different joins

This project combines three data structures:

1. Eviction records: one row per executed eviction, with coordinates and a source tract field.
2. Census tract polygons: one geometry per tract, identified by an 11-digit GEOID.
3. ACS estimates: one attribute row per tract, also identified by GEOID.

The eviction-to-tract step is a **spatial join** because individual records begin as geographic points. The ACS-to-tract and count-to-panel steps are **relational joins** because both sides already share a standardized GEOID.

## Step 1: Define a consistent tract universe

The analysis uses 2023 Census tract boundaries for New York City's five counties:

| Borough | County FIPS |
|---|---|
| Bronx | 005 |
| Brooklyn | 047 |
| Manhattan | 061 |
| Queens | 081 |
| Staten Island | 085 |

Using one tract vintage for both geometry and ACS attributes prevents accidental joins across incompatible geographic definitions.

The tract geometry is:

- reduced to `GEOID` and geometry
- transformed to `EPSG:4326`
- repaired with `st_make_valid()`

The ACS table is merged to this geometry using the 11-digit GEOID.

## Step 2: Prepare eviction coordinates

The record-level data is restricted to:

- residential records
- executed dates from 2021 through 2025
- recognized NYC boroughs

Latitude and longitude are converted to numeric values. Records used for the spatial join must have nonmissing coordinates within a broad NYC-area bounding box:

```r
between(latitude, 40.0, 41.2)
between(longitude, -75.0, -72.5)
```

The bounding box is a basic quality-control screen. It removes impossible or severely malformed coordinates before geometry creation.

Valid records are converted to points:

```r
eviction_points <- st_as_sf(
  evictions_with_coords,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE
)
```

Keeping the original coordinate columns makes later diagnostics easier.

## Step 3: Point-in-polygon assignment

Each point is joined to the tract polygon that contains it:

```r
spatial_assignments <- eviction_points %>%
  st_join(
    tract_shapes %>% select(geoid),
    join = st_within,
    left = TRUE
  ) %>%
  st_drop_geometry() %>%
  select(record_id, geoid_spatial = geoid)
```

Design choices:

- `st_within` expresses the intended relationship directly: the point must be inside the polygon.
- `left = TRUE` preserves point records that fail to match, allowing the failure rate to be measured.
- Only GEOID is carried from the polygon layer, preventing duplicate or unnecessary columns.
- Geometry is dropped after assignment because subsequent record-level auditing is relational.

## Step 4: Interpret the source tract field cautiously

Census tract GEOIDs contain:

```text
state FIPS + county FIPS + six-digit tract code
```

The six-digit tract code uses an implied decimal. A numeric source value may therefore be ambiguous after spreadsheet import. For example, a value such as `286` could correspond to different zero-padding/decimal interpretations.

The script creates two candidates:

```r
candidate_implied_decimal = str_pad(tract_num, 6, pad = "0")
candidate_whole_tract = str_pad(tract_num * 100, 6, pad = "0")
```

Each candidate is combined with the record's county and checked against the actual ACS tract universe. The source code is eligible as a fallback only if exactly one valid GEOID remains.

This is safer than mechanically padding every source value because:

- some values have multiple plausible interpretations
- source values may be outdated or incorrect
- the borough label and point coordinates can disagree
- guessing would create false precision

## Step 5: Resolve assignments by an explicit hierarchy

The final GEOID uses:

1. coordinate-based spatial assignment
2. unique validated source-code fallback
3. unresolved/missing

```r
geoid_final = coalesce(geoid_spatial, geoid_fallback)
```

Observed diagnostics:

| Assignment result | Records |
|---|---:|
| Study records | 49,666 |
| Valid coordinate records | 46,895 |
| Spatially assigned | 46,894 |
| Added by validated fallback | 1 |
| Final assigned | 46,895 |
| Unmatched | 2,771 |
| Final match rate | 94.4% |

Among records with both assignments, 1,482 spatial and fallback GEOIDs conflicted. This supports the decision to prioritize point locations and treat the source field as a diagnostic/fallback rather than ground truth.

## Step 6: Aggregate records before merging ACS predictors

After assignment, the record-level file is aggregated:

```r
mapped_evictions <- evictions_geo %>%
  filter(!is.na(geoid_final)) %>%
  count(geoid = geoid_final, year, name = "executed_records")
```

Aggregation changes the unit of analysis from an eviction event to a tract-year.

The ACS data remains at one row per tract. Its 2019-2023 five-year estimates are treated as time-invariant tract characteristics across the 2021-2025 panel. That choice improves small-area reliability but limits year-specific interpretation.

## Step 7: Build the balanced tract-year panel

The panel is created from the ACS tract universe, not from observed eviction records:

```r
eligible_tracts %>%
  crossing(year = 2021:2025) %>%
  left_join(mapped_evictions, by = c("geoid", "year")) %>%
  mutate(executed_records = replace_na(executed_records, 0L))
```

This order matters:

- `crossing()` creates every eligible tract-year combination.
- `left_join()` adds observed counts without discarding tract-years.
- missing counts become zero only after establishing that the tract is in the eligible universe.

A direct join from the eviction table would exclude zero-event tract-years and bias descriptive rates and count models.

Two panels are created:

- Spatial-rate panel: tracts with a positive renter-household denominator.
- Regression panel: tracts additionally complete on required ACS predictors.

## Step 8: Calculate rates and model exposure

Descriptive tract-year rates use:

```text
executed records / ACS renter households x 1,000
```

Regression models retain the count outcome and include:

```r
offset(log(renter_households))
```

The offset models the expected count relative to the population at risk rather than treating renter households as an ordinary predictor.

## Step 9: Audit instead of assuming

The script exports:

- candidate tract-code validation
- ambiguous source values
- ambiguous-record resolution
- overall and borough-specific match rates
- spatial-versus-fallback conflicts
- analytic sample flow

These checks make the linkage inspectable and expose where geographic uncertainty enters the analysis.

## Limitations

- The data measures executed formal evictions/legal possessions, not filings or informal displacement.
- Unmatched records are excluded from tract-linked analyses.
- Coordinates and tract boundaries can contain positional or vintage errors.
- ACS 5-year estimates overlap the outcome period and are held constant in the panel.
- Rate estimates can be unstable for tracts with small renter-household denominators.
- LISA classifications are exploratory and are not corrected for multiple comparisons.
- Regression coefficients describe associations, not causal effects.
