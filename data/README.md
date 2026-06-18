# Data

## NYC executed eviction records

Download the public **Evictions** dataset from [NYC Open Data](https://data.cityofnewyork.us/City-Government/Evictions/6z8x-wfk4) and save the export as:

```text
data/Evictions_20260526.xlsx
```

The analysis accepts either Excel or CSV input. If the filename differs, set the `EVICTION_FILE` environment variable to its location.

The raw record-level file is excluded from Git because it contains address-level eviction records and can be recreated from the public source. The analysis uses:

- executed date
- residential/commercial classification
- borough
- source census tract
- latitude
- longitude

## American Community Survey

`acs_tract_predictors_2019_2023.csv` is a saved tract-level table derived from the Census Bureau's 2023 ACS 5-year API. It supports an offline fallback when a fresh API request is unavailable.

The script requests these concepts:

- occupied and renter households
- poverty population and count
- median household income
- total, Black, and Latino population
- renter gross-rent burden

Set `USE_EXISTING_ACS=true` to force use of the saved table. A fresh ACS request is preferred because it includes the complete rent-burden specification.

## Census geography

The script downloads 2023 Census tract cartographic boundaries for the five NYC counties through `tigris`. Both eviction points and tract polygons are transformed to WGS 84 (`EPSG:4326`) before the spatial join.

## Credentials

A Census API key is optional but recommended. Store it in the environment:

```r
Sys.setenv(CENSUS_API_KEY = "your-key")
```

Never commit the key to Git.
