# Analysis Code

`analysis.R` contains the complete workflow:

1. Clean executed residential eviction records for 2021-2025.
2. Download ACS tract estimates and Census tract boundaries.
3. Assign eviction coordinates to tracts with a point-in-polygon join.
4. Validate the source tract field as a limited fallback.
5. Audit match rates, ambiguities, and spatial-versus-source conflicts.
6. Create balanced tract-year panels and merge ACS predictors by GEOID.
7. Calculate rates, maps, Global Moran's I, and Local Moran/LISA clusters.
8. Estimate negative binomial count models with renter households as exposure.

Run the script from the repository root:

```r
source("code/analysis.R")
```

See [`../docs/SPATIAL_JOIN_WORKFLOW.md`](../docs/SPATIAL_JOIN_WORKFLOW.md) for the spatial linkage rationale.
