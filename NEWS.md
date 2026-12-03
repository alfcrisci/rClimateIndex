# rClimateIndex 0.2.0

* Full rebuild as an installable R package.
* `list_indices()`: catalogue of 35 NOAA indices (31 monthly, 4 daily).
* `get_index()`, `get_indices()`: download with local cache; tidy data frames.
* `read_index_file()`: parsers for NOAA PSL, NCEI and CPC daily formats.
* `seasonal_index()`, `index_anomaly()`, `monthly_from_daily()`: preparation.
* `teleconnection_cor()`: lagged correlations between a local series and indices.
* `plot_index()`: bar plot with running mean.
* Removed dependencies on retired packages (`ncdf`, `rgdal`, `rts`); updated
  NOAA addresses from esrl.noaa.gov to psl.noaa.gov.
* Original scripts and data moved to `legacy/`.
