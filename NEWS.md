# rClimateIndex 0.3.0

* New indices: East Atlantic (`ea`), Scandinavia (`scand`), Polar/Eurasia
  (`poleur`) and TNH (`tnh`) from the CPC teleconnection table; Mediterranean
  indices from CRU: WeMOI (`wemoi`), North Sea-Caspian (`ncp`), daily MOI
  (`moi1_daily`, `moi2_daily`) and SaOI (`saoi_daily`); Madden-Julian
  Oscillation RMM, daily (`mjo_daily`), from the Bureau of Meteorology.
* Breaking: the PSL index previously called `ea` is the East Atlantic /
  Western Russia pattern and is now `eawr`; `ea` is the true East Atlantic.
* New parsers in `read_index_file()`: `table12`, `cpc_tele`, `ym`, `ymd`,
  `bom_rmm`; `ncei` kept as an alias of `table12`.
* `list_indices()` gains the `field` and `missing` columns.
* Downloads send a User-Agent (some servers refuse anonymous requests).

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
