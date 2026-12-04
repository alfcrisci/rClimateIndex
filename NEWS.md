# rClimateIndex 0.5.0

* `dynamic_month1()`: dynamical estimate of the first forecast month from
  Open-Meteo (observed days from the forecast API analysis + 51 members of the
  ECMWF EC46/SEAS5 ensemble from the seasonal API), with the same tercile
  limits as the statistical forecast.
* `archive_forecast()`, `verify_forecasts()`, `forecast_archive_dir()`:
  archive of the issued forecasts and verification against ERA5 (tercile hit
  rate, RPSS, 80% interval coverage, MAE vs climatology).
* `forecast_anomalies()` returns `clim_mean`, `t_low`, `t_high`.
* Dashboard: ECMWF estimate next to the statistical first month (diamond and
  tercile row) and a verification section in the Previsioni tab
  (`dynamic`, `archive`, `archive_dir`).
* The dashboard is organised in three tabs (Indici, Correlazioni con le zone
  climatiche italiane, Previsioni), each with its own filters and tables; the
  open tab is kept in the page address.
* Up-to-date sources for indices that had stopped or lagged: `soi` from CPC
  (new `cpc_soi` parser), `qbo` and new `qbo50` from the FU Berlin / KIT
  Singapore radiosonde series (new `kit_qbo` parser; the PSL QBO was based on
  the NCEP/NCAR Reanalysis, discontinued in March 2026), `amo` and `dmi` from
  NCEI ERSST v5 (`ym` parser gains a column argument through `field`). The
  old versions remain as `amo_kaplan`, `amo_smooth`, `amo_long`, `dmi_hadisst`.
* `nao`, `pna`, `eawr`, `wp` and `epo` are now read from the CPC
  teleconnection table, updated earlier than the PSL copies.
* `forecast_anomalies()`: predictors are chosen by their correlation with the
  target net of the trend (indices sharing only the warming trend are no
  longer preferred); the central value is the expected anomaly (for
  precipitation, the mean of the back-transformed distribution, so that
  climatology gives 0 mm).
* Cosmic rays: daily count rates of the Oulu (`cosmic_oulu_daily`, since 1964)
  and Rome (`cosmic_rome_daily`) neutron monitors from NMDB, new `nmdb`
  parser; included in the dashboard and usable as forecast predictors.
* `get_indices()` now accepts daily indices and converts them to monthly
  means.
* New vignette (in Italian) `vignette("rClimateIndex")` documenting the whole
  package, including how to read the forecasts.
* `forecast_anomalies()`: statistical forecasts of monthly temperature and
  precipitation anomalies of the Italian macro-areas for the next 1-3 months,
  from indices (automatic selection from the lagged correlations or manual),
  persistence and trend; seasonal training window; leave-one-year-out
  cross-validation with predictor selection inside each fold; 80% and 95%
  intervals, tercile probabilities, skill (r, MSSS) and fallback to
  climatology for models without skill.
* `index_dashboard()` gains a forecast section (`forecast`, `forecast_args`).

# rClimateIndex 0.4.0

* `index_dashboard()`: self-contained interactive HTML dashboard with monthly
  plots of the indices over the last N years, corrplot-style correlation
  matrices by index group against temperature and precipitation of the five
  Italian macro-areas (season, lag, period and Pearson/Spearman selectable),
  area anomaly plots and a table view; light and dark themes.
* `get_italy_climate()`: monthly mean temperature and total precipitation of
  the ISTAT macro-areas from ERA5 via the Open-Meteo archive API, with cache.
* `italy_areas()`: points used for each macro-area.
* Removed the indices `wemoi` and `moi2_daily`.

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
