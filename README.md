# rClimateIndex

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24819983.svg)](https://doi.org/10.5281/zenodo.24819983)

R package to retrieve the main **global climate and teleconnection indices**
published by NOAA and to relate them to local climate series.

Version 0.2.0 is a full rebuild of the original scripts: no spatial or
NetCDF dependencies, current NOAA addresses, tidy data frames, local cache.
The original scripts and data are kept in [`legacy/`](legacy).

## Installation

```r
# install.packages("remotes")
remotes::install_github("alfcrisci/rClimateIndex", build_vignettes = TRUE)
```

A complete guide in Italian (indices, preparation, correlations, Italian
climate, forecasts and how to read them, dashboard, common problems) is in the
vignette: `vignette("rClimateIndex")`.

## Available indices

```r
library(rClimateIndex)
list_indices()
```

| group      | indices |
|------------|---------|
| atmosphere | `nao`, `nao_jones`, `ao`, `aao`, `pna`, `ea`, `eawr`, `scand`, `poleur`, `tnh`, `wp`, `epo`, `np`, `qbo`, `qbo50` |
| ENSO       | `soi`, `nino12`, `nino3`, `nino34`, `nino4`, `oni`, `mei`, `best`, `tni` |
| Pacific    | `pdo`, `tpi` |
| Atlantic   | `amo` (ERSST v5, NCEI), `amm`, `tna`, `tsa`, `whwp`; `amo_kaplan`, `amo_smooth`, `amo_long` (PSL, stopped in 2023) |
| Mediterranean | `ncp` (1948-2005); daily `moi1_daily`, `saoi_daily` |
| Indian     | `dmi` (Indian Ocean Dipole, ERSST v5, NCEI), `dmi_hadisst` (PSL) |
| tropical   | `mjo_daily` (Madden-Julian Oscillation RMM; `value` = amplitude, plus `rmm1`, `rmm2`, `phase`) |
| cosmic rays | `cosmic_oulu_daily` (Oulu neutron monitor, since 1964), `cosmic_rome_daily` (Rome); from NMDB |
| global     | `solar`, `gmsst` |
| daily      | `ao_daily`, `nao_daily`, `pna_daily`, `aao_daily` |

Sources: NOAA Physical Sciences Laboratory, Climate Prediction Center and
National Centers for Environmental Information; Climatic Research Unit,
University of East Anglia (Mediterranean indices); Australian Bureau of
Meteorology (MJO).

The CRU publishes the MOI daily only, because a monthly MOI can be computed
in different ways: use `monthly_from_daily()`. The CRU Mediterranean files
are not updated regularly (MOI to 2022, SaOI to 2023,
NCP to 2005).

## Usage

```r
# one index
nao <- get_index("nao", start = 1950)
plot_index(nao)

# several monthly indices in one table
tele <- get_indices(c("nao", "ao", "ea", "soi", "nino34"), start = 1979)

# winter (DJF) means; DJF 2010 = Dec 2009 - Feb 2010
seasonal_index(tele, "DJF")

# standardized anomalies with respect to 1991-2020
index_anomaly(tele, ref = c(1991, 2020), standardize = TRUE)

# Mediterranean Oscillation, daily -> monthly
moi <- monthly_from_daily(get_index("moi1_daily"))

# daily NAO and its monthly means
nao_d <- get_index("nao_daily")
monthly_from_daily(nao_d)

# lagged correlation of a local monthly series with the indices
# y: data.frame(date, value), e.g. monthly precipitation of a station
teleconnection_cor(y, tele, lags = 0:6, months = c(12, 1, 2))
```

Downloaded files are cached in `tools::R_user_dir("rClimateIndex", "cache")`
for 7 days (`max_age`); `index_cache(clear = TRUE)` empties the cache.
Files already on disk can be read with `read_index_file()`.

## Dashboard of indices and Italian climate

```r
# temperature and precipitation of the 5 ISTAT macro-areas (ERA5, Open-Meteo)
clima <- get_italy_climate(start = 1979)

# single HTML file, works offline
index_dashboard(years = 10, climate = clima, file = "dashboard.html")
```

The page has three tabs: **Indici** (monthly plots of the indices over the
last N years), **Correlazioni con le zone climatiche italiane** (correlation
plots between each group of indices and temperature and precipitation of
Nord-Ovest, Nord-Est, Centro, Sud and Isole, with season, lag, period and
method selectable, plus the anomaly plots of the five areas) and
**Previsioni** (forecasts for the next 1-3 months). Each tab has its own
filters and tables, and the open tab is kept in the address
(`dashboard.html#previsioni`). Areas are the mean
of 3-4 points each (`italy_areas()`); pass your own table to
`get_italy_climate(areas = ...)` to change them. The first download takes about
10 minutes (one request per point, 30 s apart to respect the free Open-Meteo
limits); data are then cached for 30 days.

## Forecasts of temperature and precipitation anomalies

```r
tele <- get_indices(c("nao", "ao", "ea", "eawr", "scand", "poleur", "soi",
                      "nino34", "pdo", "amo", "tna", "dmi", "qbo"), start = 1979)
fc <- forecast_anomalies(clima, tele)          # automatic predictor selection
fc
fc_nao <- forecast_anomalies(clima, tele, predictors = c("nao", "ea"))   # manual
```

For each area, variable and lead time (1-3 months) a regression of the
standardized monthly anomaly is fitted on the indices most correlated with
it (each at its best lag), on persistence and on a trend, using only the
cases of the same season. Skill (cross-validated correlation and MSSS) and
uncertainty (80% and 95% intervals, tercile probabilities) come from
leave-one-year-out cross-validation that repeats the predictor selection in
every fold; models that do not beat climatology fall back to it.
`index_dashboard()` shows these forecasts in a dedicated section
(`forecast = TRUE`, the default).

**Check with dynamical models and verification.** For the first month,
`dynamic_month1(fc)` builds an estimate from the days already observed
(Open-Meteo analysis) and the 51 members of the ECMWF ensemble (EC46/SEAS5,
Open-Meteo seasonal API), with the same tercile limits as the statistical
forecast. `archive_forecast(fc, dyn)` saves each issue and
`verify_forecasts(clima)` compares the archived forecasts with ERA5 once the
target months are observed (tercile hit rate, RPSS, coverage of the 80%
interval, mean absolute error). `index_dashboard()` does all of this by
default (`dynamic = TRUE`, `archive = TRUE`) and shows it in the Previsioni tab.

Statistical monthly forecasts over Italy have modest skill: read the
probabilities and the skill scores, not only the central value.

## Citation

Please cite the original data providers (NOAA PSL, CPC, NCEI) and the
references given on each index page of
<https://psl.noaa.gov/data/climateindices/list/>.

## License

GPL-3. See the [LICENSE](LICENSE) file.
