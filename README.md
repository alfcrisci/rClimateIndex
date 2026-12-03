# rClimateIndex

R package to retrieve the main **global climate and teleconnection indices**
published by NOAA and to relate them to local climate series.

Version 0.2.0 is a full rebuild of the original scripts: no spatial or
NetCDF dependencies, current NOAA addresses, tidy data frames, local cache.
The original scripts and data are kept in [`legacy/`](legacy).

## Installation

```r
# install.packages("remotes")
remotes::install_github("alfcrisci/rClimateIndex")
```

## Available indices

```r
library(rClimateIndex)
list_indices()
```

| group      | indices |
|------------|---------|
| atmosphere | `nao`, `nao_jones`, `ao`, `aao`, `pna`, `ea`, `wp`, `epo`, `np`, `qbo` |
| ENSO       | `soi`, `nino12`, `nino3`, `nino34`, `nino4`, `oni`, `mei`, `best`, `tni` |
| Pacific    | `pdo`, `tpi` |
| Atlantic   | `amo`, `amo_smooth`, `amo_long`, `amm`, `tna`, `tsa`, `whwp` |
| Indian     | `dmi` (Indian Ocean Dipole) |
| global     | `solar`, `gmsst` |
| daily      | `ao_daily`, `nao_daily`, `pna_daily`, `aao_daily` |

Sources: NOAA Physical Sciences Laboratory, Climate Prediction Center and
National Centers for Environmental Information.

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

## Citation

Please cite the original data providers (NOAA PSL, CPC, NCEI) and the
references given on each index page of
<https://psl.noaa.gov/data/climateindices/list/>.

## License

GPL-3. See the [LICENSE](LICENSE) file.
