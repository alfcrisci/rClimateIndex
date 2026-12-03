psl <- function(file) paste0("https://psl.noaa.gov/data/correlation/", file)
cpc_daily <- function(file) paste0("https://ftp.cpc.ncep.noaa.gov/cwlinks/", file)

#' Catalogue of available climate indices
#'
#' Lists the indices that \code{\link{get_index}} can download, with their
#' source, frequency and data URL.
#'
#' @param frequency character Optional filter: \code{"monthly"} or
#'   \code{"daily"}.
#' @param group character Optional filter on the index group, one of
#'   \code{"atmosphere"}, \code{"enso"}, \code{"pacific"}, \code{"atlantic"},
#'   \code{"indian"}, \code{"global"}.
#' @return A data.frame with columns \code{id}, \code{name}, \code{group},
#'   \code{frequency}, \code{source}, \code{format} and \code{url}.
#' @examples
#' list_indices()
#' list_indices(group = "enso")
#' list_indices(frequency = "daily")
#' @export
list_indices <- function(frequency = NULL, group = NULL) {
  cat_df <- index_catalog()
  if (!is.null(frequency)) cat_df <- cat_df[cat_df$frequency %in% frequency, ]
  if (!is.null(group)) cat_df <- cat_df[cat_df$group %in% group, ]
  rownames(cat_df) <- NULL
  cat_df
}

index_catalog <- function() {
  rows <- list(
    # id, name, group, frequency, source, format, url
    c("nao", "North Atlantic Oscillation", "atmosphere", "monthly", "NOAA CPC", "psl", psl("nao.data")),
    c("nao_jones", "North Atlantic Oscillation (Jones, Gibraltar-Iceland)", "atmosphere", "monthly", "CRU", "psl", psl("jonesnao.data")),
    c("ao", "Arctic Oscillation", "atmosphere", "monthly", "NOAA CPC", "psl", psl("ao.data")),
    c("aao", "Antarctic Oscillation (Southern Annular Mode)", "atmosphere", "monthly", "NOAA CPC", "psl", psl("aao.data")),
    c("pna", "Pacific North American pattern", "atmosphere", "monthly", "NOAA CPC", "psl", psl("pna.data")),
    c("ea", "East Atlantic / Western Russia pattern", "atmosphere", "monthly", "NOAA CPC", "psl", psl("ea.data")),
    c("wp", "West Pacific pattern", "atmosphere", "monthly", "NOAA CPC", "psl", psl("wp.data")),
    c("epo", "East Pacific / North Pacific Oscillation", "atmosphere", "monthly", "NOAA CPC", "psl", psl("epo.data")),
    c("np", "North Pacific pattern (SLP 30N-65N, 160E-140W)", "atmosphere", "monthly", "NCAR", "psl", psl("np.data")),
    c("qbo", "Quasi-Biennial Oscillation (30 hPa zonal wind)", "atmosphere", "monthly", "NOAA PSL", "psl", psl("qbo.data")),
    c("soi", "Southern Oscillation Index", "enso", "monthly", "NOAA CPC", "psl", psl("soi.data")),
    c("nino12", "Nino 1+2 SST anomaly (0-10S, 90W-80W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina1.anom.data")),
    c("nino3", "Nino 3 SST anomaly (5N-5S, 150W-90W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina3.anom.data")),
    c("nino34", "Nino 3.4 SST anomaly (5N-5S, 170W-120W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina34.anom.data")),
    c("nino4", "Nino 4 SST anomaly (5N-5S, 160E-150W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina4.anom.data")),
    c("oni", "Oceanic Nino Index (3-month running mean of Nino 3.4)", "enso", "monthly", "NOAA CPC", "psl", psl("oni.data")),
    c("mei", "Multivariate ENSO Index v2 (bimonthly)", "enso", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/enso/mei/data/meiv2.data"),
    c("best", "Bivariate ENSO Timeseries", "enso", "monthly", "NOAA PSL", "psl", psl("censo.data")),
    c("tni", "Trans-Nino Index", "enso", "monthly", "NOAA PSL", "psl", psl("tni.data")),
    c("pdo", "Pacific Decadal Oscillation (ERSST v5)", "pacific", "monthly", "NOAA NCEI", "ncei", "https://www.ncei.noaa.gov/pub/data/cmb/ersst/v5/index/ersst.v5.pdo.dat"),
    c("tpi", "Tripole Index for the Interdecadal Pacific Oscillation", "pacific", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/data/timeseries/IPOTPI/ipotpi.hadisst2.data"),
    c("amo", "Atlantic Multidecadal Oscillation, unsmoothed", "atlantic", "monthly", "NOAA PSL", "psl", psl("amon.us.data")),
    c("amo_smooth", "Atlantic Multidecadal Oscillation, smoothed", "atlantic", "monthly", "NOAA PSL", "psl", psl("amon.sm.data")),
    c("amo_long", "Atlantic Multidecadal Oscillation, unsmoothed, long version", "atlantic", "monthly", "NOAA PSL", "psl", psl("amon.us.long.data")),
    c("amm", "Atlantic Meridional Mode", "atlantic", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/data/timeseries/monthly/AMM/ammsst.data"),
    c("tna", "Tropical Northern Atlantic SST index", "atlantic", "monthly", "NOAA PSL", "psl", psl("tna.data")),
    c("tsa", "Tropical Southern Atlantic SST index", "atlantic", "monthly", "NOAA PSL", "psl", psl("tsa.data")),
    c("whwp", "Western Hemisphere Warm Pool", "atlantic", "monthly", "NOAA PSL", "psl", psl("whwp.data")),
    c("dmi", "Indian Ocean Dipole Mode Index (HadISST)", "indian", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/gcos_wgsp/Timeseries/Data/dmi.had.long.data"),
    c("solar", "Solar flux 10.7 cm", "global", "monthly", "NRC Canada", "psl", psl("solar.data")),
    c("gmsst", "Global mean land/ocean temperature anomaly", "global", "monthly", "NASA GISS", "psl", psl("gmsst.data")),
    c("ao_daily", "Arctic Oscillation, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.ao.cdas.z1000.19500101_current.csv")),
    c("nao_daily", "North Atlantic Oscillation, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.nao.cdas.z500.19500101_current.csv")),
    c("pna_daily", "Pacific North American pattern, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.pna.cdas.z500.19500101_current.csv")),
    c("aao_daily", "Antarctic Oscillation, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.aao.cdas.z700.19790101_current.csv"))
  )
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(df) <- c("id", "name", "group", "frequency", "source", "format", "url")
  df
}
