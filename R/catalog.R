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
#'   \code{"mediterranean"}, \code{"indian"}, \code{"tropical"},
#'   \code{"cosmic"}, \code{"global"}.
#' @return A data.frame with columns \code{id}, \code{name}, \code{group},
#'   \code{frequency}, \code{source}, \code{format}, \code{url},
#'   \code{field} (column used in multi-index tables) and \code{missing}
#'   (missing value code, when fixed).
#' @examples
#' list_indices()
#' list_indices(group = "enso")
#' list_indices(group = "mediterranean")
#' list_indices(frequency = "daily")
#' @export
list_indices <- function(frequency = NULL, group = NULL) {
  cat_df <- index_catalog()
  if (!is.null(frequency)) cat_df <- cat_df[cat_df$frequency %in% frequency, ]
  if (!is.null(group)) cat_df <- cat_df[cat_df$group %in% group, ]
  rownames(cat_df) <- NULL
  cat_df
}

ix <- function(id, name, group, frequency, source, format, url,
               field = NA_character_, missing = NA_real_) {
  data.frame(id = id, name = name, group = group, frequency = frequency,
             source = source, format = format, url = url, field = field,
             missing = missing, stringsAsFactors = FALSE)
}

cpc_tele <- "https://ftp.cpc.ncep.noaa.gov/wd52dg/data/indices/tele_index.nh"
cru <- function(file) paste0("https://crudata.uea.ac.uk/cru/data/moi/", file)

index_catalog <- function() {
  rbind(
    ix("nao", "North Atlantic Oscillation", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "NAO"),
    ix("nao_jones", "North Atlantic Oscillation (Jones, Gibraltar-Iceland)", "atmosphere", "monthly", "CRU", "psl", psl("jonesnao.data")),
    ix("ao", "Arctic Oscillation", "atmosphere", "monthly", "NOAA CPC", "psl", psl("ao.data")),
    ix("aao", "Antarctic Oscillation (Southern Annular Mode)", "atmosphere", "monthly", "NOAA CPC", "psl", psl("aao.data")),
    ix("pna", "Pacific North American pattern", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "PNA"),
    ix("ea", "East Atlantic pattern", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "EA"),
    ix("eawr", "East Atlantic / Western Russia pattern", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "EA/WR"),
    ix("scand", "Scandinavia pattern", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "SCA"),
    ix("poleur", "Polar / Eurasia pattern", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "POL"),
    ix("tnh", "Tropical / Northern Hemisphere pattern (defined only in some months)", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "TNH"),
    ix("wp", "West Pacific pattern", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "WP"),
    ix("epo", "East Pacific / North Pacific Oscillation", "atmosphere", "monthly", "NOAA CPC", "cpc_tele", cpc_tele, field = "EP/NP"),
    ix("np", "North Pacific pattern (SLP 30N-65N, 160E-140W)", "atmosphere", "monthly", "NCAR", "psl", psl("np.data")),
    ix("qbo", "Quasi-Biennial Oscillation, zonal wind at 30 hPa (radiosondes, Singapore; m/s)", "atmosphere", "monthly", "FU Berlin / KIT", "kit_qbo", "https://www.atmohub.kit.edu/data/qbo.dat", field = "30"),
    ix("qbo50", "Quasi-Biennial Oscillation, zonal wind at 50 hPa (radiosondes, Singapore; m/s)", "atmosphere", "monthly", "FU Berlin / KIT", "kit_qbo", "https://www.atmohub.kit.edu/data/qbo.dat", field = "50"),
    ix("soi", "Southern Oscillation Index (standardized Tahiti - Darwin)", "enso", "monthly", "NOAA CPC", "cpc_soi", "https://www.cpc.ncep.noaa.gov/data/indices/soi", missing = -999.9),
    ix("nino12", "Nino 1+2 SST anomaly (0-10S, 90W-80W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina1.anom.data")),
    ix("nino3", "Nino 3 SST anomaly (5N-5S, 150W-90W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina3.anom.data")),
    ix("nino34", "Nino 3.4 SST anomaly (5N-5S, 170W-120W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina34.anom.data")),
    ix("nino4", "Nino 4 SST anomaly (5N-5S, 160E-150W)", "enso", "monthly", "NOAA CPC", "psl", psl("nina4.anom.data")),
    ix("oni", "Oceanic Nino Index (3-month running mean of Nino 3.4)", "enso", "monthly", "NOAA CPC", "psl", psl("oni.data")),
    ix("mei", "Multivariate ENSO Index v2 (bimonthly)", "enso", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/enso/mei/data/meiv2.data"),
    ix("best", "Bivariate ENSO Timeseries", "enso", "monthly", "NOAA PSL", "psl", psl("censo.data")),
    ix("tni", "Trans-Nino Index", "enso", "monthly", "NOAA PSL", "psl", psl("tni.data")),
    ix("pdo", "Pacific Decadal Oscillation (ERSST v5)", "pacific", "monthly", "NOAA NCEI", "table12", "https://www.ncei.noaa.gov/pub/data/cmb/ersst/v5/index/ersst.v5.pdo.dat", missing = 99.99),
    ix("tpi", "Tripole Index for the Interdecadal Pacific Oscillation", "pacific", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/data/timeseries/IPOTPI/ipotpi.hadisst2.data"),
    ix("amo", "Atlantic Multidecadal Oscillation, North Atlantic 0-60N SST anomaly (ERSST v5)", "atlantic", "monthly", "NOAA NCEI", "ym", "https://www.ncei.noaa.gov/pub/data/cmb/ersst/v5/index/ersst.v5.amo.dat", missing = -99.99),
    ix("amo_kaplan", "AMO, detrended, unsmoothed (Kaplan SST; not updated after Jan 2023)", "atlantic", "monthly", "NOAA PSL", "psl", psl("amon.us.data")),
    ix("amo_smooth", "AMO, detrended, smoothed (Kaplan SST; not updated after Jan 2023)", "atlantic", "monthly", "NOAA PSL", "psl", psl("amon.sm.data")),
    ix("amo_long", "AMO, detrended, long version (Kaplan SST; not updated after Jan 2023)", "atlantic", "monthly", "NOAA PSL", "psl", psl("amon.us.long.data")),
    ix("amm", "Atlantic Meridional Mode", "atlantic", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/data/timeseries/monthly/AMM/ammsst.data"),
    ix("tna", "Tropical Northern Atlantic SST index", "atlantic", "monthly", "NOAA PSL", "psl", psl("tna.data")),
    ix("tsa", "Tropical Southern Atlantic SST index", "atlantic", "monthly", "NOAA PSL", "psl", psl("tsa.data")),
    ix("whwp", "Western Hemisphere Warm Pool", "atlantic", "monthly", "NOAA PSL", "psl", psl("whwp.data")),
    ix("moi1_daily", "Mediterranean Oscillation Index, Algiers - Cairo, daily", "mediterranean", "daily", "CRU", "ymd", cru("moi1.output.dat"), missing = -99.99),
    ix("saoi_daily", "Saharan Oscillation Index, Azores - Niamey, daily", "mediterranean", "daily", "CRU", "ymd", cru("SaOI/SaOI_daily_1950_2023.txt"), missing = -99.99),
    ix("ncp", "North Sea - Caspian Pattern (1948-2005)", "mediterranean", "monthly", "CRU", "ym", "https://crudata.uea.ac.uk/cru/data/ncp/ncp.dat", missing = -99.99),
    ix("dmi", "Indian Ocean Dipole Mode Index, west - east pole SST anomaly (ERSST v5)", "indian", "monthly", "NOAA NCEI", "ym", "https://www.ncei.noaa.gov/pub/data/cmb/ersst/v5/index/ersst.v5.iod.dat", field = "5", missing = -99.99),
    ix("dmi_hadisst", "Indian Ocean Dipole Mode Index (HadISST, PSL; updated with delay)", "indian", "monthly", "NOAA PSL", "psl", "https://psl.noaa.gov/gcos_wgsp/Timeseries/Data/dmi.had.long.data"),
    ix("mjo_daily", "Madden-Julian Oscillation RMM index, daily (value = amplitude)", "tropical", "daily", "Australian Bureau of Meteorology", "bom_rmm", "https://www.bom.gov.au/clim_data/IDCKGEM000/rmm.74toRealtime.txt"),
    ix("cosmic_oulu_daily", "Cosmic rays, Oulu neutron monitor (counts/s, daily)", "cosmic", "daily", "NMDB / Univ. Oulu", "nmdb", "https://www.nmdb.eu/nest/draw_graph.php", field = "OULU"),
    ix("cosmic_rome_daily", "Cosmic rays, Rome neutron monitor (counts/s, daily)", "cosmic", "daily", "NMDB / Univ. Roma Tre", "nmdb", "https://www.nmdb.eu/nest/draw_graph.php", field = "ROME"),
    ix("solar", "Solar flux 10.7 cm", "global", "monthly", "NRC Canada", "psl", psl("solar.data")),
    ix("gmsst", "Global mean land/ocean temperature anomaly", "global", "monthly", "NASA GISS", "psl", psl("gmsst.data")),
    ix("ao_daily", "Arctic Oscillation, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.ao.cdas.z1000.19500101_current.csv")),
    ix("nao_daily", "North Atlantic Oscillation, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.nao.cdas.z500.19500101_current.csv")),
    ix("pna_daily", "Pacific North American pattern, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.pna.cdas.z500.19500101_current.csv")),
    ix("aao_daily", "Antarctic Oscillation, daily", "atmosphere", "daily", "NOAA CPC", "cpc_daily", cpc_daily("norm.daily.aao.cdas.z700.19790101_current.csv"))
  )
}
