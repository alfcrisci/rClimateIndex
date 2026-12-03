#' rClimateIndex: Retrieve Global Climate Indices for Teleconnection Analysis
#'
#' Downloads the main teleconnection and climate indices published by NOAA
#' and prepares them for analysis.
#'
#' Typical workflow:
#' \enumerate{
#'   \item \code{\link{list_indices}}: see what is available;
#'   \item \code{\link{get_index}} or \code{\link{get_indices}}: download;
#'   \item \code{\link{seasonal_index}}, \code{\link{index_anomaly}},
#'     \code{\link{monthly_from_daily}}: prepare;
#'   \item \code{\link{teleconnection_cor}}: lagged correlations with a local
#'     series;
#'   \item \code{\link{plot_index}}: plot.
#' }
#'
#' Please cite the original data providers (NOAA PSL, CPC, NCEI and the
#' references given on each index page) when using the indices.
#'
#' @keywords internal
"_PACKAGE"
