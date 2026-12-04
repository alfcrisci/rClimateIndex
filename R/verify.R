#' Archive and verify forecasts
#'
#' \code{archive_forecast()} saves a forecast (statistical and, if given, the
#' dynamical estimate of the first month) as a CSV file named after its
#' origin month; a new issue with the same origin replaces the old one.
#' \code{verify_forecasts()} reads the archive and compares every forecast
#' whose target month is now in \code{climate} with the observed anomaly.
#'
#' Scores, by method, variable and lead time:
#' \itemize{
#'   \item \code{hit}: share of forecasts whose most probable tercile was the
#'     observed one (1/3 by chance);
#'   \item \code{rpss}: ranked probability skill score of the tercile
#'     probabilities against climatology (1/3, 1/3, 1/3); above 0 is better
#'     than climatology;
#'   \item \code{cover80}: share of observations inside the 80\% interval
#'     (about 0.8 for well calibrated intervals);
#'   \item \code{mae}, \code{mae_clim}: mean absolute error of the central
#'     value and of climatology (zero anomaly).
#' }
#' Scores on few cases are very uncertain: wait for at least a few dozen
#' verified forecasts before drawing conclusions.
#'
#' @param fc An object returned by \code{\link{forecast_anomalies}}.
#' @param dynamic data.frame Optional output of \code{\link{dynamic_month1}}.
#' @param dir character Archive folder. Default \code{forecast_archive_dir()}.
#' @param climate data.frame From \code{\link{get_italy_climate}}, recent
#'   enough to contain the target months (use a small \code{max_age}).
#' @return \code{archive_forecast()}: the path of the CSV file, invisibly.
#'   \code{verify_forecasts()}: a list with \code{details} (one row per
#'   verified forecast) and \code{summary}. \code{forecast_archive_dir()}: the
#'   default folder, \code{tools::R_user_dir("rClimateIndex", "data")/forecasts}
#'   unless \code{options(rClimateIndex.archive = "path")} is set.
#' @examples
#' \donttest{
#' clima <- get_italy_climate(start = 1979)
#' fc <- forecast_anomalies(clima, get_indices(c("nao", "ea", "eawr"), start = 1979))
#' archive_forecast(fc, dynamic_month1(fc))
#' # months later, with updated data:
#' clima <- get_italy_climate(start = 1979, max_age = 1)
#' verify_forecasts(clima)$summary
#' }
#' @name forecast_verification
NULL

#' @rdname forecast_verification
#' @export
forecast_archive_dir <- function() {
  getOption("rClimateIndex.archive",
            file.path(tools::R_user_dir("rClimateIndex", "data"), "forecasts"))
}

#' @rdname forecast_verification
#' @export
archive_forecast <- function(fc, dynamic = NULL, dir = forecast_archive_dir()) {
  if (!inherits(fc, "climate_forecast")) stop("`fc` must come from forecast_anomalies().", call. = FALSE)
  f <- fc$forecast
  need <- c("clim_mean", "t_low", "t_high")
  if (!all(need %in% names(f))) stop("Recompute the forecast with this version of the package.", call. = FALSE)
  cols <- c("area", "area_label", "var", "lead", "origin", "target", "mean", "lower80", "upper80",
            "p_below", "p_normal", "p_above", "clim_mean", "t_low", "t_high")
  st <- f[, cols]
  st$method <- "statistico"
  st$status <- f$status
  out <- st
  if (!is.null(dynamic) && nrow(dynamic)) {
    ref <- f[f$lead == 1, c("area", "var", "origin", "clim_mean", "t_low", "t_high")]
    dy <- merge(dynamic[, c("area", "area_label", "var", "target", "mean", "lower80", "upper80",
                            "p_below", "p_normal", "p_above")], ref, by = c("area", "var"))
    dy$lead <- 1L
    dy$method <- "ECMWF (Open-Meteo)"
    dy$status <- "model"
    out <- rbind(out, dy[, c(cols, "method", "status")])
  }
  out$issued <- format(Sys.Date())
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, paste0("forecast_", format(as.Date(f$origin[1]), "%Y-%m"), ".csv"))
  utils::write.csv(out, path, row.names = FALSE)
  invisible(path)
}

#' @rdname forecast_verification
#' @export
verify_forecasts <- function(climate, dir = forecast_archive_dir()) {
  check_climate_df(climate)
  files <- list.files(dir, pattern = "^forecast_[0-9]{4}-[0-9]{2}\\.csv$", full.names = TRUE)
  empty <- list(details = data.frame(), summary = data.frame())
  if (!length(files)) return(empty)
  a <- do.call(rbind, lapply(files, function(f) utils::read.csv(f, stringsAsFactors = FALSE)))
  a$target <- as.Date(a$target)
  key_c <- paste(climate$area, format(as.Date(climate$date), "%Y-%m"))
  obs_t <- stats::setNames(climate$tmean, key_c)
  obs_p <- stats::setNames(climate$prec, key_c)
  k <- paste(a$area, format(a$target, "%Y-%m"))
  a$obs <- ifelse(a$var == "T", obs_t[k], obs_p[k])
  a <- a[!is.na(a$obs), ]
  if (!nrow(a)) return(empty)
  a$obs_anom <- round(a$obs - a$clim_mean, 2)
  a$cat_obs <- ifelse(a$obs_anom < a$t_low, 1L, ifelse(a$obs_anom > a$t_high, 3L, 2L))
  P <- as.matrix(a[, c("p_below", "p_normal", "p_above")])
  a$cat_fc <- max.col(P, ties.method = "first")
  O <- t(vapply(a$cat_obs, function(c) as.numeric(seq_len(3) == c), numeric(3)))
  cum <- function(m) t(apply(m, 1, cumsum))
  a$rps <- rowSums((cum(P) - cum(O))^2)
  a$rps_clim <- rowSums((matrix(c(1, 2, 3) / 3, nrow(O), 3, byrow = TRUE) - cum(O))^2)
  a$hit <- a$cat_fc == a$cat_obs
  a$in80 <- a$obs_anom >= a$lower80 & a$obs_anom <= a$upper80
  a$abs_err <- abs(a$mean - a$obs_anom)
  key <- paste(a$method, a$var, a$lead, sep = "|")
  summ <- do.call(rbind, lapply(split(seq_len(nrow(a)), key), function(i) {
    data.frame(method = a$method[i[1]], var = a$var[i[1]], lead = a$lead[i[1]], n = length(i),
               hit = round(mean(a$hit[i]), 2),
               rpss = round(1 - sum(a$rps[i]) / sum(a$rps_clim[i]), 2),
               cover80 = round(mean(a$in80[i]), 2),
               mae = round(mean(a$abs_err[i]), 2),
               mae_clim = round(mean(abs(a$obs_anom[i])), 2))
  }))
  summ <- summ[order(summ$method, summ$var, summ$lead), ]
  rownames(summ) <- NULL
  det <- a[order(a$target, a$area, a$var, a$method),
           c("origin", "target", "area", "area_label", "var", "lead", "method", "mean",
             "lower80", "upper80", "p_below", "p_normal", "p_above", "obs_anom", "cat_fc",
             "cat_obs", "hit", "in80")]
  rownames(det) <- NULL
  list(details = det, summary = summ)
}
