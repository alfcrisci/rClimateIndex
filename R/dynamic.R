#' Dynamical estimate of the first forecast month from Open-Meteo
#'
#' Builds, for each area, an estimate of the monthly temperature and
#' precipitation of the first target month of a
#' \code{\link{forecast_anomalies}} forecast, to compare it with the
#' statistical forecast:
#' \itemize{
#'   \item days of the target month before today come from the Open-Meteo
#'     forecast API analysis (\code{past_days}, up to 92 days back);
#'   \item the remaining days come from the 51 members of the ECMWF ensemble
#'     (EC46, then SEAS5) of the Open-Meteo seasonal API.
#' }
#' Each member gives a monthly value (mean temperature, total precipitation),
#' averaged over the points of the area; the distribution of the members gives
#' the expected anomaly, the 10-90\% range and the tercile probabilities,
#' computed with the same climatology and tercile limits as the statistical
#' forecast (columns \code{clim_mean}, \code{t_low}, \code{t_high}).
#'
#' Model values are not bias-corrected against ERA5: differences of a few
#' tenths of a degree between the model and the ERA5 climatology of a point
#' are possible, so small anomalies should be read with care.
#'
#' @param fc An object returned by \code{\link{forecast_anomalies}}.
#' @param areas data.frame Points and areas, as from \code{\link{italy_areas}}.
#' @param today Date Reference day. Default \code{Sys.Date()}.
#' @param cache logical Use the local cache. Default \code{TRUE}.
#' @param max_age numeric Maximum age of cached files in days. Default 0.5.
#' @param pause numeric Seconds between requests. Default 2.
#' @param quiet logical Suppress progress messages. Default \code{FALSE}.
#' @return A data.frame with one row per area and variable: \code{area},
#'   \code{area_label}, \code{var}, \code{target}, \code{mean},
#'   \code{lower80}, \code{upper80} (10th and 90th percentiles of the members,
#'   as anomalies), \code{p_below}, \code{p_normal}, \code{p_above},
#'   \code{n_members}, \code{obs_days}, \code{fc_days}, \code{source}.
#' @examples
#' \donttest{
#' clima <- get_italy_climate(start = 1979)
#' fc <- forecast_anomalies(clima, get_indices(c("nao", "ea", "eawr"), start = 1979))
#' dynamic_month1(fc)
#' }
#' @export
dynamic_month1 <- function(fc, areas = italy_areas(), today = Sys.Date(), cache = TRUE,
                           max_age = 0.5, pause = 2, quiet = FALSE) {
  if (!inherits(fc, "climate_forecast")) stop("`fc` must come from forecast_anomalies().", call. = FALSE)
  f1 <- fc$forecast[fc$forecast$lead == 1, ]
  if (!all(c("clim_mean", "t_low", "t_high") %in% names(f1))) {
    stop("The forecast lacks the climatology columns: recompute it with this version of the package.",
         call. = FALSE)
  }
  today <- as.Date(today)
  first <- as.Date(f1$target[1])
  last <- seq(first, by = "month", length.out = 2)[2] - 1
  ndays <- as.integer(last - first) + 1L
  past_n <- as.integer(min(today, last + 1) - first)        # days of the month before today
  fut_n <- max(0L, as.integer(last - max(first, today)) + 1L)
  if (past_n > 92) stop("The first target month is more than 92 days in the past.", call. = FALSE)
  if (as.integer(last - today) > 210) stop("The first target month is beyond the seasonal horizon.", call. = FALSE)
  areas <- areas[areas$area %in% f1$area, ]
  if (!nrow(areas)) stop("No point of `areas` matches the forecast areas.", call. = FALSE)

  per_point <- list()
  for (k in seq_len(nrow(areas))) {
    p <- areas[k, ]
    if (!quiet) message(sprintf("[%d/%d] %s (%s)", k, nrow(areas), p$point, p$area))
    obs <- NULL; fut <- NULL
    if (past_n > 0) {
      url <- paste0("https://api.open-meteo.com/v1/forecast?latitude=", p$lat, "&longitude=", p$lon,
                    "&daily=temperature_2m_mean,precipitation_sum&past_days=", as.integer(today - first),
                    "&forecast_days=1&timezone=Europe%2FRome&format=csv")
      d <- parse_openmeteo_csv(readLines(om_fetch(url, sprintf("om_fc_%.2f_%.2f_%s.csv", p$lat, p$lon, today),
                                                  cache, max_age, quiet, pause), warn = FALSE))
      obs <- d[d$date >= first & d$date < min(today, last + 1), ]
    }
    if (fut_n > 0) {
      url <- paste0("https://seasonal-api.open-meteo.com/v1/seasonal?latitude=", p$lat, "&longitude=", p$lon,
                    "&daily=temperature_2m_mean,precipitation_sum&forecast_days=",
                    as.integer(last - today) + 1L, "&timezone=Europe%2FRome&format=csv")
      fut <- parse_om_members(readLines(om_fetch(url, sprintf("om_seas_%.2f_%.2f_%s.csv", p$lat, p$lon, today),
                                                 cache, max_age, quiet, pause), warn = FALSE))
      keep <- fut$date >= max(first, today) & fut$date <= last
      fut$date <- fut$date[keep]; fut$t <- fut$t[keep, , drop = FALSE]; fut$p <- fut$p[keep, , drop = FALSE]
    }
    n_obs <- if (is.null(obs)) 0L else nrow(obs)
    n_fut <- if (is.null(fut)) 0L else length(fut$date)
    if (n_obs + n_fut < ndays) {
      warning(sprintf("%s: only %d of %d days available for %s", p$point, n_obs + n_fut, ndays,
                      format(first, "%Y-%m")), call. = FALSE)
    }
    nm <- if (is.null(fut)) 1L else ncol(fut$t)
    tm <- vapply(seq_len(nm), function(j) {
      v <- c(if (n_obs) obs$tmean, if (n_fut) fut$t[, j]); if (length(v) < ndays) NA_real_ else mean(v)
    }, numeric(1))
    pm <- vapply(seq_len(nm), function(j) {
      v <- c(if (n_obs) obs$prec, if (n_fut) fut$p[, j]); if (length(v) < ndays) NA_real_ else sum(v)
    }, numeric(1))
    per_point[[k]] <- list(area = p$area, t = tm, p = pm, n_obs = n_obs, n_fut = n_fut)
  }

  rows <- list()
  for (a in unique(areas$area)) {
    pts <- Filter(function(x) x$area == a, per_point)
    nm <- min(vapply(pts, function(x) length(x$t), integer(1)))
    for (v in c("T", "P")) {
      m <- matrix(vapply(pts, function(x) (if (v == "T") x$t else x$p)[seq_len(nm)], numeric(nm)),
                  nrow = nm)                                  # members x points
      vals <- rowMeans(m, na.rm = TRUE)                       # area mean, member by member
      ref <- f1[f1$area == a & f1$var == v, ]
      an <- vals - ref$clim_mean
      ok <- is.finite(an)
      rows[[length(rows) + 1]] <- data.frame(
        area = a, area_label = ref$area_label, var = v, target = first,
        mean = round(mean(an[ok]), 2),
        lower80 = round(unname(stats::quantile(an[ok], 0.1, names = FALSE)), 2),
        upper80 = round(unname(stats::quantile(an[ok], 0.9, names = FALSE)), 2),
        p_below = round(mean(an[ok] < ref$t_low), 3),
        p_normal = round(mean(an[ok] >= ref$t_low & an[ok] <= ref$t_high), 3),
        p_above = round(mean(an[ok] > ref$t_high), 3),
        n_members = sum(ok), obs_days = pts[[1]]$n_obs, fc_days = pts[[1]]$n_fut,
        source = "ECMWF (EC46/SEAS5) via Open-Meteo", stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Download an Open-Meteo URL to the cache (with retries on rate limits).
om_fetch <- function(url, name, cache = TRUE, max_age = 0.5, quiet = TRUE, pause = 2) {
  dir <- cache_dir()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dir, name)
  if (cache && file.exists(dest) &&
      difftime(Sys.time(), file.info(dest)$mtime, units = "days") < max_age) return(dest)
  for (attempt in 1:3) {
    tmp <- tempfile(fileext = ".csv")
    ok <- tryCatch({
      utils::download.file(url, tmp, mode = "wb", quiet = TRUE,
                           headers = c("User-Agent" = user_agent()))
      file.exists(tmp) && file.info(tmp)$size > 0
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) { file.copy(tmp, dest, overwrite = TRUE); unlink(tmp); Sys.sleep(pause); return(dest) }
    unlink(tmp)
    if (attempt < 3) {
      if (!quiet) message("  request refused or failed (probably the Open-Meteo rate limit): waiting 65 s ...")
      Sys.sleep(65)
    }
  }
  if (file.exists(dest)) {
    warning("Open-Meteo download failed, using the cached copy: ", name, call. = FALSE)
    return(dest)
  }
  stop("Open-Meteo download failed: ", url, call. = FALSE)
}

# Daily ensemble CSV: one column per member for each variable.
parse_om_members <- function(lines) {
  lines <- sub("\r$", "", lines)
  h <- grep("^time,", lines)
  if (!length(h)) stop("Unexpected Open-Meteo seasonal CSV: no 'time' header.", call. = FALSE)
  df <- utils::read.csv(text = lines[h[1]:length(lines)], stringsAsFactors = FALSE, check.names = FALSE)
  tc <- grep("^temperature_2m_mean", names(df))
  pc <- grep("^precipitation_sum", names(df))
  if (!length(tc) || !length(pc)) stop("Seasonal CSV without temperature or precipitation columns.", call. = FALSE)
  num <- function(cols) {
    m <- as.matrix(df[, cols, drop = FALSE]); storage.mode(m) <- "double"; m
  }
  t <- num(tc); p <- num(pc)
  # keep members present in both variables and with complete values
  n <- min(ncol(t), ncol(p)); t <- t[, seq_len(n), drop = FALSE]; p <- p[, seq_len(n), drop = FALSE]
  good <- colSums(is.na(t)) == 0 & colSums(is.na(p)) == 0
  list(date = as.Date(substr(df[[1]], 1, 10)), t = t[, good, drop = FALSE], p = p[, good, drop = FALSE])
}
