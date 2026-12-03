#' Points used for the Italian macro-areas
#'
#' The five ISTAT macro-areas (Nord-Ovest, Nord-Est, Centro, Sud, Isole),
#' each represented by the mean of a few points (regional capitals and large
#' towns in lowland or coastal positions). Pass a modified table to
#' \code{\link{get_italy_climate}} to use other points or areas.
#'
#' @return A data.frame with \code{area} (code), \code{area_label},
#'   \code{point}, \code{lat} and \code{lon}.
#' @examples
#' italy_areas()
#' @export
italy_areas <- function() {
  pts <- list(
    c("NO", "Nord-Ovest", "Torino", 45.07, 7.69),
    c("NO", "Nord-Ovest", "Milano", 45.46, 9.19),
    c("NO", "Nord-Ovest", "Genova", 44.41, 8.93),
    c("NE", "Nord-Est", "Verona", 45.44, 10.99),
    c("NE", "Nord-Est", "Bologna", 44.49, 11.34),
    c("NE", "Nord-Est", "Udine", 46.06, 13.24),
    c("CE", "Centro", "Firenze", 43.77, 11.25),
    c("CE", "Centro", "Perugia", 43.11, 12.39),
    c("CE", "Centro", "Ancona", 43.62, 13.52),
    c("CE", "Centro", "Roma", 41.90, 12.50),
    c("SU", "Sud", "Pescara", 42.46, 14.21),
    c("SU", "Sud", "Napoli", 40.85, 14.27),
    c("SU", "Sud", "Bari", 41.12, 16.87),
    c("SU", "Sud", "Catanzaro", 38.91, 16.59),
    c("IS", "Isole", "Palermo", 38.12, 13.36),
    c("IS", "Isole", "Catania", 37.50, 15.09),
    c("IS", "Isole", "Cagliari", 39.22, 9.12),
    c("IS", "Isole", "Sassari", 40.73, 8.56)
  )
  df <- as.data.frame(do.call(rbind, pts), stringsAsFactors = FALSE)
  names(df) <- c("area", "area_label", "point", "lat", "lon")
  df$lat <- as.numeric(df$lat)
  df$lon <- as.numeric(df$lon)
  df
}

#' Monthly temperature and precipitation of Italian macro-areas (ERA5)
#'
#' Downloads daily mean 2 m temperature and precipitation from the ERA5
#' reanalysis through the Open-Meteo archive API
#' (\url{https://open-meteo.com/en/docs/historical-weather-api}), one request
#' per point, and aggregates them to monthly values per area: mean
#' temperature and total precipitation, averaged over the points of the area.
#'
#' Data are cached in the package cache (see \code{\link{index_cache}}) and
#' downloaded again when older than \code{max_age} days. Open-Meteo data are
#' licensed CC BY 4.0; the free API is for non-commercial use.
#'
#' @param areas data.frame Points and areas, as from \code{\link{italy_areas}}.
#' @param start numeric First year. Default 1979.
#' @param end Date Last day requested. Default: 7 days ago (ERA5 is published
#'   with a delay of about 5 days). Only complete months are returned.
#' @param model character Open-Meteo model. Default \code{"era5"} (0.25
#'   degrees, from 1940); \code{"era5_land"} (0.1 degrees, from 1950) is an
#'   alternative.
#' @param cache logical Use the local cache. Default \code{TRUE}.
#' @param max_age numeric Maximum age of cached files in days. Default 30.
#' @param pause numeric Seconds to wait between requests. Default 30: the
#'   free Open-Meteo API weights long requests as many calls (a daily series
#'   since 1979 with two variables counts as a few hundred), with a limit of
#'   600 calls per minute, 5000 per hour and 10000 per day, so about two
#'   points per minute can be downloaded. Cached points are not requested again.
#' @param quiet logical Suppress progress messages. Default \code{FALSE}.
#' @return A long data.frame with \code{date}, \code{year}, \code{month},
#'   \code{area}, \code{area_label}, \code{tmean} (degrees C) and \code{prec}
#'   (mm/month).
#' @examples
#' \donttest{
#' clima <- get_italy_climate(start = 1991)
#' head(clima)
#' }
#' @export
get_italy_climate <- function(areas = italy_areas(), start = 1979, end = NULL,
                              model = "era5", cache = TRUE, max_age = 30,
                              pause = 30, quiet = FALSE) {
  if (is.null(end)) end <- Sys.Date() - 7
  end <- as.Date(end)
  need <- c("area", "point", "lat", "lon")
  if (!all(need %in% names(areas))) stop("`areas` needs columns: ", paste(need, collapse = ", "), call. = FALSE)
  if (!"area_label" %in% names(areas)) areas$area_label <- areas$area

  monthly <- list()
  for (k in seq_len(nrow(areas))) {
    p <- areas[k, ]
    if (!quiet) message(sprintf("[%d/%d] %s (%s)", k, nrow(areas), p$point, p$area_label))
    if (k == 1 && !quiet) message("  (first download: about 30 s per point; data are then cached for ", max_age, " days)")
    daily <- openmeteo_daily(p$lat, p$lon, start, end, model, cache, max_age, pause, quiet)
    m <- daily_to_monthly_climate(daily)
    m$area <- p$area
    m$area_label <- p$area_label
    m$point <- p$point
    monthly[[k]] <- m
  }
  allp <- do.call(rbind, monthly)

  # area mean over points
  key <- paste(allp$area, allp$year, allp$month)
  out <- do.call(rbind, lapply(split(seq_len(nrow(allp)), key), function(i) {
    data.frame(year = allp$year[i[1]], month = allp$month[i[1]],
               area = allp$area[i[1]], area_label = allp$area_label[i[1]],
               tmean = round(mean(allp$tmean[i], na.rm = TRUE), 2),
               prec = round(mean(allp$prec[i], na.rm = TRUE), 1),
               n_points = sum(!is.na(allp$tmean[i])))
  }))
  out$tmean[is.nan(out$tmean)] <- NA
  out$prec[is.nan(out$prec)] <- NA
  out$date <- as.Date(sprintf("%04d-%02d-01", out$year, out$month))

  # keep complete months only
  out <- out[out$date <= last_complete_month(end), ]
  out <- out[order(out$area, out$date),
             c("date", "year", "month", "area", "area_label", "tmean", "prec", "n_points")]
  rownames(out) <- NULL
  attr(out, "source") <- paste0("ERA5 (", model, ") via Open-Meteo, CC BY 4.0")
  attr(out, "areas") <- areas
  out
}

openmeteo_daily <- function(lat, lon, start, end, model, cache, max_age, pause, quiet) {
  url <- paste0("https://archive-api.open-meteo.com/v1/archive",
                "?latitude=", lat, "&longitude=", lon,
                "&start_date=", start, "-01-01&end_date=", format(end, "%Y-%m-%d"),
                "&daily=temperature_2m_mean,precipitation_sum",
                "&models=", model, "&timezone=Europe%2FRome&format=csv")
  dir <- cache_dir()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dir, sprintf("openmeteo_%s_%.2f_%.2f_%d.csv", model, lat, lon, start))
  fresh <- cache && file.exists(dest) &&
    difftime(Sys.time(), file.info(dest)$mtime, units = "days") < max_age
  if (!fresh) {
    ok <- FALSE
    for (attempt in 1:3) {
      tmp <- tempfile(fileext = ".csv")
      ok <- tryCatch({
        utils::download.file(url, tmp, mode = "wb", quiet = TRUE,
                             headers = c("User-Agent" = user_agent()))
        file.exists(tmp) && file.info(tmp)$size > 0
      }, error = function(e) FALSE, warning = function(w) FALSE)
      if (ok) { file.copy(tmp, dest, overwrite = TRUE); unlink(tmp); break }
      unlink(tmp)
      if (attempt < 3) {
        if (!quiet) message("  request refused or failed (probably the Open-Meteo rate limit): waiting 65 s and retrying ...")
        Sys.sleep(65)
      }
    }
    if (!ok) {
      if (file.exists(dest)) {
        warning("Open-Meteo download failed, using the cached copy for ", lat, ", ", lon, call. = FALSE)
      } else {
        stop("Open-Meteo download failed: ", url, call. = FALSE)
      }
    }
    Sys.sleep(pause)
  }
  parse_openmeteo_csv(readLines(dest, warn = FALSE))
}

parse_openmeteo_csv <- function(lines) {
  lines <- sub("\r$", "", lines)
  h <- grep("^time,", lines)
  if (length(h) == 0) stop("Unexpected Open-Meteo CSV: no 'time' header.", call. = FALSE)
  df <- utils::read.csv(text = lines[h[1]:length(lines)], stringsAsFactors = FALSE,
                        check.names = FALSE)
  if (ncol(df) < 3) stop("Unexpected Open-Meteo CSV: fewer than 3 columns.", call. = FALSE)
  out <- data.frame(date = as.Date(substr(df[[1]], 1, 10)),
                    tmean = suppressWarnings(as.numeric(df[[2]])),
                    prec = suppressWarnings(as.numeric(df[[3]])))
  out[!is.na(out$date), ]
}

daily_to_monthly_climate <- function(d) {
  d$year <- as.integer(format(d$date, "%Y"))
  d$month <- as.integer(format(d$date, "%m"))
  key <- d$year * 100L + d$month
  ks <- sort(unique(key))
  res <- lapply(ks, function(k) {
    i <- which(key == k)
    y <- k %/% 100L; m <- k %% 100L
    ndays <- days_in_month(y, m)
    t_ok <- sum(!is.na(d$tmean[i])) >= ndays - 3
    p_ok <- sum(!is.na(d$prec[i])) == ndays
    data.frame(year = y, month = m,
               tmean = if (t_ok) mean(d$tmean[i], na.rm = TRUE) else NA_real_,
               prec = if (p_ok) sum(d$prec[i]) else NA_real_)
  })
  do.call(rbind, res)
}

first_of_month <- function(y, m) as.Date(sprintf("%04d-%02d-01", y, m))

days_in_month <- function(y, m) {
  f <- first_of_month(y, m)
  as.integer(seq(f, by = "month", length.out = 2)[2] - f)
}

# First day of the last month fully covered by data ending on `end`.
last_complete_month <- function(end) {
  f <- as.Date(format(end, "%Y-%m-01"))
  nxt <- seq(f, by = "month", length.out = 2)[2]
  if (end >= nxt - 1) f else seq(f, by = "-1 month", length.out = 2)[2]
}
