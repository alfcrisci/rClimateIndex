value_columns <- function(x) {
  setdiff(names(x)[vapply(x, is.numeric, logical(1))], c("year", "month", "day", "n", "t", "season_year", "phase"))
}

check_index_df <- function(x) {
  if (!is.data.frame(x) || !all(c("date", "year", "month") %in% names(x))) {
    stop("`x` must be a data.frame from get_index() or get_indices().", call. = FALSE)
  }
  if (length(value_columns(x)) == 0) stop("`x` has no numeric value columns.", call. = FALSE)
  invisible(TRUE)
}

#' Seasonal values of climate indices
#'
#' Aggregates monthly index values over a season. Seasons crossing the end of
#' the year (e.g. DJF) are labelled with the year of their last month, so
#' DJF 2010 is December 2009 - February 2010.
#'
#' @param x data.frame From \code{\link{get_index}} or \code{\link{get_indices}}.
#' @param season Either a season code made of month initials
#'   (\code{"DJF"}, \code{"MAM"}, \code{"JJA"}, \code{"SON"}, \code{"NDJFM"},
#'   \code{"JFM"}, ...) or a vector of month numbers in order, e.g.
#'   \code{c(12, 1, 2)}.
#' @param fun function Aggregation function accepting \code{na.rm}. Default
#'   \code{mean}.
#' @param complete logical If \code{TRUE} (default) a season with missing
#'   months gives \code{NA}.
#' @return A data.frame with \code{year} and one column per index.
#' @examples
#' x <- data.frame(date = seq(as.Date("2000-01-01"), by = "month", length.out = 36))
#' x$year <- as.numeric(format(x$date, "%Y"))
#' x$month <- as.numeric(format(x$date, "%m"))
#' x$value <- seq_len(36)
#' seasonal_index(x, "DJF")
#' @export
seasonal_index <- function(x, season = "DJF", fun = mean, complete = TRUE) {
  check_index_df(x)
  months <- season_months(season)
  wrap <- which(diff(months) < 0)
  shift <- if (length(wrap)) months[seq_len(wrap[1])] else integer(0)

  sx <- x[x$month %in% months, , drop = FALSE]
  sx$season_year <- sx$year + ifelse(sx$month %in% shift, 1, 0)
  cols <- value_columns(x)
  yrs <- sort(unique(sx$season_year))
  out <- data.frame(year = yrs)
  for (cl in cols) {
    out[[cl]] <- vapply(yrs, function(y) {
      v <- sx[[cl]][sx$season_year == y]
      if (complete && (length(v) < length(months) || anyNA(v))) return(NA_real_)
      fun(v, na.rm = TRUE)
    }, numeric(1))
  }
  attr(out, "season") <- months
  out
}

season_months <- function(season) {
  if (is.numeric(season)) {
    if (any(!season %in% 1:12)) stop("Months must be between 1 and 12.", call. = FALSE)
    return(as.integer(season))
  }
  s <- toupper(season)
  ini <- "JFMAMJJASOND"
  pos <- regexpr(s, paste0(ini, ini), fixed = TRUE)
  if (pos < 0 || nchar(s) > 12) {
    stop("Unknown season '", season, "'. Use month initials such as 'DJF' or a vector of months.",
         call. = FALSE)
  }
  as.integer(((pos - 1 + seq_len(nchar(s)) - 1) %% 12) + 1)
}

#' Monthly anomalies of climate indices
#'
#' Removes the monthly climatology of a reference period and, optionally,
#' divides by its standard deviation.
#'
#' @param x data.frame From \code{\link{get_index}} or \code{\link{get_indices}}.
#' @param ref numeric First and last year of the reference period. Default
#'   \code{c(1991, 2020)}.
#' @param standardize logical Divide by the monthly standard deviation.
#'   Default \code{FALSE}.
#' @return \code{x} with anomalies in place of the values.
#' @examples
#' x <- data.frame(date = seq(as.Date("1991-01-01"), by = "month", length.out = 360))
#' x$year <- as.numeric(format(x$date, "%Y"))
#' x$month <- as.numeric(format(x$date, "%m"))
#' x$value <- x$month + rnorm(360)
#' head(index_anomaly(x))
#' @export
index_anomaly <- function(x, ref = c(1991, 2020), standardize = FALSE) {
  check_index_df(x)
  inref <- x$year >= ref[1] & x$year <= ref[2]
  if (!any(inref)) stop("No data in the reference period.", call. = FALSE)
  for (cl in value_columns(x)) {
    mu <- tapply(x[[cl]][inref], x$month[inref], mean, na.rm = TRUE)
    x[[cl]] <- x[[cl]] - mu[as.character(x$month)]
    if (standardize) {
      sdv <- tapply(x[[cl]][inref], x$month[inref], stats::sd, na.rm = TRUE)
      x[[cl]] <- x[[cl]] / sdv[as.character(x$month)]
    }
    x[[cl]] <- as.numeric(x[[cl]])
  }
  attr(x, "reference") <- ref
  x
}

#' Monthly means of a daily index
#'
#' @param x data.frame Daily index from \code{\link{get_index}}.
#' @param fun function Aggregation function accepting \code{na.rm}. Default
#'   \code{mean}.
#' @param min_days integer Minimum number of valid days. Default 20.
#' @return A monthly data.frame with \code{date}, \code{year}, \code{month},
#'   \code{value} and \code{n} (valid days).
#' @examples
#' d <- data.frame(date = seq(as.Date("2020-01-01"), as.Date("2020-03-31"), by = "day"))
#' d$year <- 2020; d$month <- as.numeric(format(d$date, "%m"))
#' d$day <- as.numeric(format(d$date, "%d")); d$value <- d$month
#' monthly_from_daily(d)
#' @export
monthly_from_daily <- function(x, fun = mean, min_days = 20) {
  if (!all(c("year", "month", "value") %in% names(x))) {
    stop("`x` must be a daily index from get_index().", call. = FALSE)
  }
  key <- x$year * 100 + x$month
  ks <- sort(unique(key))
  val <- vapply(ks, function(k) {
    v <- x$value[key == k]
    if (sum(!is.na(v)) < min_days) NA_real_ else fun(v, na.rm = TRUE)
  }, numeric(1))
  n <- vapply(ks, function(k) sum(!is.na(x$value[key == k])), integer(1))
  out <- data.frame(year = ks %/% 100, month = ks %% 100)
  out$date <- as.Date(sprintf("%04d-%02d-01", out$year, out$month))
  out$value <- val
  out$n <- n
  out[, c("date", "year", "month", "value", "n")]
}

#' Lagged correlations between a local series and climate indices
#'
#' Correlates a monthly (or seasonal) local series, e.g. temperature or
#' precipitation of a station, with one or more indices, with the index
#' leading the local series by \code{lags} months.
#'
#' @param y data.frame Local monthly series with \code{date} (or \code{year}
#'   and \code{month}) and \code{value}.
#' @param indices data.frame From \code{\link{get_index}} or
#'   \code{\link{get_indices}}.
#' @param lags integer Lags in months (index leading). Default \code{0:6}.
#' @param months integer Optional months of \code{y} to keep (e.g. only
#'   winter months).
#' @param method character Correlation method passed to
#'   \code{\link[stats]{cor.test}}. Default \code{"pearson"}.
#' @param anomalies logical Remove the monthly climatology from both series
#'   before correlating, to avoid spurious correlation from the seasonal
#'   cycle. Default \code{TRUE}.
#' @return A data.frame with \code{index}, \code{lag}, \code{r}, \code{p_value}
#'   and \code{n}.
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("1981-01-01"), by = "month", length.out = 480)
#' idx <- data.frame(date = dates, year = as.numeric(format(dates, "%Y")),
#'                   month = as.numeric(format(dates, "%m")), nao = rnorm(480))
#' y <- data.frame(date = dates, value = 0.6 * c(0, idx$nao[-480]) + rnorm(480))
#' teleconnection_cor(y, idx, lags = 0:3)
#' @export
teleconnection_cor <- function(y, indices, lags = 0:6, months = NULL,
                               method = c("pearson", "spearman", "kendall"),
                               anomalies = TRUE) {
  method <- match.arg(method)
  check_index_df(indices)
  if (!"value" %in% names(y)) stop("`y` must have a `value` column.", call. = FALSE)
  if (!all(c("year", "month") %in% names(y))) {
    if (!"date" %in% names(y)) stop("`y` needs `date` or `year` and `month`.", call. = FALSE)
    y$year <- as.numeric(format(as.Date(y$date), "%Y"))
    y$month <- as.numeric(format(as.Date(y$date), "%m"))
  }
  if (anomalies) {
    y$value <- y$value - stats::ave(y$value, y$month,
                                    FUN = function(v) mean(v, na.rm = TRUE))
  }
  y$t <- y$year * 12 + y$month - 1
  if (!is.null(months)) y <- y[y$month %in% months, , drop = FALSE]

  indices$t <- indices$year * 12 + indices$month - 1
  res <- list()
  for (cl in value_columns(indices)) {
    iv <- indices[[cl]]
    if (anomalies) {
      iv <- iv - stats::ave(iv, indices$month, FUN = function(v) mean(v, na.rm = TRUE))
    }
    lookup <- stats::setNames(iv, indices$t)
    for (L in lags) {
      xi <- unname(lookup[as.character(y$t - L)])
      ok <- !is.na(xi) & !is.na(y$value)
      if (sum(ok) < 4) {
        res[[length(res) + 1]] <- data.frame(index = cl, lag = L, r = NA_real_,
                                             p_value = NA_real_, n = sum(ok))
        next
      }
      ct <- suppressWarnings(stats::cor.test(xi[ok], y$value[ok], method = method))
      res[[length(res) + 1]] <- data.frame(index = cl, lag = L,
                                           r = round(unname(ct$estimate), 3),
                                           p_value = signif(ct$p.value, 3),
                                           n = sum(ok))
    }
  }
  out <- do.call(rbind, res)
  rownames(out) <- NULL
  out
}

#' Plot a climate index
#'
#' Bar plot of an index with positive values in red and negative in blue,
#' plus an optional running mean.
#'
#' @param x data.frame From \code{\link{get_index}} (one index).
#' @param running integer Width of the centred running mean in time steps;
#'   0 for none. Default 12.
#' @param main character Title. Default is the index name.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#' @return \code{x}, invisibly.
#' @examples
#' x <- data.frame(date = seq(as.Date("2000-01-01"), by = "month", length.out = 120))
#' x$year <- as.numeric(format(x$date, "%Y"))
#' x$month <- as.numeric(format(x$date, "%m"))
#' x$value <- sin(seq_len(120) / 10) + rnorm(120, 0, 0.3)
#' plot_index(x)
#' @export
plot_index <- function(x, running = 12, main = NULL, ...) {
  check_index_df(x)
  v <- x[[value_columns(x)[1]]]
  if (is.null(main)) main <- if (!is.null(attr(x, "name"))) attr(x, "name") else value_columns(x)[1]
  graphics::plot(x$date, v, type = "n", xlab = "", ylab = "Index", main = main, ...)
  cols <- ifelse(!is.na(v) & v >= 0, "#C0392B", "#2471A3")
  graphics::segments(x$date, 0, x$date, v, col = cols, lwd = 1)
  graphics::abline(h = 0, col = "grey40")
  if (running > 1) {
    rm <- stats::filter(v, rep(1 / running, running), sides = 2)
    graphics::lines(x$date, rm, lwd = 2)
  }
  invisible(x)
}
