#' Statistical forecasts of temperature and precipitation anomalies
#'
#' Builds, for every area, variable (temperature, precipitation) and lead
#' time (by default 1 to 3 months), a linear regression of the standardized
#' monthly anomaly on climate indices observed at the forecast origin, and
#' returns the forecast with its uncertainty.
#'
#' How the models are built:
#' \itemize{
#'   \item anomalies are standardized per calendar month over the training
#'     period; precipitation is square-root transformed first, to reduce its
#'     skewness, and back-transformed to mm at the end;
#'   \item candidate predictors are the indices at lags \code{lags} (months
#'     before the origin), the persistence of the target series and a linear
#'     trend;
#'   \item \code{predictors = "auto"} keeps, for each target, the \code{k}
#'     indices (each at its best lag) most correlated with the target, i.e.
#'     the strongest cells of the lagged correlation matrix (with
#'     \code{trend = TRUE} the correlation is computed net of the trend, so
#'     that indices sharing only the long-term warming with the target are
#'     not preferred); a character
#'     vector of index names fixes the predictors instead;
#'   \item only cases whose target month lies within \code{window} months of
#'     the forecast target month are used, so relationships are seasonal;
#'   \item skill and uncertainty come from leave-one-year-out
#'     cross-validation, repeating the predictor selection in every fold;
#'     the prediction intervals and tercile probabilities use the
#'     cross-validated error, assumed Gaussian in the transformed space;
#'   \item when a model does not beat climatology in cross-validation
#'     (MSSS <= 0) the forecast falls back to climatology (\code{status =
#'     "climatology"}), unless \code{fallback = FALSE}.
#' }
#'
#' @param climate data.frame From \code{\link{get_italy_climate}} (columns
#'   \code{date}, \code{area}, \code{area_label}, \code{tmean}, \code{prec}).
#' @param indices data.frame Wide monthly indices from
#'   \code{\link{get_indices}} (\code{date}, \code{year}, \code{month} and one
#'   column per index).
#' @param leads integer Lead times in months. Default \code{1:3}.
#' @param predictors \code{"auto"} (default), a character vector of index
#'   names, or a list with elements \code{T} and/or \code{P} giving the index
#'   names for temperature and precipitation.
#' @param k integer Number of indices kept in automatic mode. Default 2.
#' @param lags integer Lags of the predictors before the origin. Default
#'   \code{0:2}.
#' @param window integer Half width, in months, of the seasonal training
#'   window around the target month. Default 1.
#' @param persistence logical Use the anomaly of the target series at the
#'   origin as a candidate predictor. Default \code{TRUE}.
#' @param trend logical Always include a linear trend. Default \code{TRUE}.
#' @param train numeric First and last year of the training period (target
#'   years). Default: all available years.
#' @param origin Date Forecast origin (first day of a month). Default: the
#'   last month with climate data.
#' @param fallback logical Replace models without skill by climatology.
#'   Default \code{TRUE}.
#' @return An object of class \code{"climate_forecast"}: a list with
#'   \code{forecast} (one row per area, variable and lead: \code{mean},
#'   \code{lower80}, \code{upper80}, \code{lower95}, \code{upper95} as
#'   anomalies in degrees C or mm (\code{mean} is the expected anomaly; the
#'   intervals are quantiles, so for precipitation they are not symmetric), \code{p_below}, \code{p_normal},
#'   \code{p_above} tercile probabilities, \code{r_cv}, \code{msss},
#'   \code{n_train}, \code{predictors}, \code{status}, \code{clim_mean}
#'   (climatological mean of the target month in degrees C or mm) and
#'   \code{t_low}, \code{t_high} (tercile limits as anomalies)), \code{cv} (the
#'   cross-validated predictions) and \code{settings}.
#' @references Wilks D.S. (2011) Statistical Methods in the Atmospheric
#'   Sciences, 3rd ed., Academic Press (chapters 7 and 8).
#' @examples
#' \donttest{
#' clima <- get_italy_climate(start = 1979)
#' tele <- get_indices(c("nao", "ea", "eawr", "scand", "nino34", "amo"), start = 1979)
#' fc <- forecast_anomalies(clima, tele)
#' fc
#' }
#' @export
forecast_anomalies <- function(climate, indices, leads = 1:3, predictors = "auto",
                               k = 2, lags = 0:2, window = 1, persistence = TRUE,
                               trend = TRUE, train = NULL, origin = NULL,
                               fallback = TRUE) {
  check_climate_df(climate)
  check_index_df(indices)
  idx_names <- value_columns(indices)
  if (is.null(origin)) origin <- max(climate$date[!is.na(climate$tmean) | !is.na(climate$prec)])
  origin <- as.Date(format(as.Date(origin), "%Y-%m-01"))
  t0 <- tindex(origin)
  if (is.null(train)) train <- range(as.numeric(format(climate$date, "%Y")))

  # standardized index anomalies (per calendar month, over the training years)
  ind <- indices[order(indices$date), ]
  ind$t <- tindex(ind$date)
  iz <- lapply(idx_names, function(nm) standardize_monthly(ind[[nm]], ind$month, ind$year, train)$z)
  names(iz) <- idx_names
  iz_at <- function(nm, tt) unname(stats::setNames(iz[[nm]], ind$t)[as.character(tt)])

  areas <- unique(climate$area)
  rows <- list(); cvs <- list()
  for (a in areas) {
    ca <- climate[climate$area == a, ]
    ca <- ca[order(ca$date), ]
    for (v in c("T", "P")) {
      raw <- if (v == "T") ca$tmean else ca$prec
      g <- if (v == "T") identity else function(x) sqrt(pmax(x, 0))
      st <- standardize_monthly(g(raw), ca$month, ca$year, train)
      mean_raw <- tapply(raw[ca$year >= train[1] & ca$year <= train[2]],
                         ca$month[ca$year >= train[1] & ca$year <= train[2]], mean, na.rm = TRUE)
      tt <- tindex(ca$date)
      z_at <- function(x) unname(stats::setNames(st$z, tt)[as.character(x)])

      pred_names <- resolve_predictors(predictors, v, idx_names)
      for (h in leads) {
        target_t <- t0 + h
        target_m <- (target_t %% 12) + 1
        res <- fit_one_target(z_at, iz_at, pred_names, tt, h, lags, window, persistence,
                              trend, train, t0, target_m, k)
        cv <- res$cv
        if (nrow(cv)) cvs[[length(cvs) + 1]] <- data.frame(area = a, var = v, lead = h, cv)

        status <- res$status
        mu_z <- res$mean; sd_z <- res$sigma
        if (fallback && (status != "model" || !is.finite(res$msss) || res$msss <= 0)) {
          status <- "climatology"; mu_z <- 0; sd_z <- 1
        }
        to_units <- function(q) {
          x <- st$mu[target_m] + q * st$sd[target_m]
          raw_q <- if (v == "T") x else pmax(x, 0)^2
          raw_q - mean_raw[[as.character(target_m)]]
        }
        # central value: expected anomaly (for precipitation the mean of the
        # back-transformed distribution, E[X^2] = m^2 + s^2, not its median)
        expected <- function(mz, sz) {
          if (v == "T") return(mz * st$sd[target_m])
          m <- st$mu[target_m] + mz * st$sd[target_m]; s <- sz * st$sd[target_m]
          m^2 + s^2 - mean_raw[[as.character(target_m)]]
        }
        thr <- stats::qnorm(1 / 3)
        rows[[length(rows) + 1]] <- data.frame(
          area = a, area_label = ca$area_label[1], var = v,
          var_label = if (v == "T") "Temperatura" else "Precipitazione",
          units = if (v == "T") "\u00b0C" else "mm",
          lead = h, origin = origin, target = tdate(target_t),
          mean = round(expected(mu_z, sd_z), 2),
          lower80 = round(to_units(mu_z - 1.2816 * sd_z), 2),
          upper80 = round(to_units(mu_z + 1.2816 * sd_z), 2),
          lower95 = round(to_units(mu_z - 1.96 * sd_z), 2),
          upper95 = round(to_units(mu_z + 1.96 * sd_z), 2),
          p_below = round(stats::pnorm((thr - mu_z) / sd_z), 3),
          p_normal = round(stats::pnorm((-thr - mu_z) / sd_z) - stats::pnorm((thr - mu_z) / sd_z), 3),
          p_above = round(1 - stats::pnorm((-thr - mu_z) / sd_z), 3),
          mean_z = round(mu_z, 3), sigma_z = round(sd_z, 3),
          r_cv = round(res$r_cv, 3), msss = round(res$msss, 3), n_train = res$n,
          clim_mean = round(mean_raw[[as.character(target_m)]], 2),
          t_low = round(to_units(thr), 2), t_high = round(to_units(-thr), 2),
          predictors = res$label, status = status,
          stringsAsFactors = FALSE)
      }
    }
  }
  out <- list(forecast = do.call(rbind, rows),
              cv = if (length(cvs)) do.call(rbind, cvs) else NULL,
              settings = list(leads = leads, predictors = predictors, k = k, lags = lags,
                              window = window, persistence = persistence, trend = trend,
                              train = train, origin = origin, indices = idx_names))
  rownames(out$forecast) <- NULL
  class(out) <- "climate_forecast"
  out
}

#' @export
print.climate_forecast <- function(x, ...) {
  f <- x$forecast
  cat("Forecast of monthly anomalies from", format(x$settings$origin, "%Y-%m"),
      "| training", paste(x$settings$train, collapse = "-"), "\n")
  show <- data.frame(area = f$area_label, var = f$var, target = format(f$target, "%Y-%m"),
                     mean = f$mean, int80 = paste0("[", f$lower80, ", ", f$upper80, "]"),
                     terciles = paste0(round(100 * f$p_below), "/", round(100 * f$p_normal), "/",
                                       round(100 * f$p_above)),
                     r_cv = f$r_cv, msss = f$msss, status = f$status)
  print(show, row.names = FALSE)
  invisible(x)
}

# ---- internals --------------------------------------------------------------

tindex <- function(date) {
  date <- as.Date(date)
  as.integer(format(date, "%Y")) * 12L + as.integer(format(date, "%m")) - 1L
}
tdate <- function(t) as.Date(sprintf("%04d-%02d-01", t %/% 12L, t %% 12L + 1L))

standardize_monthly <- function(x, month, year, train) {
  inref <- year >= train[1] & year <= train[2]
  mu <- tapply(x[inref], factor(month[inref], levels = 1:12), mean, na.rm = TRUE)
  sdv <- tapply(x[inref], factor(month[inref], levels = 1:12), stats::sd, na.rm = TRUE)
  sdv[!is.finite(sdv) | sdv == 0] <- NA
  z <- (x - mu[month]) / sdv[month]
  list(z = as.numeric(z), mu = as.numeric(mu), sd = as.numeric(sdv))
}

resolve_predictors <- function(predictors, var, idx_names) {
  if (identical(predictors, "auto")) return(list(auto = TRUE, names = idx_names))
  p <- if (is.list(predictors)) predictors[[var]] else predictors
  if (is.null(p)) return(list(auto = TRUE, names = idx_names))
  miss <- setdiff(p, idx_names)
  if (length(miss)) stop("Predictors not found in `indices`: ", paste(miss, collapse = ", "), call. = FALSE)
  list(auto = FALSE, names = p)
}

circ_dist <- function(m1, m2) { d <- abs(m1 - m2) %% 12; pmin(d, 12 - d) }

fit_one_target <- function(z_at, iz_at, pred, tt, h, lags, window, persistence, trend,
                           train, t0, target_m, k) {
  empty <- list(status = "no-data", mean = 0, sigma = 1, r_cv = NA_real_, msss = NA_real_,
                n = 0L, label = "", cv = data.frame())
  # training origins s: target s + h in the seasonal window and in the training years
  s_all <- tt
  tgt <- s_all + h
  keep <- circ_dist((tgt %% 12) + 1, target_m) <= window &
    (tgt %/% 12) >= train[1] & (tgt %/% 12) <= train[2] & s_all + h <= t0
  s <- s_all[keep]
  if (length(s) < 20) return(empty)
  d <- data.frame(y = z_at(s + h), year = (s + h) %/% 12, tt = s + h)

  # candidate features available at the origin t0
  feat <- list(); groups <- list(); labels <- c()
  for (nm in pred$names) {
    cols <- c()
    for (L in lags) {
      if (is.na(iz_at(nm, t0 - L))) next
      cn <- paste0(nm, "__", L)
      d[[cn]] <- iz_at(nm, s - L)
      feat[[cn]] <- iz_at(nm, t0 - L)
      labels[cn] <- paste0(toupper(nm), " (rit. ", L + h, ")")
      cols <- c(cols, cn)
    }
    if (length(cols)) groups[[nm]] <- cols
  }
  if (persistence && !is.na(z_at(t0))) {
    d$persist <- z_at(s); feat$persist <- z_at(t0); groups$persist <- "persist"
    labels["persist"] <- "persistenza"
  }
  forced <- c()
  if (trend) {
    d$trend <- (s + h - t0) / 120; feat$trend <- h / 120; forced <- "trend"
    labels["trend"] <- "trend"
  }
  d <- d[!is.na(d$y), , drop = FALSE]
  if (nrow(d) < 20) return(empty)
  if (!length(groups) && !length(forced)) return(empty)

  kk <- if (pred$auto) k else length(groups)
  # |correlation| between a candidate and the target; with trend = TRUE it is
  # the partial correlation net of the trend, so that indices sharing only the
  # long-term trend with the target (e.g. warming SST indices) are not chosen
  score_of <- function(dd, cn) {
    ok <- !is.na(dd[[cn]]) & !is.na(dd$y)
    if (sum(ok) < 10) return(NA_real_)
    x <- dd[[cn]][ok]; yy <- dd$y[ok]
    if (trend) {
      tr <- dd$trend[ok]
      x <- stats::resid(stats::lm.fit(cbind(1, tr), x))
      yy <- stats::resid(stats::lm.fit(cbind(1, tr), yy))
    }
    if (stats::sd(x) == 0 || stats::sd(yy) == 0) return(NA_real_)
    abs(stats::cor(x, yy))
  }
  select <- function(dd) {
    best <- vapply(groups, function(cols) {
      r <- vapply(cols, function(cn) score_of(dd, cn), numeric(1))
      if (all(is.na(r))) return(NA_character_)
      cols[which.max(r)]
    }, character(1))
    score <- vapply(seq_along(best), function(i) {
      cn <- best[i]; if (is.na(cn)) return(NA_real_)
      score_of(dd, cn)
    }, numeric(1))
    best <- best[!is.na(best)]; score <- score[!is.na(score)]
    if (!length(best)) return(forced)
    c(best[order(-score)][seq_len(min(kk, length(best)))], forced)
  }
  fit_pred <- function(dd, newdata, vars) {
    if (!length(vars)) return(rep(mean(dd$y, na.rm = TRUE), nrow(newdata)))
    sub <- dd[stats::complete.cases(dd[, c("y", vars), drop = FALSE]), c("y", vars), drop = FALSE]
    if (nrow(sub) < length(vars) + 5) return(rep(mean(dd$y, na.rm = TRUE), nrow(newdata)))
    X <- cbind(1, as.matrix(sub[, vars, drop = FALSE]))
    beta <- qr.coef(qr(X), sub$y); beta[is.na(beta)] <- 0
    as.numeric(cbind(1, as.matrix(newdata[, vars, drop = FALSE])) %*% beta)
  }

  # leave-one-year-out cross-validation (selection repeated in every fold)
  yrs <- unique(d$year)
  cvp <- rep(NA_real_, nrow(d)); clim <- rep(NA_real_, nrow(d))
  for (yr in yrs) {
    te <- d$year == yr
    tr <- d[!te, , drop = FALSE]
    vars <- select(tr)
    cvp[te] <- fit_pred(tr, d[te, , drop = FALSE], vars)
    clim[te] <- mean(tr$y, na.rm = TRUE)
  }
  ok <- !is.na(cvp) & !is.na(d$y)
  err <- d$y[ok] - cvp[ok]
  msss <- 1 - sum(err^2) / sum((d$y[ok] - clim[ok])^2)
  r_cv <- if (sum(ok) > 5 && stats::sd(cvp[ok]) > 0) stats::cor(cvp[ok], d$y[ok]) else NA_real_

  # final model on all training cases
  vars <- select(d)
  nd <- as.data.frame(feat, check.names = FALSE)[, vars, drop = FALSE]
  mu <- fit_pred(d, nd, vars)
  list(status = "model", mean = mu, sigma = sqrt(mean(err^2)), r_cv = r_cv, msss = msss,
       n = sum(ok), label = paste(unname(labels[vars]), collapse = ", "),
       cv = data.frame(target = tdate(d$tt[ok]),
                       obs = d$y[ok], pred = cvp[ok]))
}
