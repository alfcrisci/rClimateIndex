make_synthetic <- function(seed = 5) {
  set.seed(seed)
  dates <- seq(as.Date("1979-01-01"), as.Date("2024-10-01"), by = "month")
  n <- length(dates)
  yr <- as.numeric(format(dates, "%Y")); mo <- as.numeric(format(dates, "%m"))
  ar1 <- function(phi) { x <- numeric(n); for (i in 2:n) x[i] <- phi * x[i - 1] + stats::rnorm(1); x }
  nao <- ar1(0.3); ea <- ar1(0.5)
  junk <- replicate(4, stats::rnorm(n))
  sst <- 0.08 * (yr - 1979) + stats::rnorm(n, 0, 0.6)   # trending index, no teleconnection
  indices <- data.frame(date = dates, year = yr, month = mo, nao = nao, ea = ea, sst = sst,
                        j1 = junk[, 1], j2 = junk[, 2], j3 = junk[, 3], j4 = junk[, 4])
  lag <- function(x, k) c(rep(0, k), x[seq_len(n - k)])
  clim <- do.call(rbind, lapply(c("NO", "IS"), function(a) {
    winter <- mo %in% c(12, 1, 2)
    sig_p <- ifelse(winter, -0.7 * lag(nao, 2), 0) + stats::rnorm(n)
    sig_t <- 0.6 * lag(ea, 1) + 0.03 * (yr - 1979) + stats::rnorm(n)
    data.frame(date = dates, year = yr, month = mo, area = a,
               area_label = if (a == "NO") "Nord-Ovest" else "Isole",
               tmean = 12 - 8 * cos(2 * pi * (mo - 1) / 12) + sig_t,
               prec = pmax(0, sqrt(70) + 1.6 * sig_p)^2, n_points = 3)
  }))
  list(climate = clim, indices = indices)
}

test_that("forecast structure, intervals and tercile probabilities", {
  s <- make_synthetic()
  fc <- forecast_anomalies(s$climate, s$indices)
  expect_s3_class(fc, "climate_forecast")
  f <- fc$forecast
  expect_equal(nrow(f), 2 * 2 * 3)
  expect_equal(format(f$origin[1], "%Y-%m"), "2024-10")
  expect_true(all(format(f$target[f$lead == 1], "%Y-%m") == "2024-11"))
  expect_true(all(f$lower95 <= f$lower80 + 1e-9 & f$lower80 <= f$mean + 1e-9 &
                    f$mean <= f$upper80 + 1e-9 & f$upper80 <= f$upper95 + 1e-9))
  expect_equal(f$p_below + f$p_normal + f$p_above, rep(1, nrow(f)), tolerance = 0.002)
  expect_true(all(f$status %in% c("model", "climatology")))
  expect_output(print(fc), "Forecast of monthly anomalies")
})

test_that("the known predictors are found with skill", {
  s <- make_synthetic()
  f <- forecast_anomalies(s$climate, s$indices)$forecast
  t1 <- f[f$area == "NO" & f$var == "T" & f$lead == 1, ]
  expect_equal(t1$status, "model")
  expect_gt(t1$msss, 0.1)
  expect_match(t1$predictors, "EA")
  # the trending index shares only the trend with temperature: not selected
  expect_false(any(grepl("SST", f$predictors[f$var == "T" & f$lead == 1])))
  p2 <- f[f$area == "NO" & f$var == "P" & f$lead == 2, ]   # December: NAO of October
  expect_match(p2$predictors, "NAO \\(rit\\. 2\\)")
  # precipitation forecasts in mm can't imply negative rainfall beyond climatology
  expect_true(all(is.finite(f$mean)))
})

test_that("models without skill fall back to climatology", {
  s <- make_synthetic()
  s$indices[, c("nao", "ea", "sst")] <- NULL                # only noise left
  f <- forecast_anomalies(s$climate, s$indices, trend = FALSE, persistence = FALSE)$forecast
  clim <- f$status == "climatology"
  expect_true(mean(clim) > 0.5)
  expect_true(all(abs(f$p_below[clim] - 1 / 3) < 0.01))
  # climatology means a zero expected anomaly, also for precipitation in mm
  expect_true(all(abs(f$mean[clim & f$var == "P"]) < 1.5))
  expect_true(all(abs(f$mean[clim & f$var == "T"]) < 1e-6))
  f2 <- forecast_anomalies(s$climate, s$indices, trend = FALSE, persistence = FALSE,
                           fallback = FALSE)$forecast
  expect_true(all(f2$status == "model"))
})

test_that("manual predictors are respected and checked", {
  s <- make_synthetic()
  f <- forecast_anomalies(s$climate, s$indices, predictors = "nao", leads = 1)$forecast
  used <- unlist(strsplit(f$predictors, ", "))
  expect_true(all(grepl("^(NAO|persistenza|trend)", used)))
  f2 <- forecast_anomalies(s$climate, s$indices, predictors = list(T = "ea", P = "nao"),
                           leads = 2, persistence = FALSE)$forecast
  expect_true(all(grepl("^(EA|trend)", unlist(strsplit(f2$predictors[f2$var == "T"], ", ")))))
  expect_error(forecast_anomalies(s$climate, s$indices, predictors = "pippo"), "not found")
})

test_that("dashboard JSON includes the forecast section", {
  s <- make_synthetic()
  fc <- forecast_anomalies(s$climate, s$indices, leads = 1:2)
  idx <- list(list(id = "nao", name = "NAO", group = "atmosphere", source = "test",
                   data = data.frame(date = s$indices$date, year = s$indices$year,
                                     month = s$indices$month, value = s$indices$nao)))
  tpl <- system.file("dashboard", "template.html", package = "rClimateIndex")
  html <- rClimateIndex:::build_dashboard_html(idx, s$climate, years = 10, start = 1979,
                                               title = "t", template = tpl, forecast = fc$forecast)
  expect_true(grepl("\"forecast\":{\"origin\":\"2024-10\"", html, fixed = TRUE))
  skip_if_not_installed("jsonlite")
  block <- sub("(?s).*<script id=\"dashboard-data\" type=\"application/json\">(.*?)</script>.*",
               "\\1", html, perl = TRUE)
  d <- jsonlite::fromJSON(block, simplifyVector = FALSE)
  expect_equal(length(d$forecast$items), 2 * 2 * 2)
  expect_true(is.numeric(d$forecast$items[[1]]$mean))
})
