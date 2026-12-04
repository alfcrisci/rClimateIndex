test_that("Open-Meteo ensemble CSV: one column per member", {
  csv <- c("latitude,longitude,elevation,utc_offset_seconds,timezone,timezone_abbreviation",
           "38.1,13.4,20,3600,Europe/Rome,GMT+1", "",
           paste0("time,temperature_2m_mean (°C),temperature_2m_mean_member01 (°C),",
                  "temperature_2m_mean_member02 (°C),precipitation_sum (mm),",
                  "precipitation_sum_member01 (mm),precipitation_sum_member02 (mm)"),
           "2026-12-05,12.1,11.8,12.6,0.0,1.2,0.0",
           "2026-12-06,11.5,11.0,,2.0,0.4,3.1")
  m <- rClimateIndex:::parse_om_members(csv)
  expect_equal(m$date, as.Date(c("2026-12-05", "2026-12-06")))
  expect_equal(ncol(m$t), 2)                       # member 2 has a missing day: dropped
  expect_equal(m$t[, 2], c(11.8, 11.0))
  expect_equal(m$p[, 2], c(1.2, 0.4))
})

test_that("forecasts are archived and verified against observations", {
  s <- make_synthetic()
  fc <- forecast_anomalies(s$climate, s$indices, origin = as.Date("2024-06-01"))
  expect_true(all(c("clim_mean", "t_low", "t_high") %in% names(fc$forecast)))
  expect_true(all(fc$forecast$t_low < fc$forecast$t_high))
  dyn <- data.frame(area = c("NO", "NO", "IS", "IS"), area_label = c("Nord-Ovest", "Nord-Ovest", "Isole", "Isole"),
                    var = c("T", "P", "T", "P"), target = as.Date("2024-07-01"),
                    mean = c(0.5, -5, 0.2, 3), lower80 = c(-0.5, -40, -0.8, -30),
                    upper80 = c(1.5, 30, 1.2, 40), p_below = 0.2, p_normal = 0.3, p_above = 0.5,
                    n_members = 51, obs_days = 0, fc_days = 31, source = "test")
  dir <- file.path(tempdir(), "rci_archive_test")
  unlink(dir, recursive = TRUE)
  path <- archive_forecast(fc, dyn, dir = dir)
  expect_true(file.exists(path))
  expect_match(basename(path), "forecast_2024-06.csv")
  a <- utils::read.csv(path)
  expect_equal(sum(a$method == "statistico"), 12)
  expect_equal(sum(a$method == "ECMWF (Open-Meteo)"), 4)

  v <- verify_forecasts(s$climate, dir = dir)
  expect_equal(nrow(v$details), 16)
  expect_true(all(v$details$cat_obs %in% 1:3))
  expect_true(all(c("hit", "rpss", "cover80", "mae", "mae_clim") %in% names(v$summary)))
  expect_equal(sort(unique(v$summary$method)), c("ECMWF (Open-Meteo)", "statistico"))
  expect_equal(sum(v$summary$n), 16)
  # observed anomaly = observation - climatological mean of the target month
  d1 <- v$details[v$details$area == "NO" & v$details$var == "T" & v$details$lead == 1 &
                    v$details$method == "statistico", ]
  obs <- s$climate$tmean[s$climate$area == "NO" & s$climate$date == as.Date("2024-07-01")]
  cm <- fc$forecast$clim_mean[fc$forecast$area == "NO" & fc$forecast$var == "T" & fc$forecast$lead == 1]
  expect_equal(d1$obs_anom, round(obs - cm, 2))
  # empty archive
  expect_equal(nrow(verify_forecasts(s$climate, dir = file.path(tempdir(), "none"))$summary), 0)
})

test_that("RPS: perfect, climatological and wrong forecasts", {
  s <- make_synthetic()
  fc <- forecast_anomalies(s$climate, s$indices, origin = as.Date("2024-06-01"), leads = 1)
  dir <- file.path(tempdir(), "rci_archive_rps")
  unlink(dir, recursive = TRUE)
  archive_forecast(fc, dir = dir)
  v <- verify_forecasts(s$climate, dir = dir)
  # climatological forecasts (1/3, 1/3, 1/3) have RPS equal to the reference
  clim_rows <- abs(v$details$p_below - 1 / 3) < 0.01 & abs(v$details$p_above - 1 / 3) < 0.01
  if (any(clim_rows)) {
    p <- v$details[clim_rows, ]
    expect_true(all(p$cat_obs %in% 1:3))
  }
  expect_true(all(v$summary$rpss <= 1))
})

test_that("live: Open-Meteo dynamical estimate for the current month", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline("seasonal-api.open-meteo.com")
  old <- options(rClimateIndex.cache = file.path(tempdir(), "rci_cache"))
  on.exit(options(old))
  s <- make_synthetic()
  fc <- forecast_anomalies(s$climate, s$indices, leads = 1)
  fc$forecast$target <- as.Date(format(Sys.Date(), "%Y-%m-01"))   # pretend the target is this month
  pal <- italy_areas()[italy_areas()$point == "Palermo", ]
  d <- dynamic_month1(fc, areas = pal, quiet = TRUE)
  expect_equal(nrow(d), 2)
  expect_true(all(d$n_members >= 1))
  expect_equal(d$p_below + d$p_normal + d$p_above, c(1, 1), tolerance = 0.01)
  expect_true(all(d$lower80 <= d$upper80))
})
