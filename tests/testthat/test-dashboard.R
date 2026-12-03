test_that("italy_areas has the five ISTAT macro-areas", {
  a <- italy_areas()
  expect_equal(unique(a$area), c("NO", "NE", "CE", "SU", "IS"))
  expect_true(all(a$lat > 36 & a$lat < 47 & a$lon > 6 & a$lon < 19))
})

test_that("Open-Meteo CSV is parsed and aggregated to complete months", {
  csv <- c("latitude,longitude,elevation,utc_offset_seconds,timezone,timezone_abbreviation",
           "43.75,11.25,50.0,3600,Europe/Rome,GMT+1",
           "",
           "time,temperature_2m_mean (°C),precipitation_sum (mm)",
           paste0(format(seq(as.Date("2020-02-01"), as.Date("2020-03-10"), by = "day")),
                  ",", 5, ",", 1))
  d <- rClimateIndex:::parse_openmeteo_csv(csv)
  expect_equal(nrow(d), 39)
  expect_equal(names(d), c("date", "tmean", "prec"))
  m <- rClimateIndex:::daily_to_monthly_climate(d)
  expect_equal(m$prec[m$month == 2], 29)          # leap February, complete
  expect_true(is.na(m$prec[m$month == 3]))        # only 10 days of March
  expect_true(is.na(m$tmean[m$month == 3]))
  expect_equal(m$tmean[m$month == 2], 5)
  expect_error(rClimateIndex:::parse_openmeteo_csv(c("a,b", "1,2")), "time")
})

test_that("last complete month", {
  lcm <- rClimateIndex:::last_complete_month
  expect_equal(lcm(as.Date("2026-11-30")), as.Date("2026-11-01"))
  expect_equal(lcm(as.Date("2026-11-26")), as.Date("2026-10-01"))
  expect_equal(lcm(as.Date("2024-03-01")), as.Date("2024-02-01"))
  expect_equal(rClimateIndex:::days_in_month(2024, 2), 29L)
})

test_that("JSON helpers escape strings and missing values", {
  expect_equal(rClimateIndex:::json_str('a"b</c'), "\"a\\\"b<\\/c\"")
  expect_equal(rClimateIndex:::json_num(c(1.23456, NA, -2)), "[1.235,null,-2]")
})

test_that("dashboard HTML is built from data without downloading", {
  dates <- seq(as.Date("2015-01-01"), as.Date("2024-12-01"), by = "month")
  mk <- function(v) data.frame(date = dates, year = as.numeric(format(dates, "%Y")),
                               month = as.numeric(format(dates, "%m")), value = v)
  set.seed(1)
  idx <- list(list(id = "nao", name = "North Atlantic Oscillation", group = "atmosphere",
                   source = "NOAA CPC", data = mk(stats::rnorm(120))),
              list(id = "soi", name = "Southern </script> Oscillation", group = "enso",
                   source = "NOAA CPC", data = mk(c(stats::rnorm(119), NA))))
  clim <- do.call(rbind, lapply(c("NO", "IS"), function(a) {
    data.frame(date = dates, year = as.numeric(format(dates, "%Y")),
               month = as.numeric(format(dates, "%m")), area = a,
               area_label = if (a == "NO") "Nord-Ovest" else "Isole",
               tmean = stats::rnorm(120, 12), prec = stats::rgamma(120, 2, 0.03), n_points = 3)
  }))
  tpl <- system.file("dashboard", "template.html", package = "rClimateIndex")
  html <- rClimateIndex:::build_dashboard_html(idx, clim, years = 5, start = 2015,
                                               title = "Test <dashboard>", template = tpl)
  expect_false(grepl("__DASHBOARD_", html, fixed = TRUE))
  expect_true(grepl("\"id\":\"nao\"", html, fixed = TRUE))
  expect_true(grepl("<title>Test &lt;dashboard&gt;</title>", html, fixed = TRUE))
  # the data block must not be closed early by a "</script>" inside a label
  data_block <- sub("(?s).*<script id=\"dashboard-data\" type=\"application/json\">(.*?)</script>.*",
                    "\\1", html, perl = TRUE)
  expect_false(grepl("</script>", data_block, fixed = TRUE))
  skip_if_not_installed("jsonlite")
  d <- jsonlite::fromJSON(data_block, simplifyVector = FALSE)
  expect_equal(length(d$months), 120)
  expect_equal(length(d$indices), 2)
  expect_equal(length(d$climate), 4)               # T and P for two areas
  expect_null(d$indices[[2]]$values[[120]])        # NA -> null
  expect_equal(vapply(d$groups, `[[`, "", "id"), c("atmosphere", "enso"))
})

test_that("live: Open-Meteo ERA5 for one point", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline("archive-api.open-meteo.com")
  old <- options(rClimateIndex.cache = file.path(tempdir(), "rci_cache"))
  on.exit(options(old))
  a <- italy_areas()[7, ]                           # Firenze
  x <- get_italy_climate(areas = a, start = 2020, end = as.Date("2021-12-31"), quiet = TRUE)
  expect_equal(nrow(x), 24)
  expect_true(all(x$tmean > -10 & x$tmean < 35))
  expect_true(all(x$prec >= 0 & x$prec < 800))
})

test_that("a wrong climate argument gives a clear error", {
  expect_error(rClimateIndex:::check_climate_df(function() 1), "get_italy_climate")
  expect_error(rClimateIndex:::check_climate_df(data.frame(a = 1)), "get_italy_climate")
})
