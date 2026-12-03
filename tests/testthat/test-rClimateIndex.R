fixture <- function(f) test_path("fixtures", f)

monthly_df <- function(n = 120, start = "2000-01-01", value = seq_len(n)) {
  d <- data.frame(date = seq(as.Date(start), by = "month", length.out = n))
  d$year <- as.numeric(format(d$date, "%Y"))
  d$month <- as.numeric(format(d$date, "%m"))
  d$value <- value
  d
}

test_that("catalogue is consistent", {
  cat_df <- list_indices()
  expect_false(anyDuplicated(cat_df$id) > 0)
  expect_true(all(cat_df$format %in% c("psl", "table12", "cpc_tele", "ym", "ymd", "cpc_daily", "bom_rmm")))
  expect_true(all(grepl("^https://", cat_df$url)))
  expect_true(all(c("nao", "ao", "soi", "nino34", "oni", "pdo", "amo", "dmi",
                    "nao_daily") %in% cat_df$id))
  expect_true(all(list_indices(frequency = "daily")$frequency == "daily"))
})

test_that("PSL format is parsed, missing values removed and notes kept", {
  x <- read_index_file(fixture("sample_psl.data"), format = "psl")
  expect_equal(nrow(x), 26)                     # trailing missing months trimmed
  expect_equal(x$value[1:3], c(0.1, 0.2, 0.3))
  expect_equal(x$value[26], 1.6)
  expect_equal(x$date[26], as.Date("2002-02-01"))
  expect_equal(attr(x, "missing_code"), -99.9)
  expect_equal(attr(x, "notes"), c("Sample NAO index", "Source: test fixture"))
  expect_error(read_index_file(lines = c("abc", "def", "ghi"), format = "psl"),
               "first line")
})

test_that("NCEI and CPC daily formats are parsed", {
  p <- read_index_file(fixture("sample_ncei.dat"), format = "ncei")
  expect_equal(nrow(p), 17)
  expect_equal(p$value[13], -1.42)
  expect_false(anyNA(p$value))

  d <- read_index_file(fixture("sample_cpc_daily.csv"), format = "cpc_daily")
  expect_equal(nrow(d), 3)
  expect_equal(names(d), c("date", "year", "month", "day", "value"))
  expect_equal(d$value[3], -0.416)
})

test_that("season codes are converted to months", {
  expect_equal(rClimateIndex:::season_months("DJF"), c(12L, 1L, 2L))
  expect_equal(rClimateIndex:::season_months("ndjfm"), c(11L, 12L, 1L, 2L, 3L))
  expect_equal(rClimateIndex:::season_months("JJA"), 6:8)
  expect_equal(rClimateIndex:::season_months(c(12, 1)), c(12L, 1L))
  expect_error(rClimateIndex:::season_months("XYZ"), "Unknown season")
})

test_that("seasonal_index assigns DJF to the year of February", {
  x <- monthly_df(36)                         # 2000-2002, value = 1..36
  s <- seasonal_index(x, "DJF")
  expect_equal(s$value[s$year == 2000], NA_real_)       # no Dec 1999
  expect_equal(s$value[s$year == 2001], mean(c(12, 13, 14)))
  s2 <- seasonal_index(x, "DJF", complete = FALSE)
  expect_equal(s2$value[s2$year == 2000], mean(c(1, 2)))
  w <- x; w$nao <- -w$value
  sw <- seasonal_index(w, "JJA")
  expect_true(all(c("value", "nao") %in% names(sw)))
})

test_that("index_anomaly removes the monthly climatology", {
  x <- monthly_df(120, "1991-01-01", value = rep(1:12, 10) + rep(c(-1, 1), each = 12, times = 5))
  a <- index_anomaly(x, ref = c(1991, 2000))
  expect_equal(mean(a$value), 0, tolerance = 1e-12)
  expect_equal(tapply(a$value, a$month, mean)[["5"]], 0, tolerance = 1e-12)
  z <- index_anomaly(x, ref = c(1991, 2000), standardize = TRUE)
  expect_equal(stats::sd(z$value[z$month == 1]), 1, tolerance = 1e-12)
  expect_error(index_anomaly(x, ref = c(1900, 1910)), "reference period")
})

test_that("monthly_from_daily aggregates and respects min_days", {
  d <- data.frame(date = seq(as.Date("2020-01-01"), as.Date("2020-02-29"), by = "day"))
  d$year <- 2020
  d$month <- as.numeric(format(d$date, "%m"))
  d$day <- as.numeric(format(d$date, "%d"))
  d$value <- d$month
  d$value[d$month == 2][1:15] <- NA
  m <- monthly_from_daily(d, min_days = 20)
  expect_equal(m$value, c(1, NA))
  expect_equal(m$n, c(31L, 14L))
})

test_that("teleconnection_cor finds the lag of a lagged relationship", {
  set.seed(42)
  n <- 480
  idx <- monthly_df(n, "1981-01-01", value = stats::rnorm(n))
  names(idx)[4] <- "nao"
  y <- data.frame(date = idx$date,
                  value = 0.8 * c(0, 0, idx$nao[1:(n - 2)]) + stats::rnorm(n, 0, 0.5))
  r <- teleconnection_cor(y, idx, lags = 0:4)
  expect_equal(nrow(r), 5)
  expect_equal(r$lag[which.max(abs(r$r))], 2)
  expect_lt(r$p_value[r$lag == 2], 0.001)
  r_w <- teleconnection_cor(y, idx, lags = 2, months = c(12, 1, 2))
  expect_equal(r_w$n, 118)   # Jan and Feb 1981 lack the index 2 months before
})

test_that("plot_index runs", {
  pdf(NULL)
  on.exit(dev.off())
  expect_silent(plot_index(monthly_df(60, value = sin(1:60))))
})

test_that("unknown indices and daily in get_indices are refused", {
  expect_error(get_index("foo"), "Unknown index")
  expect_error(get_indices(c("nao", "nao_daily")), "monthly indices only")
})

test_that("live download from NOAA works", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline("psl.noaa.gov")
  old <- options(rClimateIndex.cache = file.path(tempdir(), "rci_cache"))
  on.exit(options(old))
  nao <- get_index("nao", start = 1950)
  expect_true(nrow(nao) > 800)
  expect_equal(attr(nao, "index"), "nao")
  expect_true(all(abs(nao$value) < 10, na.rm = TRUE))
})
