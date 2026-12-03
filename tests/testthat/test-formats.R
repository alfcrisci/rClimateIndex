fx <- function(f) test_path("fixtures", f)

test_that("CPC teleconnection table: pattern columns are selected", {
  ea <- read_index_file(fx("sample_cpc_tele.nh"), format = "cpc_tele", field = "EA")
  expect_equal(ea$value, c(-0.32, -0.99, -0.10))
  expect_equal(ea$date, as.Date(c("1950-01-01", "1950-02-01", "1950-03-01")))
  tnh <- read_index_file(fx("sample_cpc_tele.nh"), format = "cpc_tele", field = "tnh")
  expect_equal(tnh$value, c(0.97, NA, 0.50))
  epnp <- read_index_file(fx("sample_cpc_tele.nh"), format = "cpc_tele", field = "EP/NP")
  expect_true(is.na(epnp$value[1]))
  expect_error(read_index_file(fx("sample_cpc_tele.nh"), format = "cpc_tele", field = "XX"),
               "not found")
  expect_error(read_index_file(fx("sample_cpc_tele.nh"), format = "cpc_tele"), "required")

  # header without year and month labels
  no_ym <- c(" NAO EA WP EP/NP PNA EA/WR SCA TNH POL PT Expl.Var.",
             " 1950  1  0.92 -0.32 -1.03 -99.90 -2.29 -1.36  0.80  0.97 -1.43 -99.90  77.8")
  expect_equal(read_index_file(lines = no_ym, format = "cpc_tele", field = "SCA")$value, 0.80)
})

test_that("daily year-month-day files: tabbed and fixed width", {
  s <- read_index_file(fx("sample_saoi.txt"), format = "ymd")
  expect_equal(nrow(s), 3)
  expect_equal(s$value, c(0.5, NA, -1.25))

  m <- read_index_file(fx("sample_moi_fwf.dat"), format = "ymd")
  expect_equal(nrow(m), 4)
  expect_equal(m$date[4], as.Date("1948-12-31"))
  expect_equal(m$value, c(0.123, NA, -1.5, 2.25))
})

test_that("monthly year-month-value and year + 12 tables", {
  n <- read_index_file(fx("sample_ncp.dat"), format = "ym")
  expect_equal(n$value, c(-0.53, NA, 1.2))

  w <- read_index_file(fx("sample_wemoi.txt"), format = "table12", missing = -999)
  expect_equal(nrow(w), 13)
  expect_equal(w$value[13], 1.2)
  expect_equal(w$date[1], as.Date("1821-01-01"))
})

test_that("BoM MJO RMM file", {
  r <- read_index_file(fx("sample_rmm.txt"), format = "bom_rmm")
  expect_equal(nrow(r), 4)
  expect_equal(names(r), c("date", "year", "month", "day", "value", "rmm1", "rmm2", "phase"))
  expect_equal(r$value[1], 2.03091)
  expect_true(all(is.na(r[3, c("value", "rmm1", "rmm2", "phase")])))
  expect_equal(r$phase[4], 8L)
  m <- monthly_from_daily(r, min_days = 1)
  expect_equal(nrow(m), 2)
})

test_that("catalogue includes the new indices with valid fields", {
  cat_df <- list_indices()
  expect_true(all(c("ea", "eawr", "scand", "poleur", "tnh", "wemoi", "ncp",
                    "moi1_daily", "moi2_daily", "saoi_daily", "mjo_daily") %in% cat_df$id))
  tele <- cat_df[cat_df$format == "cpc_tele", ]
  expect_true(all(!is.na(tele$field)))
  expect_equal(nrow(list_indices(group = "mediterranean")), 5)
})

live_check <- function(id, host) {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline(host)
  old <- options(rClimateIndex.cache = file.path(tempdir(), "rci_cache"))
  on.exit(options(old))
  x <- get_index(id)
  expect_true(nrow(x) > 100, info = id)
  expect_true(sum(!is.na(x$value)) > 100, info = id)
  expect_true(all(abs(x$value) < 50, na.rm = TRUE), info = id)
  x
}

test_that("live: CPC teleconnection table", {
  for (id in c("ea", "scand", "poleur", "tnh")) live_check(id, "ftp.cpc.ncep.noaa.gov")
})

test_that("live: CRU Mediterranean indices", {
  for (id in c("wemoi", "ncp", "moi1_daily", "moi2_daily", "saoi_daily")) {
    live_check(id, "crudata.uea.ac.uk")
  }
})

test_that("live: BoM MJO", {
  x <- live_check("mjo_daily", "www.bom.gov.au")
  expect_true(all(x$phase %in% c(1:8, NA)))
})
