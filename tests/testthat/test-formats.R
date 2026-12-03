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
  expect_true(all(c("ea", "eawr", "scand", "poleur", "tnh", "ncp",
                    "moi1_daily", "saoi_daily", "mjo_daily") %in% cat_df$id))
  tele <- cat_df[cat_df$format == "cpc_tele", ]
  expect_true(all(!is.na(tele$field)))
  expect_equal(nrow(list_indices(group = "mediterranean")), 3)
  expect_false(any(c("wemoi", "moi2_daily") %in% cat_df$id))
})

live_check <- function(id, host, max_abs = 50) {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline(host)
  old <- options(rClimateIndex.cache = file.path(tempdir(), "rci_cache"))
  on.exit(options(old))
  x <- get_index(id)
  expect_true(nrow(x) > 100, info = id)
  expect_true(sum(!is.na(x$value)) > 100, info = id)
  expect_true(all(abs(x$value) < max_abs, na.rm = TRUE), info = id)
  x
}

test_that("live: CPC teleconnection table", {
  for (id in c("ea", "scand", "poleur", "tnh")) live_check(id, "ftp.cpc.ncep.noaa.gov")
})

test_that("live: CRU Mediterranean indices", {
  for (id in c("ncp", "moi1_daily", "saoi_daily")) {
    live_check(id, "crudata.uea.ac.uk")
  }
})

test_that("live: BoM MJO", {
  x <- live_check("mjo_daily", "www.bom.gov.au")
  expect_true(all(x$phase %in% c(1:8, NA)))
})

test_that("decimal commas are converted", {
  w <- c("WeMOi monthly data", "-999 missing value",
         "\tJan\tFeb\tMar\tApr\tMay\tJun\tJul\tAug\tSep\tOct\tNov\tDec",
         "1821\t-1,23\t-1,61\t0,38\t-0,23\t-0,77\t0,07\t-1,40\t-1,51\t-0,55\t-1,06\t-1,35\t0,38",
         "1824\t-0,45\t-1,11\t1,09\t0,69\t-0,50\t-0,44\t-3,06\t-1,68\t-1,97\t0,39\t0,75\t-999")
  x <- read_index_file(lines = w, format = "table12", missing = -999)
  expect_equal(nrow(x), 23)
  expect_equal(x$value[1], -1.23)
  expect_equal(x$value[23], 0.75)
})

test_that("CPC table with touching fixed-width numbers (real layout)", {
  tele <- c(" STANDARDIZED NORTHERN HEMISPHERE TELECONNECTION INDICES (1981-2010 Clim)",
            "column 1: Year (yy)",
            "PATTERN VALUES ARE SET TO -99.9 FOR MONTHS IN WHICH THE PATTERN IS NOT A LEADING MODE",
            "",
            "yyyy mm   NAO   EA    WP   EP/NP  PNA  EA/WR  SCA   TNH   POL  PT    Expl. Var.",
            "",
            "1950  1   0.56 -2.71 -1.69  0.91 -3.65  2.29  0.78  0.55 -0.71-99.90   86.0",
            "1950  3  -0.78  0.82 -0.38 -0.02 -0.06 -1.80 -0.22-99.90  0.78-99.90   54.3")
  pol <- read_index_file(lines = tele, format = "cpc_tele", field = "POL")
  expect_equal(pol$value, c(-0.71, 0.78))
  tnh <- read_index_file(lines = tele, format = "cpc_tele", field = "TNH")
  expect_equal(tnh$value, 0.55)   # trailing month not defined for TNH is trimmed
  sca <- read_index_file(lines = tele, format = "cpc_tele", field = "SCA")
  expect_equal(sca$value, c(0.78, -0.22))
})

test_that("NMDB NEST ascii output", {
  nm <- c("<pre>", "start_date_time   1HCOR_E",
          "1964-04-01 00:00:00;   101.230",
          "1964-04-02 00:00:00;   100.870",
          "1964-04-03 00:00:00;null",
          "1964-04-04 00:00:00;    99.500",
          "</pre>")
  x <- read_index_file(lines = nm, format = "nmdb")
  expect_equal(nrow(x), 4)
  expect_equal(x$value, c(101.23, 100.87, NA, 99.5))
  expect_equal(x$date[1], as.Date("1964-04-01"))
  m <- monthly_from_daily(x, min_days = 3)
  expect_equal(m$value, mean(c(101.23, 100.87, 99.5)))
  u <- rClimateIndex:::nmdb_url("OULU", 1964, as.Date("2026-11-30"))
  expect_match(u, "stations%5B%5D=OULU")
  expect_match(u, "end_day=30&end_month=11&end_year=2026")
  expect_true("cosmic_oulu_daily" %in% list_indices(group = "cosmic")$id)
})

test_that("live: NMDB Oulu neutron monitor", {
  x <- live_check("cosmic_oulu_daily", "www.nmdb.eu", max_abs = 1000)
  expect_true(all(x$value > 0, na.rm = TRUE))
  expect_true(min(x$date) <= as.Date("1970-01-01"))
})

test_that("CPC SOI: standardized table, touching missing values", {
  x <- read_index_file(fx("sample_cpc_soi.txt"), format = "cpc_soi")
  expect_equal(x$value[1], 1.5)                         # standardized, not anomaly
  expect_equal(format(max(x$date), "%Y-%m"), "2026-11")  # Dec 2026 and 2027 missing
  expect_equal(x$value[x$date == as.Date("2026-11-01")], -0.7)
  # without the "STANDARDIZED" header the last table is used
  l <- readLines(fx("sample_cpc_soi.txt"))
  l <- l[!grepl("STANDARDIZED", l)]
  expect_equal(read_index_file(lines = l, format = "cpc_soi")$value[1], 1.5)
})

test_that("KIT QBO fixed-width file", {
  q30 <- read_index_file(fx("sample_kit_qbo.dat"), format = "kit_qbo", field = "30")
  expect_equal(q30$value, c(22, 7, 14, 12.7))
  expect_equal(format(q30$date, "%Y-%m"), c("1953-01", "1953-07", "2026-10", "2026-11"))
  q10 <- read_index_file(fx("sample_kit_qbo.dat"), format = "kit_qbo", field = "10")
  expect_true(is.na(q10$value[1]))
  expect_equal(q10$value[4], -19.6)
  expect_error(read_index_file(fx("sample_kit_qbo.dat"), format = "kit_qbo", field = "99"), "level")
})

test_that("NCEI IOD: DMI is the fifth column", {
  d <- read_index_file(fx("sample_ncei_iod.dat"), format = "ym", field = "5")
  expect_equal(d$value, c(0.55, 0.29, 0.64))
  w <- read_index_file(fx("sample_ncei_iod.dat"), format = "ym")
  expect_equal(w$value[1], -0.61)
})

test_that("live: updated SOI, QBO, AMO, DMI", {
  for (id in c("soi", "amo", "dmi")) {
    host <- if (id == "soi") "www.cpc.ncep.noaa.gov" else "www.ncei.noaa.gov"
    x <- live_check(id, host)
    expect_true(max(x$date) >= Sys.Date() - 200, info = id)
  }
  q <- live_check("qbo", "www.atmohub.kit.edu", max_abs = 60)
  expect_true(max(q$date) >= Sys.Date() - 200)
})
