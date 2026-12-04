# Synthetic climate and indices with known teleconnections, shared by the tests.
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
