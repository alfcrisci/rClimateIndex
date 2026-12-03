#' Read a climate index file
#'
#' Parsers for the text formats used by the data providers. They work on a
#' local file or on a character vector of lines and are used internally by
#' \code{\link{get_index}}; they are exported to read files already
#' downloaded.
#'
#' \describe{
#'   \item{psl}{NOAA PSL "correlation" format: a first line with the first and
#'     last year, one row per year with 12 monthly values, a line with the
#'     missing value code and some lines of notes.}
#'   \item{table12}{Header lines followed by one row per year with 12 monthly
#'     values (e.g. NOAA NCEI PDO). Values equal to \code{missing} are
#'     set to \code{NA}.}
#'   \item{cpc_tele}{NOAA CPC table of Northern Hemisphere teleconnection
#'     indices (\code{tele_index.nh}): year, month and one column per pattern;
#'     \code{field} selects the pattern (e.g. \code{"EA"}, \code{"SCA"}).}
#'   \item{ym}{One row per month: year, month, value (CRU NCP, NCEI AMO);
#'     \code{field} gives the position of the value on the row when it is not
#'     the third (e.g. \code{"5"} for the DMI in the NCEI IOD file).}
#'   \item{cpc_soi}{NOAA CPC SOI file: year and 12 monthly values; the
#'     standardized section is used when present; numbers may touch
#'     (\code{"-1.1-999.9"}).}
#'   \item{kit_qbo}{FU Berlin / KIT QBO file (\code{qbo.dat}): station,
#'     YYMM and the zonal wind at 70, 50, 40, 30, 20, 15, 10 hPa in 0.1 m/s,
#'     in fixed width; \code{field} is the level in hPa (default 30); values
#'     are returned in m/s.}
#'   \item{ymd}{One row per day: year, month, day, value, separated by spaces
#'     or tabs, or in fixed width (CRU MOI, SaOI).}
#'   \item{cpc_daily}{NOAA CPC daily CSV: year, month, day, value.}
#'   \item{nmdb}{Neutron Monitor Database (NEST) ASCII output: a timestamp
#'     (\code{YYYY-MM-DD hh:mm:ss}) followed by the count rate; header lines
#'     and \code{null} values are skipped.}
#'   \item{bom_rmm}{Australian Bureau of Meteorology MJO RMM file: year,
#'     month, day, RMM1, RMM2, phase, amplitude.}
#' }
#'
#' @param file character Path of the file. Ignored if \code{lines} is given.
#' @param lines character Lines of the file, as from \code{readLines()}.
#' @param format character One of \code{"psl"}, \code{"table12"},
#'   \code{"cpc_tele"}, \code{"ym"}, \code{"ymd"}, \code{"cpc_daily"},
#'   \code{"bom_rmm"}. \code{"ncei"} is accepted as an alias of
#'   \code{"table12"}.
#' @param field character Column to extract for \code{"cpc_tele"}.
#' @param missing numeric Missing value code for \code{"table12"},
#'   \code{"ym"} and \code{"ymd"}. Default 99.99 for \code{"table12"} and
#'   -99.99 for the others.
#' @return A data.frame with \code{date}, \code{year}, \code{month},
#'   (\code{day} for daily data) and \code{value}. For \code{"bom_rmm"},
#'   \code{value} is the MJO amplitude and the columns \code{rmm1},
#'   \code{rmm2} and \code{phase} are added. Notes found in PSL files are
#'   stored in the \code{"notes"} attribute.
#' @examples
#' txt <- c(" 2000 2001",
#'          " 2000  0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8 0.9 1.0 1.1 1.2",
#'          " 2001  1.3 1.4 -99.90 -99.90 -99.90 -99.90 -99.90 -99.90 -99.90 -99.90 -99.90 -99.90",
#'          "  -99.90",
#'          "  Example index",
#'          "  Source: example")
#' read_index_file(lines = txt, format = "psl")
#' @export
read_index_file <- function(file = NULL, lines = NULL,
                            format = c("psl", "table12", "cpc_tele", "ym", "ymd",
                                       "cpc_daily", "bom_rmm", "nmdb", "cpc_soi",
                                       "kit_qbo", "ncei"),
                            field = NULL, missing = NULL) {
  format <- match.arg(format)
  if (format == "ncei") format <- "table12"
  if (is.null(lines)) {
    if (is.null(file) || !file.exists(file)) stop("File not found: ", file, call. = FALSE)
    lines <- readLines(file, warn = FALSE)
  }
  lines <- sub("\r$", "", lines)
  switch(format,
         psl = parse_psl(lines),
         table12 = parse_table12(lines, if (is.null(missing)) 99.99 else missing),
         cpc_tele = parse_cpc_tele(lines, field),
         ym = parse_ym(lines, if (is.null(missing)) -99.99 else missing,
                       col = if (is.null(field)) 3L else as.integer(field)),
         cpc_soi = parse_cpc_soi(lines, if (is.null(missing)) -999.9 else missing),
         kit_qbo = parse_kit_qbo(lines, if (is.null(field)) "30" else field),
         ymd = parse_ymd(lines, if (is.null(missing)) -99.99 else missing),
         cpc_daily = parse_cpc_daily(lines),
         bom_rmm = parse_bom_rmm(lines),
         nmdb = parse_nmdb(lines))
}

# Some files use the decimal comma: "-1,23" -> "-1.23".
# Only lines without any decimal point are converted.
decimal_comma <- function(lines) {
  fix <- !grepl(".", lines, fixed = TRUE) & grepl("[0-9],[0-9]", lines)
  lines[fix] <- gsub("([0-9]),([0-9])", "\\1.\\2", lines[fix])
  lines
}

num_tokens <- function(lines) {
  lapply(strsplit(trimws(lines), "[[:space:]]+"),
         function(t) suppressWarnings(as.numeric(t)))
}

is_year <- function(v, y0 = 1700, y1 = 2200) {
  !is.na(v) && v == round(v) && v >= y0 && v <= y1
}

is_year_row <- function(v, y0 = 1700, y1 = 2200) {
  length(v) >= 13 && !anyNA(v[1:13]) && is_year(v[1], y0, y1)
}

set_missing <- function(x, code) {
  if (!is.null(code) && !is.na(code)) x[!is.na(x) & abs(x - code) < 1e-6] <- NA
  x
}

wide_to_long <- function(rows) {
  years <- rows[, 1]
  vals <- as.vector(t(rows[, 2:13, drop = FALSE]))
  out <- data.frame(year = rep(years, each = 12),
                    month = rep(1:12, times = length(years)),
                    value = vals)
  out$date <- as.Date(sprintf("%04d-%02d-01", out$year, out$month))
  out[, c("date", "year", "month", "value")]
}

parse_psl <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 3) stop("Not a PSL index file (too short).", call. = FALSE)
  hdr <- num_tokens(lines[1])[[1]]
  if (length(hdr) < 2 || anyNA(hdr[1:2])) {
    stop("Not a PSL index file: the first line must hold first and last year.",
         call. = FALSE)
  }
  body <- lines[-1]
  num <- num_tokens(body)
  is_row <- vapply(num, is_year_row, logical(1), y0 = hdr[1], y1 = hdr[2])
  if (!any(is_row)) stop("No data rows found in the PSL file.", call. = FALSE)
  rows <- do.call(rbind, lapply(num[is_row], `[`, 1:13))

  last <- max(which(is_row))
  rest_num <- num[-seq_len(last)]
  rest_txt <- trimws(body[-seq_len(last)])
  miss <- NA_real_
  if (length(rest_num) && length(rest_num[[1]]) == 1 && !is.na(rest_num[[1]])) {
    miss <- rest_num[[1]]
    rest_txt <- rest_txt[-1]
  }

  out <- wide_to_long(rows)
  out$value <- set_missing(out$value, miss)
  out <- trim_missing_tail(out)
  attr(out, "missing_code") <- miss
  attr(out, "notes") <- rest_txt
  out
}

parse_table12 <- function(lines, missing = 99.99) {
  lines <- decimal_comma(lines)
  num <- num_tokens(lines)
  is_row <- vapply(num, is_year_row, logical(1))
  if (!any(is_row)) stop("No rows with a year and 12 monthly values found.", call. = FALSE)
  rows <- do.call(rbind, lapply(num[is_row], `[`, 1:13))
  out <- wide_to_long(rows)
  out$value <- set_missing(out$value, missing)
  trim_missing_tail(out)
}

parse_cpc_tele <- function(lines, field) {
  if (is.null(field)) stop("`field` is required for the cpc_tele format.", call. = FALSE)
  tok <- strsplit(trimws(lines), "[[:space:]]+")
  up <- lapply(tok, toupper)
  hdr_i <- which(vapply(up, function(t) all(c("NAO", "PNA") %in% t), logical(1)))
  if (length(hdr_i) == 0) stop("Header with pattern names not found in the CPC table.", call. = FALSE)
  hdr <- up[[hdr_i[1]]]
  col <- match(toupper(field), hdr)
  if (is.na(col)) {
    stop("Pattern '", field, "' not found; available: ", paste(hdr, collapse = " "),
         call. = FALSE)
  }
  # data rows have year and month in front of the pattern values, so they hold
  # as many tokens as the header (if it has yyyy mm) or two more
  # numbers are in fixed width and can touch each other ("-0.71-99.90"),
  # so they are extracted with a regular expression, not by splitting on spaces
  body <- lines[-seq_len(hdr_i[1])]
  num <- lapply(regmatches(body, gregexpr("-?[0-9]+(\\.[0-9]+)?", body)),
                function(t) suppressWarnings(as.numeric(t)))
  shift <- if (any(grepl("^(Y|YR|YEAR|YYYY)$", hdr[1]))) 0 else 2
  rows <- Filter(function(v) length(v) >= col + shift &&
                   is_year(v[1]) && !is.na(v[2]) && v[2] %in% 1:12, num)
  if (length(rows) == 0) stop("No data rows found in the CPC table.", call. = FALSE)
  out <- data.frame(year = vapply(rows, `[`, numeric(1), 1),
                    month = vapply(rows, `[`, numeric(1), 2),
                    value = vapply(rows, `[`, numeric(1), col + shift))
  out$value[!is.na(out$value) & out$value <= -99] <- NA
  out$date <- as.Date(sprintf("%04d-%02d-01", out$year, out$month))
  out <- out[order(out$date), c("date", "year", "month", "value")]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

parse_ym <- function(lines, missing = -99.99, col = 3L) {
  lines <- decimal_comma(lines)
  num <- num_tokens(lines)
  rows <- Filter(function(v) length(v) >= col && !anyNA(v[c(1, 2, col)]) && is_year(v[1]) &&
                   v[2] %in% 1:12, num)
  if (length(rows) == 0) stop("No year-month-value rows found.", call. = FALSE)
  out <- data.frame(year = vapply(rows, `[`, numeric(1), 1),
                    month = vapply(rows, `[`, numeric(1), 2),
                    value = vapply(rows, `[`, numeric(1), col))
  out$value <- set_missing(out$value, missing)
  out$date <- as.Date(sprintf("%04d-%02d-01", out$year, out$month))
  out <- out[order(out$date), c("date", "year", "month", "value")]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

# Fixed-width fallback for Fortran (f5.0, 2f3.0, f7.3) lines, e.g. "1948.12.31.-0.123".
fwf_ymd <- function(line) {
  if (nchar(line) < 12) return(rep(NA_real_, 4))
  w <- c(5, 3, 3, nchar(line) - 11)
  st <- cumsum(c(1, w[-4]))
  suppressWarnings(as.numeric(trimws(substring(line, st, st + w - 1))))
}

parse_ymd <- function(lines, missing = -99.99) {
  lines <- decimal_comma(lines)
  lines <- lines[nzchar(trimws(lines))]
  num <- num_tokens(lines)
  ok_row <- function(v) length(v) >= 4 && !anyNA(v[1:4]) && is_year(v[1]) &&
    v[2] %in% 1:12 && v[3] %in% 1:31
  rows <- vector("list", length(lines))
  for (i in seq_along(lines)) {
    v <- num[[i]]
    if (!ok_row(v)) v <- fwf_ymd(lines[i])
    rows[[i]] <- if (ok_row(v)) v[1:4] else NULL
  }
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) stop("No year-month-day-value rows found.", call. = FALSE)
  m <- do.call(rbind, rows)
  out <- data.frame(year = m[, 1], month = m[, 2], day = m[, 3],
                    value = set_missing(m[, 4], missing))
  out$date <- as.Date(sprintf("%04d-%02d-%02d", out$year, out$month, out$day))
  out <- out[!is.na(out$date), c("date", "year", "month", "day", "value")]
  out <- out[order(out$date), ]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

parse_cpc_daily <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  first <- strsplit(lines[1], ",")[[1]]
  has_header <- is.na(suppressWarnings(as.numeric(first[1])))
  df <- utils::read.csv(text = lines, header = has_header, stringsAsFactors = FALSE)
  if (ncol(df) < 4) stop("Unexpected CPC daily format.", call. = FALSE)
  out <- data.frame(year = as.integer(df[[1]]),
                    month = as.integer(df[[2]]),
                    day = as.integer(df[[3]]),
                    value = suppressWarnings(as.numeric(df[[4]])))
  out$value[!is.na(out$value) & out$value <= -999] <- NA
  out$date <- as.Date(sprintf("%04d-%02d-%02d", out$year, out$month, out$day))
  out <- out[!is.na(out$date), c("date", "year", "month", "day", "value")]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

parse_bom_rmm <- function(lines) {
  num <- num_tokens(lines)
  rows <- Filter(function(v) length(v) >= 7 && !anyNA(v[1:7]) && is_year(v[1]) &&
                   v[2] %in% 1:12 && v[3] %in% 1:31, num)
  if (length(rows) == 0) stop("No RMM data rows found.", call. = FALSE)
  m <- do.call(rbind, lapply(rows, `[`, 1:7))
  bad <- function(x) is.na(x) | abs(x) >= 999
  rmm1 <- ifelse(bad(m[, 4]), NA, m[, 4])
  rmm2 <- ifelse(bad(m[, 5]), NA, m[, 5])
  phase <- ifelse(m[, 6] %in% 1:8, m[, 6], NA)
  amp <- ifelse(bad(m[, 7]), NA, m[, 7])
  out <- data.frame(year = m[, 1], month = m[, 2], day = m[, 3], value = amp,
                    rmm1 = rmm1, rmm2 = rmm2, phase = as.integer(phase))
  out$date <- as.Date(sprintf("%04d-%02d-%02d", out$year, out$month, out$day))
  out <- out[!is.na(out$date),
             c("date", "year", "month", "day", "value", "rmm1", "rmm2", "phase")]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

parse_cpc_soi <- function(lines, missing = -999.9) {
  # the file holds two tables (anomaly, then standardized): use the
  # standardized one, i.e. the last table of the file
  st <- grep("STANDARDIZED", toupper(lines))
  if (!length(st)) st <- grep("YEAR.*JAN.*DEC", toupper(lines))
  if (length(st) && max(st) < length(lines)) lines <- lines[(max(st) + 1):length(lines)]
  rows <- list()
  for (ln in lines) {
    if (!grepl("^[[:space:]]*[12][0-9]{3}", ln)) next
    t <- suppressWarnings(as.numeric(regmatches(ln, gregexpr("-?[0-9]+(\\.[0-9]+)?", ln))[[1]]))
    if (length(t) < 2 || !is_year(t[1])) next
    v <- c(t[2:min(13, length(t))], rep(NA_real_, max(0, 13 - length(t))))
    rows[[length(rows) + 1]] <- c(t[1], v)
  }
  if (!length(rows)) stop("No data rows found in the CPC SOI file.", call. = FALSE)
  out <- wide_to_long(do.call(rbind, rows))
  out$value[!is.na(out$value) & out$value <= missing + 1e-6] <- NA
  out <- out[!duplicated(out$date), ]
  trim_missing_tail(out)
}

parse_kit_qbo <- function(lines, level = "30") {
  levels <- c("70", "50", "40", "30", "20", "15", "10")
  i <- match(as.character(level), levels)
  if (is.na(i)) stop("QBO level must be one of: ", paste(levels, collapse = ", "), call. = FALSE)
  lines <- lines[grepl("^[0-9]{5} [0-9]{4}", lines)]
  if (!length(lines)) stop("No data rows found in the QBO file.", call. = FALSE)
  yy <- as.integer(substr(lines, 7, 8))
  mm <- as.integer(substr(lines, 9, 10))
  # value of level i in columns 12 + 7 (i - 1) ... 16 + 7 (i - 1), in 0.1 m/s
  a <- 12 + 7 * (i - 1)
  val <- suppressWarnings(as.numeric(trimws(substr(lines, a, a + 4)))) / 10
  year <- ifelse(yy >= 53, 1900L + yy, 2000L + yy)
  out <- data.frame(year = year, month = mm, value = val)
  out <- out[out$month %in% 1:12, ]
  out$date <- as.Date(sprintf("%04d-%02d-01", out$year, out$month))
  out <- out[order(out$date), c("date", "year", "month", "value")]
  out <- out[!duplicated(out$date), ]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

parse_nmdb <- function(lines) {
  rx <- "^[[:space:]]*([0-9]{4})-([0-9]{2})-([0-9]{2})[ T][0-9:]{5,8}[[:space:];,]+(-?[0-9]+(\\.[0-9]+)?|null|NULL|NaN)"
  ok <- grepl(rx, lines)
  if (!any(ok)) stop("No NMDB data rows found (expected 'YYYY-MM-DD hh:mm:ss;value').", call. = FALSE)
  m <- regmatches(lines[ok], regexec(rx, lines[ok]))
  out <- data.frame(year = as.integer(vapply(m, `[`, "", 2)),
                    month = as.integer(vapply(m, `[`, "", 3)),
                    day = as.integer(vapply(m, `[`, "", 4)),
                    value = suppressWarnings(as.numeric(vapply(m, `[`, "", 5))))
  out$date <- as.Date(sprintf("%04d-%02d-%02d", out$year, out$month, out$day))
  out <- out[!is.na(out$date), c("date", "year", "month", "day", "value")]
  out <- out[!duplicated(out$date), ]
  out <- out[order(out$date), ]
  rownames(out) <- NULL
  trim_missing_tail(out)
}

# Drop trailing time steps that are still missing (not yet observed).
trim_missing_tail <- function(df) {
  ok <- which(!is.na(df$value))
  if (length(ok) == 0) return(df)
  df[seq_len(max(ok)), , drop = FALSE]
}
