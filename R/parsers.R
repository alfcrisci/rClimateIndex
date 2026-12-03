#' Read a climate index file
#'
#' Parsers for the three text formats used by NOAA. They work on a local file
#' or on a character vector of lines and are used internally by
#' \code{\link{get_index}}; they are exported to read files already
#' downloaded.
#'
#' \describe{
#'   \item{psl}{NOAA PSL "correlation" format: a first line with the first and
#'     last year, one row per year with 12 monthly values, a line with the
#'     missing value code and some lines of notes.}
#'   \item{ncei}{NOAA NCEI tables (e.g. ERSST PDO): header lines followed by
#'     one row per year with 12 monthly values; 99.99 means missing.}
#'   \item{cpc_daily}{NOAA CPC daily CSV: year, month, day, value.}
#' }
#'
#' @param file character Path of the file. Ignored if \code{lines} is given.
#' @param lines character Lines of the file, as from \code{readLines()}.
#' @param format character One of \code{"psl"}, \code{"ncei"},
#'   \code{"cpc_daily"}.
#' @return A data.frame with \code{date}, \code{year}, \code{month},
#'   (\code{day} for daily data) and \code{value}. Notes found in PSL files
#'   are stored in the \code{"notes"} attribute.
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
                            format = c("psl", "ncei", "cpc_daily")) {
  format <- match.arg(format)
  if (is.null(lines)) {
    if (is.null(file) || !file.exists(file)) stop("File not found: ", file, call. = FALSE)
    lines <- readLines(file, warn = FALSE)
  }
  switch(format,
         psl = parse_psl(lines),
         ncei = parse_ncei(lines),
         cpc_daily = parse_cpc_daily(lines))
}

num_tokens <- function(lines) {
  lapply(strsplit(trimws(lines), "[[:space:]]+"),
         function(t) suppressWarnings(as.numeric(t)))
}

is_year_row <- function(v, y0 = 1700, y1 = 2200) {
  length(v) >= 13 && !anyNA(v[1:13]) && v[1] == round(v[1]) &&
    v[1] >= y0 && v[1] <= y1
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
  if (!is.na(miss)) out$value[abs(out$value - miss) < 1e-6] <- NA
  out <- trim_missing_tail(out)
  attr(out, "missing_code") <- miss
  attr(out, "notes") <- rest_txt
  out
}

parse_ncei <- function(lines) {
  num <- num_tokens(lines)
  is_row <- vapply(num, is_year_row, logical(1))
  if (!any(is_row)) stop("No data rows found in the NCEI file.", call. = FALSE)
  rows <- do.call(rbind, lapply(num[is_row], `[`, 1:13))
  out <- wide_to_long(rows)
  out$value[abs(out$value) >= 99.98] <- NA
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

# Drop trailing months that are still missing (current year not yet observed).
trim_missing_tail <- function(df) {
  ok <- which(!is.na(df$value))
  if (length(ok) == 0) return(df)
  df[seq_len(max(ok)), , drop = FALSE]
}
