#' Download a climate index
#'
#' Downloads (or reads from the local cache) one index of the catalogue and
#' returns it as a tidy data.frame.
#'
#' Files are cached in \code{tools::R_user_dir("rClimateIndex", "cache")}
#' (change it with \code{options(rClimateIndex.cache = "path")}) and
#' downloaded again when older than \code{max_age} days.
#'
#' @param id character Index identifier, see \code{\link{list_indices}}.
#' @param start,end numeric Optional first and last year to keep.
#' @param cache logical Use the local cache. Default \code{TRUE}.
#' @param max_age numeric Maximum age of a cached file in days. Default 7.
#' @param quiet logical Suppress download messages. Default \code{TRUE}.
#' @return A data.frame with \code{date}, \code{year}, \code{month}
#'   (\code{day} for daily indices) and \code{value}, with attributes
#'   \code{index}, \code{name}, \code{source}, \code{url} and
#'   \code{retrieved}.
#' @examples
#' \donttest{
#' nao <- get_index("nao", start = 1950)
#' tail(nao)
#' plot_index(nao)
#' }
#' @export
get_index <- function(id, start = NULL, end = NULL, cache = TRUE,
                      max_age = 7, quiet = TRUE) {
  if (length(id) != 1) stop("`id` must be a single index; use get_indices() for more.", call. = FALSE)
  cat_df <- index_catalog()
  row <- cat_df[cat_df$id == tolower(id), ]
  if (nrow(row) == 0) {
    stop("Unknown index '", id, "'. See list_indices() for the available ones.",
         call. = FALSE)
  }

  path <- fetch_file(row$url, cache = cache, max_age = max_age, quiet = quiet)
  out <- read_index_file(path, format = row$format,
                         field = if (is.na(row$field)) NULL else row$field,
                         missing = if (is.na(row$missing)) NULL else row$missing)

  if (!is.null(start)) out <- out[out$year >= start, , drop = FALSE]
  if (!is.null(end)) out <- out[out$year <= end, , drop = FALSE]
  rownames(out) <- NULL

  attr(out, "index") <- row$id
  attr(out, "name") <- row$name
  attr(out, "source") <- row$source
  attr(out, "url") <- row$url
  attr(out, "retrieved") <- file.info(path)$mtime
  out
}

#' Download several monthly indices in one table
#'
#' @param ids character Vector of monthly index identifiers.
#' @param ... Further arguments passed to \code{\link{get_index}}.
#' @return A wide data.frame with \code{date}, \code{year}, \code{month} and
#'   one column per index.
#' @examples
#' \donttest{
#' tele <- get_indices(c("nao", "ao", "ea", "soi"), start = 1980)
#' head(tele)
#' }
#' @export
get_indices <- function(ids, ...) {
  cat_df <- index_catalog()
  ids <- tolower(ids)
  daily <- ids[ids %in% cat_df$id[cat_df$frequency == "daily"]]
  if (length(daily)) {
    stop("get_indices() combines monthly indices only; ",
         "use get_index() for daily ones: ", paste(daily, collapse = ", "),
         call. = FALSE)
  }
  out <- NULL
  for (i in ids) {
    x <- get_index(i, ...)
    x <- x[, c("date", "year", "month", "value")]
    names(x)[4] <- i
    out <- if (is.null(out)) x else merge(out, x, by = c("date", "year", "month"), all = TRUE)
  }
  out <- out[order(out$date), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Manage the download cache
#'
#' @param clear logical If \code{TRUE} deletes all cached files.
#' @return The cache directory (invisibly when clearing).
#' @examples
#' index_cache()
#' @export
index_cache <- function(clear = FALSE) {
  dir <- cache_dir()
  if (clear && dir.exists(dir)) {
    unlink(list.files(dir, full.names = TRUE))
    message("Cache cleared: ", dir)
    return(invisible(dir))
  }
  dir
}

cache_dir <- function() {
  getOption("rClimateIndex.cache", tools::R_user_dir("rClimateIndex", "cache"))
}

# Some servers (e.g. the Bureau of Meteorology) refuse requests without a
# browser-like User-Agent.
user_agent <- function() {
  paste0("Mozilla/5.0 (compatible; rClimateIndex/",
         utils::packageVersion("rClimateIndex"), "; R)")
}

fetch_file <- function(url, cache = TRUE, max_age = 7, quiet = TRUE) {
  if (cache) {
    dir <- cache_dir()
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    dest <- file.path(dir, basename(url))
    fresh <- file.exists(dest) &&
      difftime(Sys.time(), file.info(dest)$mtime, units = "days") < max_age
    if (fresh) return(dest)
  } else {
    dest <- tempfile(fileext = paste0("_", basename(url)))
  }
  tmp <- tempfile()
  ok <- tryCatch({
    utils::download.file(url, tmp, mode = "wb", quiet = quiet,
                         headers = c("User-Agent" = user_agent()))
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok || !file.exists(tmp) || file.info(tmp)$size == 0) {
    if (cache && file.exists(dest)) {
      warning("Download failed, using the cached copy of ", basename(url), call. = FALSE)
      return(dest)
    }
    stop("Download failed: ", url, call. = FALSE)
  }
  file.copy(tmp, dest, overwrite = TRUE)
  unlink(tmp)
  dest
}
