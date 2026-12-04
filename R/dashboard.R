#' Interactive HTML dashboard of indices and Italian climate
#'
#' Downloads the requested indices and the monthly temperature and
#' precipitation of the Italian macro-areas, and writes a single
#' self-contained HTML file (no external libraries, works offline) with:
#' \itemize{
#'   \item monthly bar plots of each index over the last \code{years} years,
#'     grouped by family, with a 12-month running mean;
#'   \item correlation plots (corrplot style) between the indices of each
#'     group and temperature and precipitation of the five areas, computed on
#'     monthly anomalies, with selectable season, lag, period and method;
#'   \item monthly anomaly plots of temperature and precipitation per area;
#'   \item a table of all values.
#' }
#' The number of years, season, lag and method can be changed in the page.
#' With \code{forecast = TRUE} the page also shows the statistical forecasts
#' of temperature and precipitation anomalies for the next months computed by
#' \code{\link{forecast_anomalies}}, with 80\% and 95\% intervals, tercile
#' probabilities and cross-validated skill.
#'
#' @param ids character Index identifiers (see \code{\link{list_indices}}).
#'   Daily indices are converted to monthly means.
#' @param years integer Number of years shown when the page opens. Default 10.
#' @param climate data.frame Output of \code{\link{get_italy_climate}}; if
#'   \code{NULL} (default) it is downloaded from \code{start}.
#' @param start numeric First year of the data embedded in the page.
#'   Default 1979.
#' @param file character Output HTML file.
#' @param title character Page title.
#' @param forecast logical Add the forecast section. Default \code{TRUE}.
#' @param forecast_args list Further arguments for
#'   \code{\link{forecast_anomalies}}, e.g. \code{list(k = 3)} or
#'   \code{list(predictors = c("nao", "ea"))}.
#' @param dynamic logical Add, for the first forecast month, the dynamical
#'   estimate from Open-Meteo (observed days + ECMWF ensemble) computed by
#'   \code{\link{dynamic_month1}}. Default \code{TRUE}.
#' @param archive logical Save the forecasts in \code{archive_dir} with
#'   \code{\link{archive_forecast}} and show the verification of the past
#'   ones (\code{\link{verify_forecasts}}). Default \code{TRUE}.
#' @param archive_dir character Forecast archive folder.
#' @param open logical Open the page in the browser. Default
#'   \code{interactive()}.
#' @return The path of the HTML file, invisibly.
#' @examples
#' \donttest{
#' index_dashboard(years = 10, file = file.path(tempdir(), "dashboard.html"))
#' }
#' @export
index_dashboard <- function(ids = c("nao", "ao", "ea", "eawr", "scand", "poleur",
                                    "soi", "nino34", "pdo", "amo", "tna",
                                    "dmi", "qbo", "cosmic_oulu_daily"),
                            years = 10, climate = NULL, start = 1979,
                            file = "rClimateIndex_dashboard.html",
                            title = "Indici di teleconnessione e clima delle macro-aree italiane",
                            forecast = TRUE, forecast_args = list(),
                            dynamic = TRUE, archive = TRUE,
                            archive_dir = forecast_archive_dir(),
                            open = interactive()) {
  tpl_path <- system.file("dashboard", "template.html", package = "rClimateIndex")
  if (!nzchar(tpl_path)) stop("Dashboard template not found in the package.", call. = FALSE)
  cat_df <- index_catalog()

  # indices -----------------------------------------------------------------
  idx <- list()
  for (id in tolower(ids)) {
    row <- cat_df[cat_df$id == id, ]
    if (nrow(row) == 0) { warning("Unknown index skipped: ", id, call. = FALSE); next }
    x <- tryCatch(get_index(id, start = start), error = function(e) {
      warning("Index ", id, " skipped: ", conditionMessage(e), call. = FALSE)
      NULL
    })
    if (is.null(x) || nrow(x) == 0) next
    if (row$frequency == "daily") x <- monthly_from_daily(x)
    idx[[length(idx) + 1]] <- list(id = sub("_daily$", "", id), name = sub(", daily", "", row$name),
                                   group = row$group, source = row$source, data = x)
  }
  if (!length(idx)) stop("No index could be downloaded.", call. = FALSE)

  if (is.null(climate)) climate <- get_italy_climate(start = start)
  check_climate_df(climate)
  fc <- NULL
  if (isTRUE(forecast)) {
    wide <- NULL
    for (s in idx) {
      x <- s$data[, c("date", "year", "month", "value")]
      names(x)[4] <- s$id
      wide <- if (is.null(wide)) x else merge(wide, x, by = c("date", "year", "month"), all = TRUE)
    }
    fc <- tryCatch(do.call(forecast_anomalies, c(list(climate = climate, indices = wide), forecast_args)),
                   error = function(e) {
                     warning("Forecast section skipped: ", conditionMessage(e), call. = FALSE)
                     NULL
                   })
  }
  dyn <- NULL; ver <- NULL
  if (!is.null(fc) && isTRUE(dynamic)) {
    pts <- attr(climate, "areas"); if (is.null(pts)) pts <- italy_areas()
    dyn <- tryCatch(dynamic_month1(fc, areas = pts, quiet = TRUE), error = function(e) {
      warning("Open-Meteo dynamical estimate skipped: ", conditionMessage(e), call. = FALSE)
      NULL
    })
  }
  if (!is.null(fc) && isTRUE(archive)) {
    tryCatch({
      archive_forecast(fc, dyn, dir = archive_dir)
      ver <- verify_forecasts(climate, dir = archive_dir)
    }, error = function(e) warning("Forecast archive skipped: ", conditionMessage(e), call. = FALSE))
  }
  html <- build_dashboard_html(idx, climate, years = years, start = start, title = title,
                               template = tpl_path, forecast = if (is.null(fc)) NULL else fc$forecast,
                               dynamic = dyn, verification = ver)
  con <- file(file, open = "wb")
  writeLines(enc2utf8(html), con, useBytes = TRUE)
  close(con)
  if (isTRUE(open)) utils::browseURL(normalizePath(file))
  invisible(normalizePath(file))
}

# idx: list of list(id, name, group, source, data = monthly data.frame)
build_dashboard_html <- function(idx, climate, years, start, title, template, forecast = NULL,
                                 dynamic = NULL, verification = NULL) {
  # climate -----------------------------------------------------------------
  areas_tab <- attr(climate, "areas")
  area_ids <- unique(climate$area)

  # common monthly axis -----------------------------------------------------
  last <- max(c(do.call(c, lapply(idx, function(s) max(s$data$date))), max(climate$date)))
  axis <- seq(as.Date(sprintf("%d-01-01", start)), as.Date(format(last, "%Y-%m-01")), by = "month")
  key <- format(axis, "%Y-%m")
  on_axis <- function(dates, values) unname(stats::setNames(values, format(dates, "%Y-%m"))[key])

  group_labels <- c(atmosphere = "Atmosfera (emisfero nord)", enso = "ENSO",
                    pacific = "Pacifico", atlantic = "Atlantico",
                    mediterranean = "Mediterraneo", indian = "Oceano Indiano",
                    tropical = "Tropici", cosmic = "Raggi cosmici", global = "Globali")
  groups <- unique(vapply(idx, `[[`, "", "group"))
  groups <- names(group_labels)[names(group_labels) %in% groups]

  deg <- "\u00b0C"
  clim_series <- list()
  for (v in c("T", "P")) {
    for (a in area_ids) {
      sub <- climate[climate$area == a, ]
      lab <- sub$area_label[1]
      clim_series[[length(clim_series) + 1]] <- list(
        id = paste0(v, "_", a), area = a, var = v,
        var_label = if (v == "T") "Temperatura" else "Precipitazione",
        short = a, label = paste(if (v == "T") "Temperatura" else "Precipitazione", lab),
        units = if (v == "T") deg else "mm",
        values = on_axis(sub$date, if (v == "T") sub$tmean else sub$prec))
    }
  }
  areas <- lapply(area_ids, function(a) {
    pts <- if (!is.null(areas_tab)) paste(areas_tab$point[areas_tab$area == a], collapse = ", ") else ""
    list(id = a, label = climate$area_label[climate$area == a][1],
         points = if (nzchar(pts)) paste("Media di:", pts) else "")
  })

  # JSON --------------------------------------------------------------------
  j_idx <- vapply(idx, function(s) {
    json_obj(list(id = json_str(s$id), name = json_str(s$name), group = json_str(s$group),
                  source = json_str(s$source),
                  values = json_num(on_axis(s$data$date, s$data$value), 3)))
  }, "")
  j_cli <- vapply(clim_series, function(s) {
    json_obj(list(id = json_str(s$id), area = json_str(s$area), var = json_str(s$var),
                  var_label = json_str(s$var_label), short = json_str(s$short),
                  label = json_str(s$label), units = json_str(s$units),
                  values = json_num(s$values, 2)))
  }, "")
  j_grp <- vapply(groups, function(g) json_obj(list(id = json_str(g), label = json_str(group_labels[[g]]))), "")
  j_area <- vapply(areas, function(a) json_obj(list(id = json_str(a$id), label = json_str(a$label),
                                                    points = json_str(a$points))), "")
  footer <- paste0("Fonti degli indici: ", paste(unique(vapply(idx, `[[`, "", "source")), collapse = ", "),
                   ". Temperatura e precipitazione: ",
                   if (!is.null(attr(climate, "source"))) attr(climate, "source") else "ERA5 via Open-Meteo",
                   " (Copernicus Climate Change Service / ECMWF). Generato con rClimateIndex ",
                   utils::packageVersion("rClimateIndex"), ".")
  j_fc <- "null"
  if (!is.null(forecast) && nrow(forecast)) {
    f <- forecast
    items <- vapply(seq_len(nrow(f)), function(i) {
      json_obj(list(area = json_str(f$area[i]), var = json_str(f$var[i]), lead = as.character(f$lead[i]),
                    target = json_str(format(f$target[i], "%Y-%m")),
                    mean = json_sc(f$mean[i], 2), l80 = json_sc(f$lower80[i], 2),
                    u80 = json_sc(f$upper80[i], 2), l95 = json_sc(f$lower95[i], 2),
                    u95 = json_sc(f$upper95[i], 2), pb = json_sc(f$p_below[i], 3),
                    pn = json_sc(f$p_normal[i], 3), pa = json_sc(f$p_above[i], 3),
                    r_cv = json_sc(f$r_cv[i], 2), msss = json_sc(f$msss[i], 2),
                    n = as.character(f$n_train[i]), predictors = json_str(f$predictors[i]),
                    status = json_str(f$status[i])))
    }, "")
    j_dyn <- "[]"
    if (!is.null(dynamic) && nrow(dynamic)) {
      dd <- dynamic
      j_dyn <- paste0("[", paste(vapply(seq_len(nrow(dd)), function(i) {
        json_obj(list(area = json_str(dd$area[i]), var = json_str(dd$var[i]),
                      target = json_str(format(as.Date(dd$target[i]), "%Y-%m")),
                      mean = json_sc(dd$mean[i], 2), l80 = json_sc(dd$lower80[i], 2),
                      u80 = json_sc(dd$upper80[i], 2), pb = json_sc(dd$p_below[i], 3),
                      pn = json_sc(dd$p_normal[i], 3), pa = json_sc(dd$p_above[i], 3),
                      members = as.character(dd$n_members[i]), obs_days = as.character(dd$obs_days[i]),
                      fc_days = as.character(dd$fc_days[i]), source = json_str(dd$source[i])))
      }, ""), collapse = ","), "]")
    }
    j_ver <- "null"
    if (!is.null(verification) && nrow(verification$summary)) {
      sm <- verification$summary; de <- verification$details
      js <- vapply(seq_len(nrow(sm)), function(i) json_obj(list(
        method = json_str(sm$method[i]), var = json_str(sm$var[i]), lead = as.character(sm$lead[i]),
        n = as.character(sm$n[i]), hit = json_sc(sm$hit[i], 2), rpss = json_sc(sm$rpss[i], 2),
        cover80 = json_sc(sm$cover80[i], 2), mae = json_sc(sm$mae[i], 2),
        mae_clim = json_sc(sm$mae_clim[i], 2))), "")
      de <- utils::tail(de, 300)
      jd <- vapply(seq_len(nrow(de)), function(i) json_obj(list(
        target = json_str(format(as.Date(de$target[i]), "%Y-%m")), area = json_str(de$area[i]),
        var = json_str(de$var[i]), lead = as.character(de$lead[i]), method = json_str(de$method[i]),
        mean = json_sc(de$mean[i], 2), obs = json_sc(de$obs_anom[i], 2),
        cat_fc = as.character(de$cat_fc[i]), cat_obs = as.character(de$cat_obs[i]))), "")
      j_ver <- json_obj(list(summary = paste0("[", paste(js, collapse = ","), "]"),
                             details = paste0("[", paste(jd, collapse = ","), "]")))
    }
    j_fc <- json_obj(list(origin = json_str(format(f$origin[1], "%Y-%m")),
                          items = paste0("[", paste(items, collapse = ","), "]"),
                          dynamic = j_dyn, verification = j_ver))
  }
  json <- json_obj(list(
    forecast = j_fc,
    title = json_str(title),
    generated = json_str(format(Sys.Date(), "%d/%m/%Y")),
    footer = json_str(footer),
    years_default = as.character(as.integer(years)),
    months = paste0("[", paste(json_str(key), collapse = ","), "]"),
    groups = paste0("[", paste(j_grp, collapse = ","), "]"),
    areas = paste0("[", paste(j_area, collapse = ","), "]"),
    indices = paste0("[", paste(j_idx, collapse = ","), "]"),
    climate = paste0("[", paste(j_cli, collapse = ","), "]")
  ))

  tpl <- paste(readLines(template, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  html <- fill_template(tpl, "__DASHBOARD_TITLE__", html_escape(title))
  fill_template(html, "__DASHBOARD_DATA__", json)
}

check_climate_df <- function(climate) {
  need <- c("date", "area", "area_label", "tmean", "prec")
  if (!is.data.frame(climate) || !all(need %in% names(climate))) {
    stop("`climate` must be the data.frame returned by get_italy_climate() ",
         "(got an object of class '", class(climate)[1], "'). ",
         "Create it first, e.g. clima <- get_italy_climate(start = 1979), ",
         "or leave `climate = NULL` to download it.", call. = FALSE)
  }
  invisible(TRUE)
}

fill_template <- function(tpl, token, value) {
  parts <- strsplit(tpl, token, fixed = TRUE)[[1]]
  paste(parts, collapse = value)
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

json_str <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\r", "", x, fixed = TRUE)
  x <- gsub("\t", " ", x, fixed = TRUE)
  x <- gsub("</", "<\\/", x, fixed = TRUE)   # never close the <script> block
  paste0("\"", x, "\"")
}

json_num <- function(v, digits = 3) {
  s <- ifelse(is.na(v), "null", format(round(v, digits), scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
  paste0("[", paste(s, collapse = ","), "]")
}

json_sc <- function(x, digits = 3) {
  if (is.na(x)) "null" else format(round(x, digits), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}

json_obj <- function(fields) {
  paste0("{", paste0(json_str(names(fields)), ":", unlist(fields), collapse = ","), "}")
}
