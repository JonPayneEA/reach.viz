# ============================================================
# Tool:         plot-water-years.R
# Description:  A record with a panel for each water year, and rain added up through each year
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-12-29
# Tier:         1 (Experimental)
# Inputs:       A series from reach.utils, or a data.table of times and values
# Outputs:      ggplot2 objects
# Dependencies: ggplot2, data.table, reach.utils
# ============================================================

#' Plot a record with a panel for each water year
#'
#' Draws one gauge's flow, level or rain, each water year in a panel of its own from 1 October to
#' 30 September, so that years can be set side by side. A year with no readings has an empty
#' panel, and a line breaks where readings are missing.
#'
#' A water year starts at 09:00 GMT on 1 October and is named by both its years, such as 2023/24.
#'
#' @param dt One gauge's record: a series, such as a [reach.utils::FlodeFlow_15min], or a
#'   data.table.
#' @param x,y Names of the time and value columns. The defaults are the names a series uses.
#' @param thresholds Values to draw across every panel, such as `c(QMED = 9.01)`. The names go in
#'   the legend.
#' @param from_year,to_year The first and last water years to draw, by the year each starts in.
#'   By default, those in the record.
#' @param style `"line"`, or `"bars"` to draw each reading up from zero. By default, bars for a rain
#'   series and a line for anything else.
#' @param ncol How many panels go across.
#' @param title Plot title.
#' @param y_label Y-axis label. By default, taken from what the series holds.
#'
#' @return A `ggplot` object.
#'
#' @seealso [plot_cumulative_rain()] for rain added up through each year.
#'
#' @examples
#' day <- seq(as.Date("2021-10-01"), as.Date("2024-09-30"), by = "day")
#' flow <- 4 + 3 * cos(2 * pi * (as.numeric(day) - 19000) / 365.25)
#' dt <- data.table::data.table(dateTime = day, value = flow)
#' plot_water_years(dt, thresholds = c(QMED = 6.5), y_label = "Flow (m3/s)")
#'
#' @export
plot_water_years <- function(dt, x = "dateTime", y = "value", thresholds = NULL, from_year = NULL,
                             to_year = NULL, style = NULL, ncol = 3L, title = NULL,
                             y_label = NULL) {
  got <- .series_table(dt, x, y, "plot_water_years")
  if (is.null(style)) style <- if (identical(got$parameter, "rainfall")) "bars" else "line"
  style <- match.arg(style, c("line", "bars"))
  .check_thresholds(thresholds, "plot_water_years")
  d <- .water_year_table(got$dt, from_year, to_year, "plot_water_years")

  p <- ggplot2::ggplot(d$steps, ggplot2::aes(x = time, y = value))
  p <- if (style == "bars") {
    p + ggplot2::geom_linerange(data = d$steps[value != 0], ggplot2::aes(ymin = 0, ymax = value),
                                colour = .role("rain"), linewidth = 0.4)
  } else {
    p + ggplot2::geom_line(colour = .role("observed"), linewidth = 0.4, na.rm = TRUE)
  }
  p <- p + .water_year_facets(d$years, ncol) +
    ggplot2::labs(x = NULL, y = .or(y_label, .parameter_label(got$parameter, y)), title = title) +
    theme_flood() + ggplot2::theme(panel.spacing.x = ggplot2::unit(1.6, "lines"))
  if (length(thresholds)) p <- p + .threshold_lines(thresholds)
  p
}

#' Plot rain added up through each water year
#'
#' Adds up each gauge's rain from 1 October, with a panel for each water year and a line for each
#' gauge. Gauges that keep pace with each other run together; one that falls behind catches less
#' rain, or is missing some.
#'
#' A missing reading adds nothing, so a gauge with a gap ends the year too low. Its line breaks at
#' the gap. Readings below zero are left out in the same way, and counted in a message.
#'
#' @param dt A named list of rain series, one for each gauge, such as
#'   [reach.utils::FlodeRainfall_15min]; or a data.table.
#' @param x,y Names of the time and value columns in a data.table.
#' @param site_col Name of the column that says which gauge, in a data.table. `NULL` for one gauge.
#' @inheritParams plot_water_years
#'
#' @return A `ggplot` object.
#'
#' @seealso [plot_water_years()]
#'
#' @examples
#' day <- seq(as.Date("2022-10-01"), as.Date("2024-09-30"), by = "day")
#' dt <- data.table::CJ(gauge = c("Hill", "Valley"), dateTime = day)
#' dt[, value := ifelse(as.numeric(dateTime) %% 3 == 0, 8, 0) * ifelse(gauge == "Hill", 1.4, 1)]
#' plot_cumulative_rain(dt, site_col = "gauge")
#'
#' @export
plot_cumulative_rain <- function(dt, x = "dateTime", y = "value", site_col = NULL,
                                 from_year = NULL, to_year = NULL, ncol = 3L, title = NULL) {
  if (is.list(dt) && !is.data.frame(dt)) {
    if (!length(dt) || is.null(names(dt)) || !all(nzchar(names(dt))) || anyDuplicated(names(dt))) {
      stop("plot_cumulative_rain(): name each series in the list by its gauge.", call. = FALSE)
    }
    parts <- lapply(dt, function(s) {
      got <- .series_table(s, x, y, "plot_cumulative_rain")
      .check_rain(got$parameter)
      got$dt
    })
    d <- data.table::rbindlist(parts, idcol = "gauge")
    data.table::set(d, j = "site", value = factor(d$gauge, levels = names(dt)))
    data.table::set(d, j = "gauge", value = NULL)
  } else {
    got <- .series_table(dt, x, y, "plot_cumulative_rain", site_col)
    .check_rain(got$parameter)
    d <- got$dt
  }
  below <- which(d$value < 0)
  if (length(below)) {
    message("plot_cumulative_rain(): left out ", length(below), " readings below zero.")
    data.table::set(d, i = below, j = "value", value = NA_real_)
  }
  d <- .water_year_table(d, from_year, to_year, "plot_cumulative_rain")
  steps <- d$steps
  steps[, total := cumsum(ifelse(is.na(value), 0, value)), by = .(site, water_year)]
  steps[is.na(value), total := NA_real_]
  # The middle of a dry spell adds nothing to the picture, and most of the points are there.
  steps[, keep := !(total == data.table::shift(total) & total == data.table::shift(total, -1L)),
        by = .(site, water_year)]
  steps <- steps[is.na(keep) | keep]

  sites <- length(unique(steps$site))
  p <- ggplot2::ggplot(steps, ggplot2::aes(x = time, y = total))
  p <- if (sites == 1L) {
    p + ggplot2::geom_line(colour = .role("rain"), linewidth = 0.7, na.rm = TRUE)
  } else {
    p + ggplot2::geom_line(ggplot2::aes(colour = site, group = site), linewidth = 0.7,
                           na.rm = TRUE) + scale_colour_flood(name = NULL)
  }
  p + .water_year_facets(d$years, ncol) +
    ggplot2::labs(x = NULL, y = "Rain since 1 October (mm)", title = title,
                  caption = if (anyNA(steps$total)) {
                    "A line breaks where readings are missing. They add nothing to the total."
                  }) +
    theme_flood() + ggplot2::theme(panel.spacing.x = ggplot2::unit(1.6, "lines"))
}

# Helpers ----------------------------------------------------------------------

.or <- function(a, b) if (is.null(a)) b else a

# The time, value and gauge of a series or a data.table, and what a series holds.
.series_table <- function(dt, x, y, who, site_col = NULL) {
  parameter <- NULL
  if (S7::S7_inherits(dt, reach.utils::FlodeHydroData)) {
    parameter <- dt@parameter
    dt <- data.table::as.data.table(reach.utils::as_data_table(dt))
    x <- "dateTime"
    y <- "value"
    site_col <- NULL
  }
  .check_dt(dt, c(x, y, site_col), who)
  time <- dt[[x]]
  if (!inherits(time, c("POSIXct", "Date"))) {
    stop(who, "(): column ", x, " must hold times or dates.", call. = FALSE)
  }
  site <- if (is.null(site_col)) "all" else dt[[site_col]]
  site <- if (is.factor(site)) droplevels(site) else as.character(site)
  out <- data.table::data.table(time = as.POSIXct(time), value = as.numeric(dt[[y]]), site = site)
  attr(out$time, "tzone") <- "UTC"
  list(dt = out, parameter = parameter)
}

.check_rain <- function(parameter) {
  if (!is.null(parameter) && !identical(parameter, "rainfall")) {
    stop("plot_cumulative_rain(): a series holds ", parameter, ", not rain.", call. = FALSE)
  }
}

# A record split into water years, with a missing value in each gap so that a line breaks there.
.water_year_table <- function(d, from_year, to_year, who) {
  d <- d[!is.na(time)]
  if (!nrow(d)) stop(who, "(): the record is empty.", call. = FALSE)
  data.table::setorder(d, site, time)
  if (anyDuplicated(d, by = c("site", "time"))) {
    stop(who, "(): two readings share a time. Give one gauge, or name the gauge column.",
         call. = FALSE)
  }
  d[, water_year := reach.utils::record_water_year(time), by = site]
  d <- d[!is.na(water_year)]
  years <- seq(.or(from_year, min(d$water_year)), .or(to_year, max(d$water_year)))
  if (years[1L] > years[length(years)]) {
    stop(who, "(): from_year is after to_year.", call. = FALSE)
  }
  daily <- all(as.numeric(d$time) %% 86400 == 0)
  d <- d[water_year %in% years]
  if (!nrow(d)) stop(who, "(): no readings from from_year to to_year.", call. = FALSE)
  gaps <- d[, {
    step <- diff(as.numeric(time))
    after <- which(step > 1.5 * stats::median(step))
    list(time = time[after] + step[after] / 2, value = rep(NA_real_, length(after)))
  }, by = .(site, water_year)]
  d <- rbind(d, gaps, use.names = TRUE)
  data.table::setorder(d, site, time)
  d[, panel := .panel_name(water_year, years)]
  starts <- reach.utils::water_year_seq(years[1L], years[length(years)] + 1L, daily = daily)
  ends <- data.table::data.table(time = c(starts[-length(starts)], starts[-1L] - 1),
                                 panel = .panel_name(rep(years, 2L), years))
  list(steps = d, years = ends)
}

.panel_name <- function(year, years) {
  factor(reach.utils::water_year_label(year), levels = reach.utils::water_year_label(years))
}

# A panel for each year, every one drawn in full whether or not it has readings.
.water_year_facets <- function(ends, ncol) {
  list(
    ggplot2::geom_blank(data = ends, ggplot2::aes(x = time), inherit.aes = FALSE),
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = ncol, scales = "free_x", drop = FALSE),
    ggplot2::scale_x_datetime(breaks = .quarter_starts, date_labels = "%b", timezone = "UTC",
                              expand = ggplot2::expansion(mult = 0.01)),
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.06)))
  )
}

.quarter_starts <- function(limits) {
  limits <- as.POSIXct(limits, tz = "UTC")
  years <- as.integer(format(limits, "%Y", tz = "UTC"))
  at <- as.POSIXct(sprintf("%d-%02d-01 09:00", rep(years[1L]:years[2L], each = 4L),
                           c(1L, 4L, 7L, 10L)), tz = "UTC")
  at[at >= limits[1L] & at <= limits[2L]]
}

.parameter_label <- function(parameter, otherwise) {
  labels <- c(flow = "Flow (m\u00b3/s)", level = "Level (m)", rainfall = "Rain (mm)")
  if (!is.null(parameter) && parameter %in% names(labels)) labels[[parameter]] else otherwise
}

.check_thresholds <- function(thresholds, who) {
  if (!is.null(thresholds) && (!is.numeric(thresholds) || !all(is.finite(thresholds)))) {
    stop(who, "(): thresholds must be numbers, such as c(QMED = 9.01).", call. = FALSE)
  }
}

# Lines across the chart, told apart by their dashes and named in the legend.
.threshold_lines <- function(thresholds) {
  label <- names(thresholds)
  if (is.null(label)) label <- rep("", length(thresholds))
  label <- ifelse(nzchar(label), label, format(unname(thresholds), trim = TRUE))
  lines <- data.table::data.table(value = unname(thresholds), label = factor(label, unique(label)))
  dashes <- rep_len(c("42", "11", "82", "4211"), nlevels(lines$label))
  list(
    ggplot2::geom_hline(data = lines, ggplot2::aes(yintercept = value, linetype = label),
                        colour = .role("threshold"), linewidth = 0.6),
    ggplot2::scale_linetype_manual(name = NULL,
                                   values = stats::setNames(dashes, levels(lines$label)))
  )
}
