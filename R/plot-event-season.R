# ============================================================
# Tool:         plot-event-season.R
# Description:  When in the year events happen, round a circle
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-12-29
# Tier:         1 (Experimental)
# Inputs:       A table of events: their times and sizes
# Outputs:      A ggplot2 object
# Dependencies: ggplot2, data.table, reach.utils
# ============================================================

#' Plot when in the year events happen
#'
#' Puts each event on a circle that runs clockwise through the year from 1 January at the top. The
#' further out an event is, the larger it is. A cluster shows a season that floods.
#'
#' Seasons are those of the Met Office: winter is December to February. Colour and shape both show
#' them. The circle has a place for 29 February, so a date is in the same place every year.
#'
#' @param dt A data.table of events, one row each, such as `reach.io::read_performance_events()`
#'   gives for one site.
#' @param x,y Names of the columns with each event's time and size.
#' @param title Plot title.
#' @param y_label What the size is, for the axis title.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' dt <- data.table::data.table(
#'   time = as.Date(c("2012-12-23", "2014-02-05", "2016-01-07", "2020-10-04", "2019-06-12")),
#'   value = c(31, 44, 27, 22, 12)
#' )
#' plot_event_season(dt, y_label = "Peak flow (m3/s)")
#'
#' @export
plot_event_season <- function(dt, x = "time", y = "value", title = NULL, y_label = "Peak") {
  .check_dt(dt, c(x, y))
  time <- dt[[x]]
  if (!inherits(time, c("POSIXct", "Date"))) {
    stop("plot_event_season(): column ", x, " must hold times or dates.", call. = FALSE)
  }
  events <- data.table::data.table(time = as.POSIXct(time), value = as.numeric(dt[[y]]))
  events <- events[!is.na(time) & is.finite(value)]
  if (!nrow(events)) stop("plot_event_season(): there are no events to draw.", call. = FALSE)
  if (any(events$value < 0)) {
    stop("plot_event_season(): a size below zero has no place on the circle.", call. = FALSE)
  }
  events[, day := .day_of_circle(time)]
  events[, season := reach.utils::label_season(time, scheme = "meteorological")]
  colours <- flood_palette()[c("blue", "green", "orange", "purple")]
  seasons <- levels(events$season)
  months <- .day_of_circle(as.Date(sprintf("2024-%02d-01", 1:12)))

  ggplot2::ggplot(events, ggplot2::aes(x = day, y = value, colour = season, shape = season)) +
    ggplot2::geom_point(size = 2.6) +
    ggplot2::scale_x_continuous(limits = c(0, 366), breaks = months, labels = month.abb,
                                minor_breaks = NULL, expand = ggplot2::expansion(0)) +
    ggplot2::scale_y_continuous(limits = c(0, NA),
                                expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::scale_colour_manual(name = NULL, values = stats::setNames(colours, seasons)) +
    ggplot2::scale_shape_manual(name = NULL,
                                values = stats::setNames(c(16L, 17L, 15L, 18L), seasons)) +
    ggplot2::coord_radial(expand = FALSE) +
    ggplot2::labs(x = NULL, y = y_label, title = title) +
    theme_flood(grid = "xy")
}

# Days since 1 January, in a year that has a 29 February.
.day_of_circle <- function(time) {
  month <- as.integer(format(time, "%m", tz = "UTC"))
  day <- as.integer(format(time, "%d", tz = "UTC"))
  cumsum(c(0L, 31L, 29L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L))[month] + day - 1L
}
