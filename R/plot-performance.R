# ============================================================
# Tool:         plot-performance.R
# Description:  Model calibration/validation performance plots: observed vs.
#               simulated scatter, residual time series, metric bar chart
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-04-07
# Tier:         1 (Experimental)
# Inputs:       data.table with observed/simulated pairs or long metric data
# Outputs:      ggplot2 objects
# Dependencies: ggplot2, data.table, scales
# ============================================================

#' Observed vs. simulated scatter plot
#'
#' Draws a scatter plot of observed against simulated values with a 1:1
#' reference line. Points can be coloured by an additional variable (e.g.,
#' calibration vs. validation period) and faceted by site.
#'
#' @param dt         A data.table with observed and simulated columns.
#' @param obs        Name of the observed value column. Default `"observed"`.
#' @param sim        Name of the simulated value column. Default `"simulated"`.
#' @param site_col   Optional column for faceting by site.
#' @param colour_by  Optional column name for point colour (e.g. `"period"`).
#' @param log_axes   Log-transform both axes. Default `FALSE`.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' library(data.table)
#' source(system.file("examples", "data.R", package = "reach.viz"))
#' dt <- make_obs_sim_dt()
#' plot_obs_sim_scatter(dt, colour_by = "period")
#'
#' @export
plot_obs_sim_scatter <- function(dt,
                                 obs       = "observed",
                                 sim       = "simulated",
                                 site_col  = NULL,
                                 colour_by = NULL,
                                 log_axes  = FALSE) {
  .check_dt(dt, c(obs, sim))

  aes_args <- ggplot2::aes(x = .data[[obs]], y = .data[[sim]])
  if (!is.null(colour_by)) {
    aes_args <- ggplot2::aes(x = .data[[obs]], y = .data[[sim]],
                              colour = .data[[colour_by]])
  }

  # A logarithmic axis has no place for a dry step.
  if (log_axes) {
    dry <- (!is.na(dt[[obs]]) & dt[[obs]] <= 0) | (!is.na(dt[[sim]]) & dt[[sim]] <= 0)
    if (all(dry | is.na(dt[[obs]]) | is.na(dt[[sim]]))) {
      stop("plot_obs_sim_scatter(): no pair has both flows above 0, so there is nothing to draw ",
           "on logarithmic axes.", call. = FALSE)
    }
    if (any(dry)) {
      message(sum(dry), " of ", nrow(dt), " points have a flow of 0 or less and are left off the ",
              "logarithmic axes.")
      dt <- dt[!dry]
    }
  }

  # Shared axis limits (square plot)
  range_all <- range(c(dt[[obs]], dt[[sim]]), na.rm = TRUE)

  p <- ggplot2::ggplot(dt, aes_args) +
    ggplot2::geom_abline(slope = 1, intercept = 0,
                         colour = .role("reference"), linewidth = 0.5) +
    (if (is.null(colour_by)) {
      ggplot2::geom_point(colour = .role("simulated"), alpha = 0.6, size = 1.8)
    } else {
      ggplot2::geom_point(alpha = 0.6, size = 1.8)
    }) +
    ggplot2::coord_equal(xlim = range_all, ylim = range_all) +
    ggplot2::labs(
      x      = "Observed",
      y      = "Simulated",
      colour = colour_by
    ) +
    theme_flood(grid = "xy")

  if (!is.null(colour_by)) {
    p <- p + scale_colour_flood(name = colour_by)
  }

  if (log_axes) {
    p <- p +
      ggplot2::scale_x_log10(labels = scales::label_comma()) +
      ggplot2::scale_y_log10(labels = scales::label_comma())
  }

  if (!is.null(site_col)) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[site_col]]))
  }

  p
}

#' Plot residual time series
#'
#' Draws residuals (simulated minus observed) against time as bars from zero: blue where the
#' model runs high and orange where it runs low. Optionally faceted by site.
#'
#' @param dt           A data.table with a timestamp column and a residual
#'   column.
#' @param x            Name of the timestamp column. Default `"timestamp"`.
#' @param residual_col Name of the residual column (simulated - observed).
#'   Default `"residual"`.
#' @param site_col     Optional column for faceting by site.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' library(data.table)
#' source(system.file("examples", "data.R", package = "reach.viz"))
#' dt <- make_residual_dt()
#' plot_residuals(dt)
#'
#' @export
plot_residuals <- function(dt,
                           x            = "timestamp",
                           residual_col = "residual",
                           site_col     = NULL) {
  .check_dt(dt, c(x, residual_col))

  p <- ggplot2::ggplot(dt, ggplot2::aes(
    x    = .data[[x]],
    y    = .data[[residual_col]],
    fill = .data[[residual_col]] >= 0
  )) +
    ggplot2::geom_col(width = .bar_width(dt[[x]]), show.legend = FALSE, na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0, colour = .role("ink"), linewidth = 0.4) +
    ggplot2::scale_fill_manual(
      values = c("TRUE" = .role("simulated"), "FALSE" = .role("alternative"))
    ) +
    .time_scale(dt[[x]]) +
    ggplot2::labs(
      x = NULL,
      y = "Simulated minus observed"
    ) +
    theme_flood()

  if (!is.null(site_col)) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[site_col]]),
                                  ncol = 1L, scales = "free_y")
  }

  p
}

#' Plot model performance metrics as a lollipop chart
#'
#' Draws a lollipop (point-and-segment) chart of one or more performance metrics
#' across sites. Optional threshold lines mark the pass/fail boundary for each
#' metric. Faceted by metric.
#'
#' @param dt           A data.table in long format with columns for metric name,
#'   value, and site identifier.
#' @param metric_col   Name of the metric column. Default `"metric"`.
#' @param value_col    Name of the numeric value column. Default `"value"`.
#' @param site_col     Name of the site identifier column. Default `"site_id"`.
#' @param thresholds   Optional named numeric vector of pass/fail thresholds,
#'   one per metric name (e.g. `c(NSE = 0.6, KGE = 0.6)`).
#'
#' @return A `ggplot` object (faceted by metric).
#'
#' @examples
#' library(data.table)
#' source(system.file("examples", "data.R", package = "reach.viz"))
#' dt <- make_performance_dt()
#' plot_performance_metrics(dt, thresholds = c(NSE = 0.6, KGE = 0.6))
#'
#' @export
plot_performance_metrics <- function(dt,
                                     metric_col = "metric",
                                     value_col  = "value",
                                     site_col   = "site_id",
                                     thresholds = NULL) {
  .check_dt(dt, c(metric_col, value_col, site_col))

  dt_plot <- data.table::copy(dt)
  dt_plot[, site_ordered := stats::reorder(get(site_col), get(value_col))]

  p <- ggplot2::ggplot(dt_plot, ggplot2::aes(
    x     = .data[[value_col]],
    y     = site_ordered
  )) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = .data[[value_col]],
                   y = site_ordered, yend = site_ordered),
      colour = .role("pale"), linewidth = 0.6
    ) +
    ggplot2::geom_point(colour = .role("simulated"), size = 3) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::facet_wrap(ggplot2::vars(.data[[metric_col]]),
                         scales = "free_x") +
    theme_flood(grid = "x") +
    ggplot2::theme(panel.spacing.x = ggplot2::unit(1.5, "lines"))

  if (!is.null(thresholds)) {
    thr_dt <- data.table::data.table(
      metric = names(thresholds),
      thresh = unname(thresholds)
    )
    data.table::setnames(thr_dt, "metric", metric_col)
    p <- p + ggplot2::geom_vline(
      data        = thr_dt,
      ggplot2::aes(xintercept = thresh),
      colour      = .role("threshold"),
      linetype    = "42",
      linewidth   = 0.6,
      inherit.aes = FALSE
    )
  }

  p
}
