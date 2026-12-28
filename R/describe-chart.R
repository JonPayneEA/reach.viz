# ============================================================
# Tool:         describe-chart.R
# Description:  One description of a chart, drawn the same in base R and in ggplot2
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-12-28
# Tier:         1 (Experimental)
# Inputs:       A description of a chart: its series, bands, lines, rain and axes
# Outputs:      Drawing on the current device, or a ggplot
# Dependencies: ggplot2, graphics
# ============================================================

#' Draw one chart in both base R and ggplot2
#'
#' Describe a chart once, as a list, and draw it either way, in the Flode style. A package's
#' `plot()` method hands the description to `flood_draw()` and its `autoplot()` method hands the
#' same one to `flood_ggplot()`, so the two always show the same thing.
#'
#' The description is a list. Only `series` is needed:
#'
#' | Element | Holds |
#' |---|---|
#' | `series` | the lines and points: rows from `flood_layer()`, joined with `rbind()` |
#' | `title`, `subtitle`, `xlab`, `ylab` | text |
#' | `log` | `""`, `"x"`, `"y"` or `"xy"` |
#' | `xlim`, `ylim` | the axes' ranges, or `NULL` for the data's |
#' | `zero` | `FALSE` to let a linear y axis start where the data do, not at zero |
#' | `xticks`, `yticks` | `list(at, labels)`, for named positions |
#' | `legend` | labels in the order the legend lists them |
#' | `bands` | a data frame of shaded ranges: `panel`, `xmin`, `xmax`, `label`, `fill` |
#' | `hlines` | a data frame of dashed lines across: `panel`, `y`, `label`, `colour` |
#' | `rain` | a data frame of bars of rain: `panel`, `xmin`, `xmax`, `depth`, `top`, `scale` |
#' | `rain_axis` | `TRUE` to give the rain a panel of its own above the flow |
#' | `panels` | a data frame of panel titles, for more than one panel: `panel`, `title` |
#' | `ncol` | panels to a row, 2 by default |
#'
#' Series are drawn in the order of their rows, so later ones sit on top. A missing `y` breaks a
#' line. A label that is empty or starts with a full stop is drawn but left out of the legend.
#' Without `rain_axis` each bar of rain hangs from `top` and is `depth * scale` tall.
#'
#' @param spec A description, as above.
#' @param x,y The values of one series.
#' @param label Its name in the legend.
#' @param colour Its colour, usually from [flood_colours()] or [flood_palette()].
#' @param geom `"line"`, `"step"`, `"point"`, or `"open"` for hollow points.
#' @param lty,lwd Line type and width, as in [graphics::par()]. `lwd` also sizes points.
#' @param panel The number of the panel it is drawn in.
#'
#' @return `flood_draw()`: `spec`, invisibly. `flood_ggplot()`: a ggplot. `flood_layer()`: a data
#'   frame, one row for each point.
#'
#' @examples
#' hour <- 1:48
#' flow <- 2 + 3 * exp(-((hour - 20) / 6)^2)
#' spec <- list(
#'   series = rbind(
#'     flood_layer(hour, flow, "Observed", flood_colours("observed")),
#'     flood_layer(hour, flow * 0.9, "Simulated", flood_colours("simulated"))
#'   ),
#'   title = "A made-up flood", xlab = "Hours", ylab = "Flow (m3/s)"
#' )
#' flood_draw(spec)
#' flood_ggplot(spec)
#'
#' @rdname flood_draw
#' @export
flood_layer <- function(x, y, label, colour, geom = "line", lty = 1, lwd = 1.5, panel = 1L) {
  # One value for each point, so a series with no points gives no rows.
  each <- function(v) rep(unname(v), length.out = length(x))
  data.frame(panel = each(panel), x = x, y = y, label = each(label), colour = each(colour),
             geom = each(geom), lty = each(lty), lwd = each(lwd))
}

#' @rdname flood_draw
#' @export
flood_draw <- function(spec) {
  .check_spec(spec, "flood_draw")
  keep <- c("mar", "mgp", "tcl", "las", "bty", "cex.axis", "cex.lab", "col.axis", "col.lab",
            "omi", "mfrow", "cex")
  old <- graphics::par(keep)
  on.exit(graphics::par(old), add = TRUE)
  panels <- sort(unique(spec$series$panel))
  single <- length(panels) == 1L
  ncol <- min(spec$ncol %or% 2L, length(panels))
  head <- .head_inches(spec)
  own <- single && .rain_panel(spec)
  if (!own) graphics::par(mfrow = c(ceiling(length(panels) / ncol), ncol))
  graphics::par(omi = c(0, 0, head, 0))
  left <- .left_margin(spec)
  if (own) {
    graphics::layout(matrix(1:2), heights = c(1, 2.8))
    s <- spec$series
    flood_rain(spec$rain$xmin, spec$rain$xmax, spec$rain$depth,
               xlim = spec$xlim %or% range(s$x[is.finite(as.numeric(s$x))]),
               mar = c(0.5, left, 0.4, 1))
    # Kept as an empty element: with it gone, spec$rain would find rain_axis.
    spec["rain"] <- list(NULL)
  }
  flood_par(mar = c(if (single) 3.6 else 2.4, left, if (single) 0.6 else 2.2, 1))
  for (p in panels) .draw_base_panel(spec, p, single = single)
  .draw_base_head(spec, head)
  invisible(spec)
}

.rain_panel <- function(spec) isTRUE(spec$rain_axis) && !is.null(spec$rain)

.draw_base_panel <- function(spec, p, single) {
  s <- spec$series[spec$series$panel == p, ]
  hlines <- .panel_rows(spec$hlines, p)
  rain <- .panel_rows(spec$rain, p)
  log <- spec$log %or% ""
  xlim <- spec$xlim %or% range(s$x[is.finite(as.numeric(s$x))])
  .base_frame(spec, p, single, xlim, .base_ylim(spec, s, hlines, rain))
  .draw_base_bands(.panel_rows(spec$bands, p), log)
  if (!is.null(rain)) {
    graphics::rect(rain$xmin, rain$top - rain$depth * rain$scale, rain$xmax, rain$top,
                   col = .role("rain"), border = NA)
  }
  .draw_base_series(s)
  if (!is.null(hlines)) {
    graphics::abline(h = hlines$y, col = hlines$colour, lty = 2, lwd = 1.2)
    graphics::text(xlim[1], hlines$y, hlines$label, adj = c(0, -0.4), cex = 0.7,
                   col = hlines$colour)
  }
}

# The y range of a panel: its values and thresholds, up to the top of any rain, from zero on a
# linear axis, unless the description fixes it.
.base_ylim <- function(spec, s, hlines, rain) {
  if (!is.null(spec$ylim)) return(spec$ylim)
  log <- spec$log %or% ""
  ok <- is.finite(s$y) & (!grepl("y", log) | s$y > 0)
  ylim <- range(c(s$y[ok], hlines$y), na.rm = TRUE)
  if (!is.null(rain)) ylim[2] <- rain$top[1]
  if (log == "" && !isFALSE(spec$zero)) ylim[1] <- min(0, ylim[1])
  ylim
}

# An empty panel with its axes, the y title and the grid.
.base_frame <- function(spec, p, single, xlim, ylim) {
  title <- if (single) NULL else spec$panels$title[spec$panels$panel == p]
  flood_plot(xlim, ylim, type = "n", log = spec$log %or% "",
             xlab = if (single) spec$xlab else "", ylab = "", main = title,
             grid = if (is.null(spec$yticks)) "y" else "none",
             xaxt = if (is.null(spec$xticks)) "s" else "n",
             yaxt = if (is.null(spec$yticks)) "s" else "n")
  if (!is.null(spec$yticks)) graphics::abline(h = spec$yticks$at, col = .role("rule"))
  .base_axis(1, spec$xticks)
  .base_axis(2, spec$yticks)
  if (single || (p - 1L) %% (spec$ncol %or% 2L) == 0L) .base_ylab(spec$ylab)
}

# An axis with given labelled positions.
.base_axis <- function(side, ticks) {
  if (is.null(ticks)) return(invisible())
  graphics::axis(side, at = ticks$at, labels = ticks$labels, cex.axis = 0.75,
                 las = if (side == 2) 1 else 0, lwd = if (side == 1) 1 else 0,
                 col = .role("reference"), col.axis = .role("soft"))
}

# Room on the left for the y labels: wider for log axes, wider still for named positions.
.left_margin <- function(spec) {
  if (!is.null(spec$yticks)) return(max(4.2, 0.45 * max(nchar(spec$yticks$labels)) + 1))
  if (grepl("y", spec$log %or% "")) 5.4 else 4.2
}

.draw_base_bands <- function(bands, log) {
  if (is.null(bands)) return(invisible())
  usr <- graphics::par("usr")[3:4]
  if (grepl("y", log)) usr <- 10^usr
  graphics::rect(bands$xmin, usr[1], bands$xmax, usr[2], col = bands$fill, border = NA)
}

# Labels that appear in a legend: not empty and not starting with ".".
.shown <- function(label) nzchar(label) & !startsWith(label, ".")

.panel_rows <- function(df, p) {
  if (is.null(df)) return(NULL)
  out <- df[df$panel == p, , drop = FALSE]
  if (nrow(out)) out else NULL
}

# The y-axis title, set just clear of the widest tick label.
.base_ylab <- function(ylab) {
  if (is.null(ylab) || !nzchar(ylab)) return(invisible())
  labels <- graphics::axTicks(2)
  if (graphics::par("ylog")) labels <- .plain_number(labels)
  width <- max(graphics::strwidth(as.character(labels), units = "inches", cex = 0.85))
  line <- min(width / graphics::par("csi") + 1, graphics::par("mar")[2] - 1)
  graphics::title(ylab = ylab, line = line)
}

.draw_base_series <- function(s) {
  for (label in unique(s$label)) {
    one <- s[s$label == label, ]
    if (one$geom[1] %in% c("point", "open")) {
      graphics::points(one$x, one$y, pch = if (one$geom[1] == "open") 1 else 16,
                       cex = 0.45 * one$lwd[1], col = one$colour[1])
    } else {
      graphics::lines(one$x, one$y, col = one$colour[1], lty = one$lty[1], lwd = one$lwd[1],
                      type = if (one$geom[1] == "step") "s" else "l")
    }
  }
}

# The legend's entries: the series, then the shaded bands.
.base_key <- function(spec) {
  keys <- .legend_keys(spec)
  bands <- if (is.null(spec$bands)) NULL else unique(spec$bands[, c("label", "fill")])
  point <- keys$geom %in% c("point", "open")
  nb <- length(bands$label)
  list(labels = c(keys$label, bands$label), col = c(keys$colour, bands$fill),
       lty = c(ifelse(point, NA, keys$lty), rep(NA, nb)), lwd = c(keys$lwd, rep(NA, nb)),
       pch = c(ifelse(point, ifelse(keys$geom == "open", 1, 16), NA), rep(15, nb)),
       pt.cex = c(rep(1, nrow(keys)), rep(1.8, nb)))
}

# Room above the panels for the title, the subtitle and the legend, however many rows it takes.
.head_inches <- function(spec) {
  line <- graphics::par("csi") / graphics::par("cex")
  labels <- .base_key(spec)$labels
  wide <- sum(0.46 * nchar(labels) + 3.6) * 0.85 * line
  rows <- if (length(labels)) ceiling(wide / graphics::par("din")[1L]) else 0
  titles <- c(!is.null(spec$title), !is.null(spec$subtitle))
  line * (0.5 + 1.1 * rows + sum(c(1.3, 1.05)[titles]))
}

# The title and legend, across the top of the whole figure.
.draw_base_head <- function(spec, inches) {
  graphics::par(mfrow = c(1, 1), omi = c(0, 0, 0, 0))
  graphics::par(mai = c(0, 0, inches, 0), new = TRUE)
  graphics::plot.new()
  key <- .base_key(spec)
  if (length(key$labels)) {
    do.call(flood_key, c(key, list(main = spec$title, sub = spec$subtitle)))
  } else {
    flood_plot(0:1, 0:1, type = "n", main = spec$title, sub = spec$subtitle,
               axes = FALSE, ann = FALSE, grid = "none")
  }
}

# One row per legend entry, in the description's legend order.
.legend_keys <- function(spec) {
  keys <- spec$series[!duplicated(spec$series$label), c("label", "colour", "geom", "lty", "lwd")]
  keys <- keys[.shown(keys$label), ]
  if (!is.null(spec$legend)) keys <- keys[order(match(keys$label, spec$legend)), ]
  keys
}

#' @rdname flood_draw
#' @export
flood_ggplot <- function(spec) {
  .check_spec(spec, "flood_ggplot")
  s <- spec$series
  s$segment <- stats::ave(is.na(s$y), s$panel, s$label, FUN = cumsum)
  s <- s[is.finite(s$y) & (!grepl("y", spec$log %or% "") | s$y > 0), ]
  keys <- s[!duplicated(s$label), ]
  g <- ggplot2::ggplot()
  own <- length(unique(s$panel)) == 1L && .rain_panel(spec)
  if (own) {
    # Rain is panel 0, above the flow, and its depths run down from zero.
    g <- g + ggplot2::geom_rect(
      data = transform(spec$rain, panel = 0L),
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -depth, ymax = 0),
      fill = .role("rain"), colour = NA
    )
    # Kept as an empty element: with it gone, spec$rain would find rain_axis.
    spec["rain"] <- list(NULL)
  }
  if (!is.null(spec$bands)) {
    g <- g + ggplot2::geom_rect(
      data = spec$bands,
      ggplot2::aes(xmin = xmin, xmax = xmax, fill = label),
      ymin = -Inf, ymax = Inf
    ) + ggplot2::scale_fill_manual(values = stats::setNames(spec$bands$fill, spec$bands$label))
  }
  if (!is.null(spec$rain)) {
    g <- g + ggplot2::geom_rect(
      data = spec$rain,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = top - depth *
                     scale, ymax = top),
      fill = .role("rain"), colour = NA
    )
  }
  g <- .gg_series(g, s)
  if (!is.null(spec$hlines)) {
    g <- g + ggplot2::geom_hline(data = spec$hlines, ggplot2::aes(yintercept = y),
                                 colour = spec$hlines$colour, linetype = 2)
    named <- spec$hlines[nzchar(spec$hlines$label), ]
    if (nrow(named)) {
      g <- g + ggplot2::geom_text(data = named, ggplot2::aes(y = y, label = label), x = -Inf,
                                  hjust = -0.05, vjust = -0.4, size = 2.6,
                                  colour = named$colour)
    }
  }
  shown <- .legend_keys(spec)$label
  # Both scales get the same limits and breaks, so their legends merge into one.
  g <- g + ggplot2::scale_colour_manual(values = stats::setNames(keys$colour, keys$label),
                                        breaks = shown, limits = keys$label)
  # The same breaks as the colour scale, so the two legends merge; none at all for a plot of
  # points only, which has no line types to map.
  if (any(keys$geom %in% c("line", "step"))) {
    g <- g + ggplot2::scale_linetype_manual(values = stats::setNames(keys$lty, keys$label),
                                            breaks = shown, limits = keys$label)
  }
  g <- if (own) .gg_rain_above(g, spec) else .gg_scales(g, spec)
  if (!is.null(spec$ylim) || !is.null(spec$xlim)) {
    g <- g + ggplot2::coord_cartesian(xlim = spec$xlim, ylim = spec$ylim)
  }
  g <- g + ggplot2::labs(x = spec$xlab, y = if (own) NULL else spec$ylab, title = spec$title,
                         subtitle = spec$subtitle) + theme_flood()
  if (own) g + .rain_above_theme() else g
}

# Rain in its own panel above the flow. The panels' strips, set on the left, stand in for the two
# axis titles.
.gg_rain_above <- function(g, spec) {
  titles <- c("0" = "Rain (mm)", "1" = spec$ylab)
  g + ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1L, scales = "free_y",
                          strip.position = "left", labeller = ggplot2::as_labeller(titles)) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::scale_y_continuous(labels = function(v) .plain_number(abs(v)),
                                expand = ggplot2::expansion(mult = c(0, 0.04)))
}

.rain_above_theme <- function() {
  side <- ggplot2::element_text(angle = 90, face = "plain", colour = .role("soft"), hjust = 0.5,
                                size = ggplot2::rel(1.05))
  ggplot2::theme(strip.placement = "outside", strip.text.y.left = side,
                 panel.heights = ggplot2::unit(c(1, 2.8), "null"))
}

# Each label is its own layer, added in row order, so the stacking matches base R.
.gg_series <- function(g, s) {
  for (label in unique(s$label)) {
    one <- s[s$label == label, ]
    if (one$geom[1] %in% c("point", "open")) {
      g <- g + ggplot2::geom_point(data = one, ggplot2::aes(x, y, colour = label),
                                   size = 0.5 * one$lwd[1],
                                   shape = if (one$geom[1] == "open") 1 else 16)
    } else {
      g <- g + ggplot2::geom_line(
        data = one,
        ggplot2::aes(x, y, colour = label, linetype = label,
                     group = interaction(segment, panel)),
        linewidth = 0.4 * one$lwd[1]
      )
    }
  }
  g
}

.gg_scales <- function(g, spec) {
  panels <- unique(spec$series$panel)
  log_x <- grepl("x", spec$log %or% "")
  log_y <- grepl("y", spec$log %or% "")
  if (log_x) g <- g + ggplot2::scale_x_log10(labels = .plain_number)
  if (!is.null(spec$xticks)) {
    g <- g + ggplot2::scale_x_continuous(breaks = spec$xticks$at, labels = spec$xticks$labels)
  }
  if (length(panels) > 1L) {
    titles <- stats::setNames(spec$panels$title, spec$panels$panel)
    g <- g + ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free",
                                 ncol = spec$ncol %or% 2L,
                                 labeller = ggplot2::as_labeller(titles))
    if (log_y) g <- g + ggplot2::scale_y_log10(labels = .plain_number)
    return(g)
  }
  if (log_y) return(g + ggplot2::scale_y_log10(labels = .plain_number))
  .gg_linear_y(g, spec)
}

# A linear y axis: named positions if given; otherwise flows start at zero, as in base R, and
# scores and errors get a margin below.
.gg_linear_y <- function(g, spec) {
  if (!is.null(spec$yticks)) {
    return(g + ggplot2::scale_y_continuous(breaks = spec$yticks$at,
                                           labels = spec$yticks$labels))
  }
  y <- spec$series$y[is.finite(spec$series$y)]
  floor <- !isFALSE(spec$zero) && length(y) && min(y) >= 0
  if (floor) g <- g + ggplot2::expand_limits(y = 0)
  below <- if (floor) 0 else 0.04
  g + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(below, 0.04)))
}

# Helpers ----------------------------------------------------------------------

# A default for an element left out.
`%or%` <- function(a, b) if (is.null(a)) b else a

.check_spec <- function(spec, who) {
  columns <- names(flood_layer(0, 0, "", ""))
  s <- if (is.list(spec)) spec$series
  if (!is.data.frame(s) || !all(columns %in% names(s))) {
    stop(who, "(): `spec` must be a list whose `series` holds rows from flood_layer().",
         call. = FALSE)
  }
}
