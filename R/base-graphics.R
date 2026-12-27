# ============================================================
# Tool:         base-graphics.R
# Description:  The Flode chart style for charts drawn in base R
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-12-27
# Tier:         1 (Experimental)
# Inputs:       The arguments of plot(), barplot() and legend()
# Outputs:      Drawing on the current device
# Dependencies: graphics
# ============================================================

#' The Flode chart style in base R
#'
#' The same look as [theme_flood()], for charts drawn with base graphics: a bold title and the
#' legend at the top left, pale gridlines behind the data, and no box.
#'
#' * `flood_plot()` stands in for [graphics::plot()]
#' * `flood_bars()` stands in for [graphics::barplot()]
#' * `flood_key()` draws the legend above the plot, with the title above that. Give a chart's
#'   title to `flood_key()` when it has a legend, and to `flood_plot()` when it has none.
#' * `flood_rain()` draws rain hanging from the top of a panel of its own, to sit above flow
#' * `flood_par()` sets margins and text for the figure, and returns the old settings
#'
#' @param x,y What to plot, as in [graphics::plot()].
#' @param height Bar heights, as in [graphics::barplot()].
#' @param main The title.
#' @param sub A quieter line under the title.
#' @param grid Gridlines: `"y"`, `"x"`, `"xy"` or `"none"`. By default they cross the bars in
#'   `flood_bars()`.
#' @param horiz `TRUE` to run the bars across the page.
#' @param labels What each entry in the legend says.
#' @param col,lty,lwd,pch,pt.cex One for each entry, or one for all of them, as in
#'   [graphics::legend()]. A `pch` of 15 with a `pt.cex` of 2 suits bars and shaded ranges.
#' @param cex Text size in the legend.
#' @param xmin,xmax Where each bar of rain starts and ends.
#' @param depth Rain in each bar. Missing depths are not drawn.
#' @param xlim The range across, the same as the flow below.
#' @param ylab The axis title.
#' @param mar Margins in lines: bottom, left, top, right. The default leaves room for a title
#'   and a legend of one row.
#' @param ... Further arguments to the function underneath: [graphics::plot()],
#'   [graphics::barplot()], [graphics::legend()] or [graphics::par()].
#'
#' @return `flood_par()` returns the old settings and `flood_bars()` the middle of each bar.
#'   The others return nothing. All are invisible.
#'
#' @examples
#' hour <- 1:48
#' rain <- c(rep(0, 6), 1, 3, 6, 4, 2, 1, rep(0, 36))
#' flow <- 2 + as.numeric(stats::filter(rain, 0.9, method = "recursive"))
#'
#' old <- flood_par()
#' graphics::layout(matrix(1:2), heights = c(1, 2.6))
#' flood_rain(hour - 1, hour, rain, main = "A made-up flood")
#' flood_par(mar = c(3.6, 4.4, 1.8, 1))
#' flood_plot(hour, flow, type = "l", lwd = 2, col = flood_colours("simulated"),
#'            xlab = "Hours", ylab = "Flow (m3/s)", ylim = c(0, max(flow)))
#' flood_key("Simulated", col = flood_colours("simulated"), lty = 1)
#' graphics::layout(1)
#' graphics::par(old)
#'
#' @name flood_base
NULL

#' @rdname flood_base
#' @export
flood_par <- function(mar = c(3.8, 4.4, 3.4, 1), ...) {
  invisible(graphics::par(
    mar = mar, mgp = c(2.5, 0.6, 0), tcl = -0.25, las = 1, bty = "n",
    cex.axis = 0.85, cex.lab = 0.9, col.axis = .role("soft"), col.lab = .role("soft"), ...
  ))
}

#' @rdname flood_base
#' @export
flood_plot <- function(x, y = NULL, ..., main = NULL, sub = NULL, grid = "y") {
  .check_grid(grid, "flood_plot")
  args <- list(...)
  axis <- c(x = !identical(args$xaxt, "n"), y = !identical(args$yaxt, "n"))
  if (isFALSE(args$axes)) axis[] <- FALSE
  args[c("xaxt", "yaxt", "axes")] <- NULL
  type <- args$type
  col  <- args$col
  args$type <- "n"
  # A type of "n" sets the axes up without drawing, so the gridlines go under the data.
  do.call(graphics::plot, c(list(x, y), .frame_args(args), list(xaxt = "n", yaxt = "n")))
  .draw_grid(grid)
  if (axis[["x"]]) .draw_axis(1, x)
  if (axis[["y"]]) .draw_axis(2)
  if (!identical(type, "n")) .draw_data(x, y, if (is.null(type)) "p" else type, args, col)
  .draw_title(main, sub)
  invisible(NULL)
}

#' @rdname flood_base
#' @export
flood_bars <- function(height, ..., main = NULL, sub = NULL,
                       grid = if (horiz) "x" else "y", horiz = FALSE) {
  .check_grid(grid, "flood_bars")
  args <- list(...)
  args[c("height", "horiz", "main", "axes")] <- list(height, horiz, "", FALSE)
  if (is.null(args$border)) args$border <- NA
  if (is.null(args$col))    args$col    <- .role("simulated")
  blank <- args
  blank$col <- NA
  blank[c("density", "legend.text", "args.legend")] <- NULL
  do.call(graphics::barplot, blank)
  .draw_grid(grid)
  # Names and axis titles are drawn already.
  again <- args[setdiff(names(args), c("xlab", "ylab", "xlim", "ylim"))]
  again[c("add", "axisnames")] <- list(TRUE, FALSE)
  middle <- do.call(graphics::barplot, again)
  value  <- if (horiz) 1 else 2
  graphics::axis(value, lwd = 0, las = 1, col.axis = .role("soft"))
  usr <- graphics::par("usr")
  if (horiz) graphics::abline(v = 0, col = .role("reference")) else
    graphics::segments(usr[1L], 0, usr[2L], 0, col = .role("reference"))
  .draw_title(main, sub)
  invisible(middle)
}

#' @rdname flood_base
#' @export
flood_key <- function(labels, col = .role("ink"), lty = NA, lwd = 2, pch = NA, pt.cex = 1,
                      main = NULL, sub = NULL, cex = 0.85, ...) {
  n    <- length(labels)
  size <- function(v) rep_len(v, n)
  draw <- function(columns, plot, y = 0) {
    graphics::legend(
      .left_edge(), y, legend = paste0(labels, "   "), col = size(col), lty = size(lty),
      lwd = size(lwd), pch = size(pch), pt.cex = size(pt.cex), ncol = columns, text.width = NA, xjust = 0,
      yjust = 0, bty = "n", cex = cex, text.col = .role("ink"), xpd = NA, plot = plot,
      x.intersp = 0.7, seg.len = 1.6, ...
    )
  }
  # As many to a row as the figure has room for.
  top     <- .user_y(1)
  room    <- diff(graphics::par("fig")[1:2]) * graphics::par("din")[1L]
  columns <- n
  inches  <- function(box) {
    diff(graphics::grconvertX(c(box$rect$left, box$rect$left + box$rect$w), "user", "inches"))
  }
  # On a log axis legend() gives its width in powers of ten.
  if (graphics::par("xlog")) {
    inches <- function(box) box$rect$w / diff(graphics::par("usr")[1:2]) * graphics::par("pin")[1L]
  }
  while (columns > 1L && inches(draw(columns, FALSE, top)) > room) columns <- columns - 1L
  draw(columns, TRUE, top)
  .draw_title(main, sub, above = ceiling(n / columns) * cex * 1.25)
  invisible(NULL)
}

#' @rdname flood_base
#' @export
flood_rain <- function(xmin, xmax, depth, xlim = NULL, ylab = "Rain (mm)", main = NULL,
                       sub = NULL, mar = c(0.4, 4.4, 2.4, 1), ...) {
  flood_par(mar = mar)
  keep <- is.finite(depth) & depth > 0
  most <- if (any(keep)) max(depth[keep]) else 1
  if (is.null(xlim)) xlim <- c(min(xmin), max(xmax))
  ticks <- pretty(c(0, most), 3)
  flood_plot(xlim, c(0, most), type = "n", ylim = c(most * 1.05, 0), xlab = "", ylab = ylab,
             xaxt = "n", yaxt = "n", main = main, sub = sub, grid = "none", ...)
  ticks <- ticks[ticks <= most * 1.05]
  graphics::abline(h = ticks, col = .role("rule"))
  graphics::axis(2, at = ticks, lwd = 0, las = 1)
  if (any(keep)) {
    from <- xmin[keep]
    to <- xmax[keep]
    d <- depth[keep]
    # A bar thinner than a line would fade into the paper and lose its peak, so it is a line.
    thin <- to - from < graphics::xinch(1 / 96)
    if (any(!thin)) {
      graphics::rect(from[!thin], 0, to[!thin], d[!thin], col = .role("rain"), border = NA)
    }
    if (any(thin)) {
      middle <- (from + (to - from) / 2)[thin]
      graphics::segments(middle, 0, middle, d[thin], col = .role("rain"), lwd = 1, lend = "butt")
    }
  }
  invisible(NULL)
}

# Helpers ----------------------------------------------------------------------

.check_grid <- function(grid, who) {
  if (!is.character(grid) || length(grid) != 1L || !grid %in% c("y", "x", "xy", "none")) {
    stop(who, "(): `grid` must be \"y\", \"x\", \"xy\" or \"none\".", call. = FALSE)
  }
}

# The arguments that set up the axes, without those that only draw data.
.frame_args <- function(args) {
  args <- args[setdiff(names(args), c("col", "pch", "cex", "lwd", "lty", "bg"))]
  args$main <- ""
  args$bty  <- "n"
  for (side in c("col.lab", "col.axis")) {
    if (is.null(args[[side]])) args[[side]] <- .role("soft")
  }
  args
}

.draw_data <- function(x, y, type, args, col) {
  if (length(x) == 1L && is.na(x)) return(invisible())
  one <- args[intersect(names(args), c("pch", "cex", "lwd", "lty", "bg"))]
  if (is.null(col)) col <- .role("simulated")
  do.call(graphics::points, c(list(x, y, type = type, col = col), one))
}

.draw_grid <- function(grid) {
  if (grid %in% c("y", "xy")) graphics::abline(h = graphics::axTicks(2), col = .role("rule"))
  if (grid %in% c("x", "xy")) graphics::abline(v = graphics::axTicks(1), col = .role("rule"))
}

# The axis along the foot has a line; the one up the side has only its numbers.
.draw_axis <- function(side, x = NULL) {
  soft <- .role("soft")
  line <- .role("reference")
  if (side == 1L) {
    ends <- graphics::par("usr")[1:2]
    if (graphics::par("xlog")) ends <- 10^ends
    graphics::axis(1, at = ends, labels = FALSE, lwd.ticks = 0, col = line)
    if (inherits(x, "POSIXt")) {
      return(graphics::axis.POSIXct(1, x, col = line, col.axis = soft))
    }
    if (inherits(x, "Date")) return(graphics::axis.Date(1, x, col = line, col.axis = soft))
  }
  at    <- graphics::axTicks(side)
  drawn <- if (side == 1L) list(col = line) else list(lwd = 0, las = 1)
  do.call(graphics::axis, c(list(side, at = at, labels = .plain_number(at), col.axis = soft),
                            drawn))
}

# 0.01, 1 and 1,000, never 1e-02.
.plain_number <- function(x) {
  format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE, big.mark = ",")
}

# The left edge of the figure and a height within the plot (1 is its top), in user units.
.left_edge <- function() graphics::grconvertX(0.012, "nfc", "user")
.user_y    <- function(share) graphics::grconvertY(share, "npc", "user")

.draw_title <- function(main, sub = NULL, above = 0) {
  has <- function(text) !is.null(text) && any(nzchar(text))
  put <- function(text, line, ...) {
    graphics::mtext(text, side = 3, line = line, at = .left_edge(), adj = 0, xpd = NA, ...)
  }
  size <- graphics::par("cex")
  if (has(sub)) {
    put(sub, above + 0.35, cex = 0.8 * size, col = .role("soft"))
    above <- above + 1.05
  }
  if (has(main)) put(main, above + 0.45, cex = 1.05 * size, font = 2, col = .role("ink"))
  invisible(NULL)
}
