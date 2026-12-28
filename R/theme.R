# ============================================================
# Tool:         theme.R
# Description:  FlodeTheme S7 class and theme_flood() ggplot2 theme
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-04-07
# Tier:         1 (Experimental)
# Inputs:       Numeric base_size, character base_family, logical grid flags
# Outputs:      ggplot2 theme objects; FlodeTheme S7 objects
# Dependencies: ggplot2, S7
# ============================================================

#' FlodeTheme S7 class
#'
#' Typed configuration object for the reach.viz theme system. Holds palette
#' and sizing settings. `theme_flood()` does not read it: pass its sizes across.
#' Use `flode_theme()` as the constructor rather than calling `new_object()`
#' directly.
#'
#' @param base_size   Base font size in points. Default 11.
#' @param base_family Base font family. Default "" (R default sans-serif).
#' @param palette_name One of `"flood"` (full EA palette) or `"minimal"`
#'   (monochrome with accent).
#' @param show_grid   Whether to include major gridlines. Default `TRUE`.
#'
#' @export
FlodeTheme <- S7::new_class(
  "FlodeTheme",
  properties = list(
    base_size    = S7::class_numeric,
    base_family  = S7::class_character,
    palette_name = S7::class_character,
    show_grid    = S7::class_logical
  ),
  validator = function(self) {
    if (!self@palette_name %in% c("flood", "minimal")) {
      "`palette_name` must be \"flood\" or \"minimal\""
    }
  }
)

#' Construct a FlodeTheme configuration object
#'
#' @param base_size   Base font size in points. Default `11`.
#' @param base_family Base font family string. Default `""`.
#' @param palette     One of `"flood"` or `"minimal"`. Default `"flood"`.
#' @param show_grid   Include major gridlines. Default `TRUE`.
#'
#' @return A `FlodeTheme` S7 object.
#'
#' @examples
#' ft <- flode_theme()
#' ft@palette_name
#'
#' @export
flode_theme <- function(base_size    = 11,
                        base_family  = "",
                        palette      = "flood",
                        show_grid    = TRUE) {
  FlodeTheme(
    base_size    = base_size,
    base_family  = base_family,
    palette_name = palette,
    show_grid    = show_grid
  )
}

# A handle for print(), which this package does not own. The method is registered against it, never
# against print() itself: that would leave an altered copy of print() in the package.
.s7_print <- S7::new_external_generic("base", "print", "x")

S7::method(.s7_print, FlodeTheme) <- function(x, ...) {
  cat("<FlodeTheme>\n")
  cat("  palette   :", x@palette_name, "\n")
  cat("  base_size :", x@base_size, "\n")
  cat("  show_grid :", x@show_grid, "\n")
  invisible(x)
}

# Main theme -------------------------------------------------------------------

#' The Flode chart theme
#'
#' One look for every Flode chart: a white page, gridlines only where they help, the title and
#' legend at the top left, and quiet axes. Every size follows from `base_size`, so set that and
#' nothing else: about 16 for a slide, 11 for a page and 8 for half a page.
#'
#' The theme hides legend titles, so say what a legend shows in the subtitle if its labels do not.
#'
#' @param base_size   Base font size in points. Default `11`.
#' @param base_family Base font family. Default `""`.
#' @param grid        Which gridlines to show. One of `"y"` (the default), `"x"`, `"xy"` or
#'   `"none"`.
#'
#' @return A `ggplot2::theme` object.
#'
#' @seealso [flood_colours()] for the colours that go with it.
#'
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_flood()
#'
#' @export
theme_flood <- function(base_size = 11, base_family = "", grid = "y") {
  if (!is.character(grid) || length(grid) != 1L || !grid %in% c("y", "x", "xy", "none")) {
    stop("theme_flood(): `grid` must be \"y\", \"x\", \"xy\" or \"none\".", call. = FALSE)
  }
  rel  <- ggplot2::rel
  text <- ggplot2::element_text
  line <- ggplot2::element_line
  none <- ggplot2::element_blank()
  page <- ggplot2::element_rect(fill = .role("paper"), colour = NA)
  soft <- .role("soft")
  axis <- .role("reference")
  grid_line <- function(on) if (on) line(colour = .role("rule"), linewidth = 0.35) else none

  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = text(colour = .role("ink")),
      plot.background  = page,
      panel.background = page,

      panel.grid.minor   = none,
      panel.grid.major.x = grid_line(grid %in% c("xy", "x")),
      panel.grid.major.y = grid_line(grid %in% c("xy", "y")),

      axis.title   = text(colour = soft, size = rel(0.92)),
      axis.text    = text(colour = soft),
      axis.line.x  = line(colour = axis, linewidth = 0.4),
      axis.ticks.x = line(colour = axis, linewidth = 0.3),

      legend.position      = "top",
      legend.justification = "left",
      legend.location      = "plot",
      legend.title         = none,
      legend.key.height    = ggplot2::unit(0.9, "lines"),
      legend.key.width     = ggplot2::unit(1.6, "lines"),
      legend.margin        = ggplot2::margin(0, 0, 0, 0),

      plot.title            = text(face = "bold", size = rel(1.15)),
      plot.title.position   = "plot",
      plot.subtitle         = text(colour = soft, margin = ggplot2::margin(b = 6)),
      plot.caption          = text(colour = soft, hjust = 0, size = rel(0.8)),
      plot.caption.position = "plot",
      plot.margin           = ggplot2::margin(8, 12, 6, 8),

      strip.text = text(hjust = 0, face = "bold", colour = .role("ink"))
    )
}
