# ============================================================
# Tool:         palette.R
# Description:  Every colour the package uses, by what it means, and flood_colours() for others
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-12-27
# Tier:         1 (Experimental)
# Inputs:       Colour names
# Outputs:      Named character vectors of hex colours
# Dependencies: None
# ============================================================

# The hues are the Okabe-Ito set, which stays distinct with any colour vision. No other file
# holds a hex colour: a test checks that.

.FLOOD_ROLES <- c(
  observed    = "#000000",
  simulated   = "#0072B2",
  rain        = "#56B4E9",
  alternative = "#D55E00",
  threshold   = "#CC79A7",
  reference   = "#8C8C8C",
  band_inner  = "#8FBFDD",
  band_outer  = "#CFE3F0",
  ink         = "#1F1F1F",
  soft        = "#5A5A5A",
  rule        = "#E5E5E5",
  pale        = "#CFCFCF",
  paper       = "#FFFFFF"
)

# Groups take these in order. Orange and sky blue are pale on white, so they come late.
.FLOOD_DISCRETE <- c(blue = "#0072B2", vermillion = "#D55E00", green = "#009E73",
                     orange = "#E69F00", purple = "#CC79A7", sky = "#56B4E9")

# Low to high in one blue, for tiles and maps.
.FLOOD_LOW  <- "#EAF3F9"
.FLOOD_HIGH <- "#0072B2"

.QC_LABELS <- c("1" = "Good", "2" = "Estimated", "3" = "Suspect",
                "4" = "Rejected", "5" = "No data", "6" = "Below detection")

# Good readings are the background, so they stay plain and the exceptions take the colour.
.QC_COLOURS <- c("1" = "#1F1F1F", "2" = "#E69F00", "3" = "#D55E00",
                 "4" = "#CC79A7", "5" = "#5A5A5A", "6" = "#56B4E9")
.QC_FILLS   <- replace(.QC_COLOURS, "1", "#CFCFCF")
.QC_SHAPES  <- c("1" = 16L, "2" = 16L, "3" = 17L, "4" = 4L, "5" = 1L, "6" = 6L)

# Blue to orange through grey, so good and bad differ with any colour vision.
.CONDITION_COLOURS <- c(
  "Good"               = "#0072B2",
  "Satisfactory"       = "#4F9FD0",
  "Requires Attention" = "#C4C4C4",
  "Poor"               = "#E89A66",
  "Critical"           = "#D55E00"
)

.TIER_COLOURS <- c("Tier 3" = "#0072B2", "Tier 2" = "#4F9FD0", "Tier 1" = "#8C8C8C")

#' The colours of the Flode chart style
#'
#' Each colour has one meaning, the same in every chart: observed values are black and the
#' model is blue. Use these in a chart of your own so that it matches the rest.
#'
#' @param which Names of the colours wanted, or `NULL` (the default) for all of them:
#'   * `observed`, `simulated` and `rain`, for the series
#'   * `alternative`, for a second model or method, or a value below zero
#'   * `threshold`, for a warning level or a pass mark
#'   * `reference`, for the case to beat, a one-to-one line or raw data
#'   * `band_inner` and `band_outer`, for ranges about the simulated line
#'   * `ink`, `soft`, `rule`, `pale` and `paper`, for text, quiet text, gridlines, plain bars
#'     and the background
#'
#' @return A named character vector of hex colours.
#'
#' @examples
#' flood_colours(c("observed", "simulated"))
#'
#' library(ggplot2)
#' d <- data.frame(hour = 1:24, flow = 5 + sin(1:24 / 4))
#' ggplot(d, aes(hour, flow)) +
#'   geom_line(colour = flood_colours("simulated")) +
#'   theme_flood()
#'
#' @export
flood_colours <- function(which = NULL) {
  if (is.null(which)) return(.FLOOD_ROLES)
  unknown <- setdiff(which, names(.FLOOD_ROLES))
  if (length(unknown)) {
    stop("flood_colours(): no colour called ", paste(unknown, collapse = ", "),
         ". Choose from ", paste(names(.FLOOD_ROLES), collapse = ", "), ".", call. = FALSE)
  }
  .FLOOD_ROLES[which]
}

#' Colours for groups with no meaning of their own
#'
#' The colours [scale_colour_flood()] uses, in the same order, for charts drawn without ggplot2
#' and for picking one out by name. Use them for series of equal standing, such as gauges or
#' methods. Anything [flood_colours()] has a meaning for takes that colour instead.
#'
#' @param n How many colours, from 1 to 6. Beyond six they become hard to tell apart, so split
#'   the chart into panels.
#'
#' @return A named character vector of hex colours.
#'
#' @examples
#' flood_palette(3)
#' flood_palette()[["orange"]]
#'
#' @export
flood_palette <- function(n = length(.FLOOD_DISCRETE)) {
  if (!is.numeric(n) || length(n) != 1L || !n %in% seq_along(.FLOOD_DISCRETE)) {
    stop("flood_palette(): `n` must be a whole number from 1 to ", length(.FLOOD_DISCRETE),
         ". For more groups, split the chart into panels.", call. = FALSE)
  }
  .FLOOD_DISCRETE[seq_len(n)]
}

# One role's colour, without its name, for a fixed aesthetic.
.role <- function(which) unname(.FLOOD_ROLES[which])
