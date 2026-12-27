# ============================================================
# Tool:         scales.R
# Description:  Colour and fill scales for QC flags, condition ratings, tier
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-04-07
# Tier:         1 (Experimental)
# Inputs:       Called as ggplot2 scale layers
# Outputs:      ggplot2 Scale objects
# Dependencies: ggplot2, scales
# ============================================================

# QC flag scales ---------------------------------------------------------------

# Flags reach a chart as codes ("1"), as labels ("Good") or as both ("1 Good"). Any of them finds
# its value.
.qc_values <- function(values) {
  labels <- unname(.QC_LABELS)
  codes  <- names(.QC_LABELS)
  c(values, stats::setNames(values, labels),
    stats::setNames(values, paste(codes, labels)))
}

.qc_names <- function(breaks) {
  unname(.qc_values(.QC_LABELS)[as.character(breaks)])
}

#' Colour, fill and shape scales for QC flags (1 to 6)
#'
#' Good readings stay plain, dark as a line and pale grey as a bar, and only the exceptions take
#' colour. Each flag has its own shape too, so points can be told apart without colour. The
#' scales take the codes of the Bronze and Silver schema, their labels, or both (`"3"`,
#' `"Suspect"` or `"3 Suspect"`).
#'
#' @param na.value Colour for NA values. Default grey.
#' @param name    Legend title. [theme_flood()] hides it. Default `"QC flag"`.
#' @param ...     Additional arguments passed to ggplot2's manual scale, such as
#'   [ggplot2::scale_colour_manual()].
#'
#' @return A ggplot2 scale object.
#'
#' @examples
#' library(ggplot2)
#' library(data.table)
#' dt <- data.table(
#'   t    = seq.POSIXt(Sys.time(), by = "hour", length.out = 10),
#'   val  = runif(10, 0, 5),
#'   flag = sample(1:4, 10, replace = TRUE)
#' )
#' ggplot(dt, aes(t, val, colour = factor(flag), shape = factor(flag))) +
#'   geom_point() +
#'   scale_colour_qc() +
#'   scale_shape_qc()
#'
#' @export
scale_colour_qc <- function(na.value = "grey55", name = "QC flag", ...) {
  ggplot2::scale_colour_manual(
    values   = .qc_values(.QC_COLOURS),
    labels   = .qc_names,
    na.value = na.value,
    name     = name,
    ...
  )
}

#' @rdname scale_colour_qc
#' @export
scale_fill_qc <- function(na.value = "grey55", name = "QC flag", ...) {
  ggplot2::scale_fill_manual(
    values   = .qc_values(.QC_FILLS),
    labels   = .qc_names,
    na.value = na.value,
    name     = name,
    ...
  )
}

#' @rdname scale_colour_qc
#' @export
scale_shape_qc <- function(name = "QC flag", ...) {
  ggplot2::scale_shape_manual(values = .qc_values(.QC_SHAPES), labels = .qc_names, name = name,
                              ...)
}

# Condition rating scales ------------------------------------------------------

.CONDITION_LEVELS <- names(.CONDITION_COLOURS)

# The ratings in the data, best first, so the legend holds no empty keys.
.condition_limits <- function(x) intersect(.CONDITION_LEVELS, x)

#' Colour scale for model condition ratings
#'
#' Maps the five condition ratings to colours from blue (Good) through grey to orange
#' (Critical), which read with any colour vision, unlike green to red. The legend lists the
#' ratings in the data, best first.
#'
#' @param na.value Colour for NA values.
#' @param name    Legend title. Default `"Condition"`.
#' @param ...     Additional arguments passed to [ggplot2::scale_colour_manual()].
#'
#' @return A ggplot2 scale object.
#'
#' @examples
#' library(ggplot2)
#' library(data.table)
#' dt <- data.table(
#'   model  = paste0("M", 1:5),
#'   score  = c(9, 7, 5, 3, 1),
#'   rating = c("Good", "Satisfactory", "Requires Attention", "Poor", "Critical")
#' )
#' ggplot(dt, aes(model, score, colour = rating)) +
#'   geom_point(size = 4) +
#'   scale_colour_condition()
#'
#' @export
scale_colour_condition <- function(na.value = "grey55", name = "Condition", ...) {
  ggplot2::scale_colour_manual(
    values = .CONDITION_COLOURS,
    limits = .condition_limits,
    name   = name,
    na.value = na.value,
    ...
  )
}

#' @rdname scale_colour_condition
#' @export
scale_fill_condition <- function(na.value = "grey55", name = "Condition", ...) {
  ggplot2::scale_fill_manual(
    values = .CONDITION_COLOURS,
    limits = .condition_limits,
    name   = name,
    na.value = na.value,
    ...
  )
}

# Tier scales ------------------------------------------------------------------

#' Colour scale for asset tiers
#'
#' Maps Tier 3 (Operational), Tier 2 (Analytical), and Tier 1 (Experimental)
#' to blue, pale blue and grey. Tier 3 takes the strongest colour, as the operational tier.
#'
#' @param name    Legend title. Default `"Tier"`.
#' @param ...     Additional arguments passed to [ggplot2::scale_colour_manual()].
#' @return A ggplot2 scale object.
#' @export
scale_colour_tier <- function(name = "Tier", ...) {
  ggplot2::scale_colour_manual(values = .TIER_COLOURS, name = name, ...)
}

#' @rdname scale_colour_tier
#' @export
scale_fill_tier <- function(name = "Tier", ...) {
  ggplot2::scale_fill_manual(values = .TIER_COLOURS, name = name, ...)
}

# Groups -----------------------------------------------------------------------

#' Colour and fill scales for groups
#'
#' Six colours in a fixed order, for gauges, sites, methods and other groups with no colour of
#' their own. With more than six groups, use facets instead: ggplot2 stops with an error.
#'
#' @param name    Legend title. Default `"Group"`.
#' @param ...     Additional arguments passed to [ggplot2::scale_colour_manual()].
#' @return A ggplot2 scale object.
#' @export
scale_colour_flood <- function(name = "Group", ...) {
  ggplot2::scale_colour_manual(values = unname(.FLOOD_DISCRETE), name = name, ...)
}

#' @rdname scale_colour_flood
#' @export
scale_fill_flood <- function(name = "Group", ...) {
  ggplot2::scale_fill_manual(values = unname(.FLOOD_DISCRETE), name = name, ...)
}
