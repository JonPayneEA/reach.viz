# ============================================================
# Tool:         plot-condition.R
# Description:  Model condition assessment visualisation: factor radar chart
#               and condition register overview
# Flode Module: reach.viz
# Author:       Jonathan Payne
# Created:      2026-04-07
# Tier:         1 (Experimental)
# Inputs:       data.table with condition factor scores or register entries
# Outputs:      ggplot2 objects
# Dependencies: ggplot2, data.table
# ============================================================

# Standard factor order and display labels
.CONDITION_FACTORS <- c(
  "data_currency"        = "Data currency",
  "structural_integrity" = "Structural integrity",
  "calibration_currency" = "Calibration currency",
  "software_currency"    = "Software currency",
  "documentation"        = "Documentation"
)

#' Plot model condition factor scores as a radar chart
#'
#' Renders a polar-coordinate radar chart showing the five condition assessment
#' factors for one or more models. Each factor is scored 0–2 (Poor, Adequate,
#' Good). When multiple models are supplied, they are faceted.
#'
#' @param dt          A data.table in long format with one row per factor per
#'   model. Required columns: `model_id` (or the column named by `model_col`),
#'   `factor` (character, one of the five standard factor codes or labels), and
#'   `score` (integer 0–2).
#' @param model_col   Name of the model identifier column. Default `"model_id"`.
#' @param factor_col  Name of the factor column. Default `"factor"`.
#' @param score_col   Name of the score column. Default `"score"`.
#'
#' @return A `ggplot` object using `coord_polar()`.
#'
#' @details
#' Factor codes are automatically matched to display labels. If factor values
#' in `dt` do not match the standard codes, they are used as-is.
#'
#' The maximum polygon (score = 2 on all factors) is outlined in pale grey. The
#' actual model polygon is filled with the colour corresponding
#' to the model's overall condition rating.
#'
#' @examples
#' library(data.table)
#' source(system.file("examples", "data.R", package = "reach.viz"))
#' dt <- make_condition_dt()
#' plot_condition_factors(dt)
#' plot_condition_factors(dt[model_id == "FMP_EDEN_v3"])
#'
#' @export
plot_condition_factors <- function(dt,
                                   model_col  = "model_id",
                                   factor_col = "factor",
                                   score_col  = "score") {
  .check_dt(dt, c(model_col, factor_col, score_col))

  dt_plot <- data.table::copy(dt)

  # Map codes to display labels where possible
  dt_plot[, factor_label := {
    lbl <- .CONDITION_FACTORS[get(factor_col)]
    ifelse(is.na(lbl), get(factor_col), lbl)
  }]

  # Compute overall score per model for fill colour
  dt_scores <- dt_plot[, .(total_score = sum(get(score_col), na.rm = TRUE)),
                        by = .(model = get(model_col))]
  dt_scores[, rating := as.character(.score_to_rating(total_score))]
  dt_plot[, rating := dt_scores$rating[match(dt_plot[[model_col]], dt_scores$model)]]

  # The factors sit at 1 to n round the circle. Each outline ends with its first point again at
  # n + 1, which is the same place, so it closes.
  factor_levels <- unique(dt_plot[["factor_label"]])
  n_factors     <- length(factor_levels)
  dt_plot[, position := match(factor_label, factor_levels)]
  data.table::setorderv(dt_plot, c(model_col, "position"))
  dt_first  <- dt_plot[, .SD[1L], by = model_col]
  dt_first[, position := position + n_factors]
  dt_closed <- rbind(dt_plot, dt_first, use.names = TRUE)
  dt_ref    <- data.table::data.table(position = seq_len(n_factors + 1L), score = 2L)

  ggplot2::ggplot(dt_closed, ggplot2::aes(
    x     = position,
    y     = .data[[score_col]],
    group = .data[[model_col]]
  )) +
    ggplot2::geom_path(
      data        = dt_ref,
      ggplot2::aes(x = position, y = score, group = 1L),
      colour      = .role("pale"),
      linewidth   = 0.4,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = 0, ymax = .data[[score_col]], fill = rating),
      alpha  = 0.55,
      colour = NA
    ) +
    ggplot2::geom_path(
      ggplot2::aes(colour = rating),
      linewidth = 0.8
    ) +
    ggplot2::geom_point(
      ggplot2::aes(colour = rating),
      size = 2.5
    ) +
    scale_fill_condition(name = "Rating") +
    scale_colour_condition(name = "Rating") +
    ggplot2::scale_y_continuous(
      limits = c(0, 2),
      breaks = 0:2,
      labels = c("Poor", "Adequate", "Good")
    ) +
    ggplot2::scale_x_continuous(
      limits = c(1, n_factors + 1),
      breaks = seq_len(n_factors),
      labels = gsub(" ", "\n", factor_levels),
      expand = ggplot2::expansion(0)
    ) +
    ggplot2::coord_polar(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::facet_wrap(ggplot2::vars(.data[[model_col]])) +
    theme_flood(grid = "none") +
    ggplot2::theme(
      axis.text.x  = ggplot2::element_text(size = ggplot2::rel(0.75)),
      axis.text.y  = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      axis.line.x  = ggplot2::element_blank(),
      panel.spacing.x = ggplot2::unit(3, "lines")
    )
}

#' Plot the model condition register overview
#'
#' Draws a horizontal lollipop chart of all models in the register, sorted by
#' condition score (worst at the top). Point colour is the condition rating and point shape the
#' tier. Suspended and deprecated models are hollow.
#'
#' @param dt           A data.table with one row per model. Required columns:
#'   `model_id`, `condition_score` (integer 0–10), `condition_rating`
#'   (character), `tier` (character), and `status` (character).
#' @param model_col    Name of the model identifier column. Default `"model_id"`.
#' @param score_col    Name of the condition score column.
#'   Default `"condition_score"`.
#' @param rating_col   Name of the condition rating column.
#'   Default `"condition_rating"`.
#' @param tier_col     Name of the tier column. Default `"tier"`.
#' @param status_col   Name of the status column. Default `"status"`.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' library(data.table)
#' source(system.file("examples", "data.R", package = "reach.viz"))
#' dt <- make_register_dt()
#' plot_condition_register(dt)
#'
#' @export
plot_condition_register <- function(dt,
                                    model_col  = "model_id",
                                    score_col  = "condition_score",
                                    rating_col = "condition_rating",
                                    tier_col   = "tier",
                                    status_col = "status") {
  .check_dt(dt, c(model_col, score_col, rating_col, tier_col, status_col))

  dt_plot <- data.table::copy(dt)

  # Greyed-out aesthetics for non-active models
  dt_plot[, display_rating := data.table::fifelse(
    get(status_col) == "Active",
    get(rating_col),
    "Suspended or deprecated"
  )]
  dt_plot[, display_rating := factor(
    display_rating, levels = c(.CONDITION_LEVELS, "Suspended or deprecated")
  )]
  dt_plot[, model_ordered := stats::reorder(get(model_col), -get(score_col))]

  tier_shapes <- c("Tier 3" = 21L, "Tier 2" = 24L, "Tier 1" = 22L)

  rating_colours_ext <- c(
    .CONDITION_COLOURS,
    "Suspended or deprecated" = .role("paper")
  )

  p <- ggplot2::ggplot(dt_plot, ggplot2::aes(
    x     = .data[[score_col]],
    y     = model_ordered
  )) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = .data[[score_col]],
                   y = model_ordered, yend = model_ordered),
      colour = .role("pale"), linewidth = 0.6
    ) +
    ggplot2::geom_point(
      ggplot2::aes(fill = display_rating, shape = .data[[tier_col]]),
      colour = .role("ink"), size = 3.6, stroke = 0.4
    ) +
    ggplot2::scale_fill_manual(
      values = rating_colours_ext,
      name   = "Condition",
      guide  = ggplot2::guide_legend(order = 1L, override.aes = list(shape = 21L))
    ) +
    ggplot2::scale_shape_manual(
      values = tier_shapes,
      name   = "Tier",
      guide  = ggplot2::guide_legend(order = 2L)
    ) +
    ggplot2::scale_x_continuous(
      breaks = 0:10,
      limits = c(0, 10),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(x = "Condition score (out of 10)", y = NULL) +
    theme_flood(grid = "x") +
    ggplot2::theme(legend.box = "vertical", legend.box.just = "left",
                   legend.spacing.y = ggplot2::unit(0.2, "lines"))

  p
}
