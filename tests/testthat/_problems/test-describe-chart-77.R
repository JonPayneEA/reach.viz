# Extracted from test-describe-chart.R:77

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "reach.viz", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
described <- function(...) {
  at <- 1:10
  utils::modifyList(list(
    series = rbind(
      flood_layer(at, at^2, "Observed", flood_colours("observed")),
      flood_layer(at, 2 * at, "Simulated", flood_colours("simulated"), geom = "step"),
      flood_layer(at, at, "Left out", flood_colours("reference"), geom = "open"),
      flood_layer(at, at, ".quiet", flood_colours("rule"), geom = "point")
    ),
    title = "Title", subtitle = "Subtitle", xlab = "Across", ylab = "Up"
  ), list(...))
}

# test -------------------------------------------------------------------------
quiet_device()
rain <- data.frame(panel = 1L, xmin = 1:3, xmax = 2:4, depth = 1:3, top = 145, scale = 10)
specs <- list(
    log = described(log = "xy"),
    bands = described(bands = data.frame(panel = 1L, xmin = 2, xmax = 4, label = "Window",
                                         fill = flood_colours("pale"))),
    hlines = described(hlines = data.frame(panel = 1L, y = c(20, 40), label = c("Alert", ""),
                                           colour = flood_colours()[["threshold"]])),
    ticks = described(xticks = list(at = 1:2, labels = c("a", "b")),
                      yticks = list(at = c(0, 50), labels = c("low", "high"))),
    rain = described(rain = rain),
    panels = described(
      series = rbind(flood_layer(1:3, 1:3, "A", flood_colours("simulated")),
                     flood_layer(1:3, 3:1, "A", flood_colours("simulated"), panel = 2L)),
      panels = data.frame(panel = 1:2, title = c("One", "Two"))
    )
  )
