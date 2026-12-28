# Extracted from test-describe-chart.R:23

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
l <- flood_layer(1:3, 4:6, "A", "red", geom = "point", panel = 2L)
expect_equal(l$x, 1:3)
expect_equal(l$y, 4:6)
expect_equal(l$panel, rep(2L, 3))
expect_equal(unique(l$geom), "point")
expect_equal(nrow(flood_layer(numeric(0), numeric(0), "A", "red")), 0L)
