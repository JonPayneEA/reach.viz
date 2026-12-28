# One description drawn in base R and in ggplot2. Pictures cannot be read back, so the base R half
# is checked by the axes it sets up and that every form draws.

described <- function(...) {
  at <- 1:10
  spec <- list(
    series = rbind(
      flood_layer(at, at^2, "Observed", flood_colours("observed")),
      flood_layer(at, 2 * at, "Simulated", flood_colours("simulated"), geom = "step"),
      flood_layer(at, at, "Left out", flood_colours("reference"), geom = "open"),
      flood_layer(at, at, ".quiet", flood_colours("rule"), geom = "point")
    ),
    title = "Title", subtitle = "Subtitle", xlab = "Across", ylab = "Up"
  )
  replace(spec, names(list(...)), list(...))
}

test_that("flood_layer() gives one row for each point", {
  l <- flood_layer(1:3, 4:6, "A", "red", geom = "point", panel = 2L)
  expect_equal(l$x, 1:3)
  expect_equal(l$y, 4:6)
  expect_equal(l$panel, rep(2L, 3))
  expect_equal(unique(l$geom), "point")
  expect_equal(nrow(flood_layer(numeric(0), numeric(0), "A", "red")), 0L)
})

# Guards: both halves draw the series given, in their colours, and a quiet label stays out of the
# legend
test_that("the two ways to draw agree on the series and the legend", {
  spec <- described()
  g <- flood_ggplot(spec)
  expect_equal(ggplot2::layer_data(g, 1)$y, (1:10)^2)
  expect_equal(unique(ggplot2::layer_data(g, 2)$colour), unname(flood_colours("simulated")))
  expect_equal(g$scales$get_scales("colour")$breaks, c("Observed", "Simulated", "Left out"))
  expect_equal(.base_key(spec)$labels, c("Observed", "Simulated", "Left out"))
  spec$legend <- c("Simulated", "Left out", "Observed")
  expect_equal(.base_key(spec)$labels, spec$legend)
})

test_that("flood_draw() returns the description and puts the device back", {
  quiet_device()
  before <- graphics::par("mar", "mfrow", "omi", "cex")
  spec <- described()
  expect_identical(flood_draw(spec), spec)
  expect_equal(graphics::par("mar", "mfrow", "omi", "cex"), before)
})

# Guards: a linear axis starts at zero unless told not to, and a log axis leaves out what it
# cannot show. The values run from 1 to 100.
test_that("the y range follows the description", {
  spec <- described()
  range_of <- function(spec, ...) {
    .base_ylim(utils::modifyList(spec, list(...)), spec$series, NULL, NULL)
  }
  expect_equal(range_of(spec), c(0, 100))
  expect_equal(range_of(spec, zero = FALSE), c(1, 100))
  expect_equal(range_of(spec, ylim = c(5, 6)), c(5, 6))
  spec$series$y[1] <- 0
  expect_equal(range_of(spec, log = "y"), c(1, 100))
})

test_that("every element of a description draws both ways", {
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
  for (spec in specs) {
    expect_no_warning(flood_draw(spec))
    expect_silent(ggplot2::ggplotGrob(flood_ggplot(spec)))
  }
})

# Guards: with rain_axis the rain has a panel of its own above, with depths running down from zero
test_that("rain can have a panel of its own", {
  quiet_device()
  rain <- data.frame(panel = 1L, xmin = 1:3, xmax = 2:4, depth = 1:3, top = 145, scale = 10)
  spec <- described(rain = rain, rain_axis = TRUE)
  g <- flood_ggplot(spec)
  drawn <- ggplot2::layer_data(g, 1)
  expect_equal(nrow(ggplot2::ggplot_build(g)$layout$layout), 2)
  expect_equal(drawn$ymin, -(1:3))
  expect_true(all(drawn$ymax == 0))
  expect_no_warning(flood_draw(spec))
  expect_equal(graphics::par("mfrow"), c(1L, 1L))
})

test_that("a list that is not a description is refused", {
  expect_error(flood_draw(list(series = data.frame(x = 1))), "flood_draw\\(\\): `spec` must be")
  expect_error(flood_ggplot(NULL), "flood_ggplot\\(\\): `spec` must be")
})
