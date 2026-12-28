
test_that("theme_flood() returns a ggplot2 theme object", {
  th <- theme_flood()
  expect_s3_class(th, "theme")
})

test_that("theme_flood() accepts grid parameter variants", {
  expect_s3_class(theme_flood(grid = "xy"),   "theme")
  expect_s3_class(theme_flood(grid = "x"),    "theme")
  expect_s3_class(theme_flood(grid = "y"),    "theme")
  expect_s3_class(theme_flood(grid = "none"), "theme")
})

test_that("flode_theme() returns a FlodeTheme S7 object", {
  ft <- flode_theme()
  expect_true(S7::S7_inherits(ft, FlodeTheme))
  expect_equal(ft@palette_name, "flood")
  expect_equal(ft@base_size, 11)
})

test_that("flode_theme() rejects invalid palette", {
  expect_error(flode_theme(palette = "rainbow"), regexp = "palette_name")
})

test_that("print.FlodeTheme() outputs without error", {
  expect_output(print(flode_theme()), regexp = "<FlodeTheme>")
})

test_that("theme_flood() integrates with ggplot without error", {
  library(ggplot2)
  p <- ggplot(data.frame(x = 1:3, y = 1:3), aes(x, y)) +
    geom_point() +
    theme_flood()
  expect_s3_class(p, "ggplot")
})

test_that("theme_flood() draws the gridlines asked for, and refuses anything else", {
  drawn <- function(grid) {
    th <- theme_flood(grid = grid)
    c(x = !inherits(th$panel.grid.major.x, "element_blank"),
      y = !inherits(th$panel.grid.major.y, "element_blank"))
  }
  expect_equal(drawn("y"),    c(x = FALSE, y = TRUE))
  expect_equal(drawn("x"),    c(x = TRUE,  y = FALSE))
  expect_equal(drawn("xy"),   c(x = TRUE,  y = TRUE))
  expect_equal(drawn("none"), c(x = FALSE, y = FALSE))
  expect_error(theme_flood(grid = "both"), "`grid` must be")
})

test_that("every text size follows base_size", {
  size <- function(base, element) {
    ggplot2::calc_element(element, theme_flood(base_size = base))$size
  }
  for (element in c("plot.title", "axis.text.x", "axis.title.x", "legend.text", "strip.text.x")) {
    expect_equal(size(16, element), 2 * size(8, element), label = element)
  }
})

test_that("flood_colours() gives colours by meaning", {
  expect_equal(flood_colours(c("simulated", "observed")),
               c(simulated = "#0072B2", observed = "#000000"))
  expect_true(all(c("rain", "alternative", "threshold", "reference") %in% names(flood_colours())))
  expect_error(flood_colours("teal"), "no colour called teal")
})

test_that("flood_palette() gives the group colours in order", {
  expect_equal(flood_palette(2), c(blue = "#0072B2", vermillion = "#D55E00"))
  s <- scale_colour_flood()
  expect_equal(unname(s$map(letters[1:6], letters[1:6])), unname(flood_palette()))
  for (bad in list(0, 7, 1.5, "a", 1:2, NA_real_)) expect_error(flood_palette(bad), "from 1 to 6")
})

test_that("the package holds no altered copy of print()", {
  expect_false(exists("print", asNamespace("reach.viz"), inherits = FALSE))
})
