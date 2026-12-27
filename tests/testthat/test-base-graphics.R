# The base R half of the style. Pictures cannot be read back, so these check what the functions
# return, the axes they set up, and that every form draws.

quiet_device <- function(env = parent.frame()) {
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  do.call(on.exit, list(bquote(grDevices::dev.off(.(device))), add = TRUE), envir = env)
}

test_that("flood_plot() draws lines, points, log axes and dates", {
  quiet_device()
  flood_par()
  when <- as.POSIXct("2025-01-01", tz = "UTC") + 3600 * 0:9
  expect_no_warning({
    flood_plot(1:10, 1:10)
    flood_plot(when, 1:10, type = "l", main = "Title", sub = "Subtitle")
    flood_plot(as.Date(when) + 0:9, 1:10, grid = "xy")
    flood_plot(NA, xlim = c(0, 2), ylim = c(0, 5), xaxt = "n", yaxt = "n", grid = "none")
    flood_key(c("One", "Two"), lty = 1:2, main = "Title")
  })
  flood_plot(NA, xlim = c(0, 2), ylim = c(0, 5), xaxs = "i", yaxs = "i")
  expect_equal(graphics::par("usr"), c(0, 2, 0, 5))
  flood_plot(1:10, 10^(1:10), log = "y")
  expect_true(graphics::par("ylog"))
  expect_error(flood_plot(1, 1, grid = "all"), "`grid` must be")
})

test_that("flood_bars() gives the middle of each bar, as barplot() does", {
  quiet_device()
  bars <- c(a = 3, b = 5, c = 2)
  expect_equal(flood_bars(bars), graphics::barplot(bars))
  expect_equal(flood_bars(bars, horiz = TRUE, main = "Across"),
               graphics::barplot(bars, horiz = TRUE))
  pairs <- rbind(1:3, 3:1)
  expect_equal(flood_bars(pairs, beside = TRUE, col = flood_palette(2)),
               graphics::barplot(pairs, beside = TRUE))
})

test_that("flood_key() takes long lists, on plain and log axes", {
  quiet_device()
  flood_plot(1:10, 1:10)
  expect_no_warning(flood_key(paste("A label with a good many words in it", 1:6), pch = 16))
  flood_plot(1:10, 1:10, log = "xy")
  expect_no_warning(flood_key(paste("A label with a good many words in it", 1:6), pch = 16))
})

test_that("flood_rain() hangs from the top and copes with a dry or broken record", {
  quiet_device()
  flood_rain(0:3, 1:4, c(0, 4, NA, 2))
  usr <- graphics::par("usr")
  expect_gt(usr[3], usr[4])
  expect_no_warning(flood_rain(0:3, 1:4, c(0, 0, NA, 0), xlim = c(0, 10)))
  expect_no_warning(flood_rain(0:3, 1:4, rep(NA_real_, 4)))
})

test_that("flood_par() returns settings that put the device back", {
  quiet_device()
  before <- graphics::par("mar", "las", "cex.lab")
  old <- flood_par(mar = c(1, 1, 1, 1))
  expect_equal(graphics::par("mar"), c(1, 1, 1, 1))
  graphics::par(old)
  expect_equal(graphics::par("mar", "las", "cex.lab"), before)
})
