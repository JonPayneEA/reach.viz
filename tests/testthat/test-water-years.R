library(data.table)

at <- function(x) as.POSIXct(x, tz = "UTC")
built <- function(p, i) ggplot2::ggplot_build(p)$data[[i]]
# Every six hours from 09:00 on 1 October 2021 to 1 October 2024, but none of 2022/23.
six_hourly <- function() {
  time <- seq(at("2021-10-01 09:00"), at("2024-10-01 03:00"), by = 21600)
  dt <- data.table(dateTime = time, value = 1)
  dt[time < at("2022-10-01 09:00") | time >= at("2023-10-01 09:00")]
}

test_that("plot_water_years() has a panel for each year, the empty one too", {
  p <- plot_water_years(six_hourly(), thresholds = c(QMED = 3))
  expect_equal(levels(p$data$panel), c("2021/22", "2022/23", "2023/24"))
  # 365 and 366 days of four readings.
  expect_equal(p$data[, .N, by = panel]$N, c(1460L, 1464L))
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(nrow(layout), 3L)
  # Each panel runs from 09:00 on 1 October to a second before the next, whatever it holds.
  ends <- built(p, 2)
  expect_equal(range(ends$x[ends$PANEL == 2]),
               as.numeric(at(c("2022-10-01 09:00:00", "2023-10-01 08:59:59"))))
  lines <- built(p, 3)
  expect_equal(unique(lines$yintercept), 3)
  expect_setequal(as.integer(lines$PANEL), 1:3)
})

test_that("years can be chosen, by the year they start in", {
  p <- plot_water_years(six_hourly(), from_year = 2023, to_year = 2025)
  expect_equal(levels(p$data$panel), c("2023/24", "2024/25", "2025/26"))
  expect_error(plot_water_years(six_hourly(), from_year = 2030, to_year = 2031), "no readings")
  expect_error(plot_water_years(six_hourly(), from_year = 2023, to_year = 2022), "after to_year")
})

test_that("a line breaks where rows are missing", {
  dt <- six_hourly()[1:10][-(4:6)]
  d <- plot_water_years(dt)$data
  expect_equal(d$value, c(1, 1, 1, NA, 1, 1, 1, 1))
})

test_that("daily readings stamped at midnight stay in the year of their date", {
  day <- seq(as.Date("2022-10-01"), as.Date("2024-09-30"), by = "day")
  d <- plot_water_years(data.table(dateTime = day, value = 1))$data
  expect_equal(d[, .N, by = panel]$N, c(365L, 366L))
})

test_that("a series brings its own label, and rain is drawn as bars", {
  readings <- data.frame(dateTime = at("2024-01-01") + 900 * 0:3, value = c(0, 1, 2, 0))
  flow <- plot_water_years(reach.utils::hydro_series(readings, "flow"))
  expect_match(flow$labels$y, "Flow")
  expect_s3_class(flow$layers[[1]]$geom, "GeomLine")
  rain <- plot_water_years(reach.utils::hydro_series(readings, "rainfall"))
  expect_equal(built(rain, 1)$ymax, c(1, 2))
})

test_that("two gauges in one record are refused, not drawn as one", {
  expect_error(plot_water_years(rbind(six_hourly(), six_hourly())), "share a time")
  expect_error(plot_water_years(six_hourly(), thresholds = "high"), "must be numbers")
})

test_that("plot_cumulative_rain() starts again each 1 October", {
  day <- seq(as.Date("2022-10-01"), as.Date("2024-09-30"), by = "day")
  dt <- CJ(gauge = c("Hill", "Valley"), dateTime = day)
  dt[, value := ifelse(gauge == "Hill", 2, 1)]
  d <- plot_cumulative_rain(dt, site_col = "gauge")$data
  # 365 and 366 days at 2 mm and 1 mm a day.
  expect_equal(d[, max(total), by = .(site, water_year)]$V1, c(730, 732, 365, 366))
  expect_equal(d[, min(total), by = .(site, water_year)]$V1, c(2, 2, 1, 1))
})

test_that("a missing or negative reading adds no rain, and a dry spell keeps its ends", {
  dt <- data.table(dateTime = as.Date("2024-01-01") + 0:8,
                   value = c(1, 2, NA, -5, 4, 0, 0, 0, 1))
  expect_message(p <- plot_cumulative_rain(dt), "1 readings below zero")
  # The three dry days are at 7: their ends draw the same line as all of them.
  expect_equal(p$data$total, c(1, 3, NA, NA, 7, 7, 8))
  expect_match(p$labels$caption, "breaks")
})

test_that("plot_cumulative_rain() takes a list of rain series and nothing else", {
  readings <- data.frame(dateTime = at("2024-01-01") + 900 * 0:3, value = 1)
  rain <- reach.utils::hydro_series(readings, "rainfall")
  p <- plot_cumulative_rain(list(Valley = rain, Hill = rain))
  expect_equal(levels(p$data$site), c("Valley", "Hill"))
  expect_error(plot_cumulative_rain(list(rain, rain)), "name each series")
  expect_error(plot_cumulative_rain(list(A = reach.utils::hydro_series(readings, "flow"))),
               "holds flow")
})

test_that("plot_event_season() puts each date in its place and season", {
  dates <- c("2021-01-01", "2023-02-28", "2024-02-29", "2023-03-01", "2023-08-31", "2023-12-31")
  dt <- data.table(time = as.Date(dates), value = 1:6)
  d <- plot_event_season(dt)$data
  # Days after 1 January in a leap year: 31 + 27, 31 + 28, 31 + 29; 243 to 31 August; 365.
  expect_equal(d$day, c(0, 58, 59, 60, 243, 365))
  expect_equal(as.character(d$season),
               c("Winter", "Winter", "Winter", "Spring", "Summer", "Winter"))
  expect_error(plot_event_season(dt[0]), "no events")
  expect_error(plot_event_season(dt[, value := -1]), "below zero")
})

test_that("the water-year and season charts draw without a warning", {
  quiet_device()
  events <- data.table(time = as.Date("2023-01-01") + 40 * 0:9, value = 1:10)
  dt <- six_hourly()
  for (p in list(plot_water_years(dt, thresholds = c(1, 2)), plot_water_years(dt, style = "bars"),
                 plot_cumulative_rain(dt), plot_event_season(events))) {
    expect_no_warning(ggplot2::ggplotGrob(p))
  }
})
