library(data.table)

# Guard: columns named q_05 looked for, q_5 made
test_that("the ensemble ribbon takes any percentages", {
  # Members 0 to 100 at each step, so the p-quantile is 100 p.
  dt <- CJ(timestamp = as.POSIXct("2024-01-01", tz = "UTC") + 900 * 0:2, ensemble_member = 0:100)
  dt[, value := as.numeric(ensemble_member)]
  for (probs in list(c(0.05, 0.25, 0.5, 0.75, 0.95), c(0.025, 0.1, 0.5, 0.9, 0.975))) {
    d <- ggplot2::ggplot_build(plot_ensemble_ribbon(dt, probs = probs))$data
    expect_equal(c(d[[1]]$ymin[1], d[[2]]$ymin[1], d[[3]]$y[1], d[[2]]$ymax[1], d[[1]]$ymax[1]),
                 100 * probs)
  }
  expect_error(plot_ensemble_ribbon(dt, probs = c(0.9, 0.75, 0.5, 0.25, 0.1)), "rising")
})

# Guard: the limits of a logarithmic axis started at log10(0)
test_that("the scatter leaves dry steps off logarithmic axes and says so", {
  dt <- data.table(observed = c(0, 1, 10, 5, NA), simulated = c(1, 2, 8, 0, 3))
  expect_message(p <- plot_obs_sim_scatter(dt, log_axes = TRUE), "2 of 5 points")
  pts <- suppressWarnings(ggplot2::ggplot_build(p))$data[[2]]
  expect_equal(sort(stats::na.omit(pts$x)), c(0, 1), ignore_attr = TRUE)
  expect_silent(plot_obs_sim_scatter(dt))
  expect_error(plot_obs_sim_scatter(dt[c(1, 4)], log_axes = TRUE), "nothing to draw")
})
