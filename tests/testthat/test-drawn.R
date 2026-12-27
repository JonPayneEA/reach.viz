# What the charts draw, read back from the built plot.

layer <- function(p, i) ggplot2::layer_data(p, i)

# Guards: each flag keeps its own colour and shape (every flag used to come out the same grey),
# the line breaks at rejected and missing readings, and good readings are not marked
test_that("plot_hydrograph() marks each flag and breaks the line", {
  dt <- data.table::data.table(
    timestamp = as.POSIXct("2025-01-01", tz = "UTC") + 3600 * 0:5,
    qc_value  = c(1, 2, 3, 4, NA, 6),
    qc_flag   = 1:6
  )
  p <- plot_hydrograph(dt)
  expect_equal(layer(p, 1)$y, c(1, 2, 3, NA, NA, 6))
  marks <- layer(p, 2)
  expect_equal(marks$y, c(2, 3, 4, 6))
  expect_equal(marks$colour, unname(.QC_COLOURS[c("2", "3", "4", "6")]))
  expect_equal(marks$shape, unname(.QC_SHAPES[c("2", "3", "4", "6")]))
  expect_equal(dt$qc_value, c(1, 2, 3, 4, NA, 6))
})

test_that("a record with nothing flagged still draws", {
  dt <- make_hydro_dt()[qc_flag == 1L]
  expect_no_error(ggplot2::ggplot_build(plot_hydrograph(dt)))
})

# Guards: the bars take the flags' colours (they used to be one grey)
test_that("plot_data_availability() colours each flag", {
  drawn <- layer(plot_data_availability(make_hydro_dt()), 1)
  expect_setequal(unique(drawn$fill), unname(.QC_FILLS))
})

test_that("observed is black and simulated blue", {
  drawn <- layer(plot_obs_sim_ts(make_obs_sim_dt()), 1)
  expect_equal(unique(drawn$colour), unname(flood_colours(c("observed", "simulated"))))
  ens  <- make_ensemble_dt()
  seen <- ens[, .(value = mean(value)), by = timestamp]
  p    <- plot_ensemble_ribbon(ens, obs_dt = seen)
  expect_equal(unique(layer(p, 3)$colour), unname(flood_colours("simulated")))
  expect_equal(unique(layer(p, length(p$layers))$colour), unname(flood_colours("observed")))
})

# Guards: a member counts once, by its highest value. Peaks of 10, 20, 30 and 40: three of the
# four reach 20 and one reaches 40. The old curve counted every time step.
test_that("plot_exceedance_probability() gives the share of members", {
  dt <- data.table::data.table(
    ensemble_member = rep(c("a", "b", "c", "d"), each = 3),
    value           = c(1, 10, 2, 20, 19, 18, 5, NA, 30, 40, 40, 40)
  )
  drawn <- plot_exceedance_probability(dt, thresholds = c(Alert = 5))$data
  expect_equal(drawn$value, c(5, 10, 20, 30, 40, 40))
  expect_equal(drawn$exceedance_prob, c(1, 1, 0.75, 0.5, 0.25, 0))
  dt[, value := NA_real_]
  expect_error(plot_exceedance_probability(dt), "every value is missing")
})

# Guards: bars are as wide as the time step (they used to be one second)
test_that("plot_residuals() draws bars a time step wide, coloured by sign", {
  dt <- data.table::data.table(
    timestamp = as.POSIXct("2025-01-01", tz = "UTC") + 3600 * 0:2, residual = c(1, -2, 3)
  )
  drawn <- layer(plot_residuals(dt), 1)
  expect_equal(as.numeric(drawn$xmax - drawn$xmin), rep(3600, 3))
  blue   <- unname(flood_colours("simulated"))
  orange <- unname(flood_colours("alternative"))
  expect_equal(drawn$fill[order(drawn$x)], c(blue, orange, blue))
  expect_equal(.bar_width(as.Date("2025-01-01")), 1)
})

# Guards: the outline ends where it began, whatever order the rows come in
test_that("plot_condition_factors() closes its outline", {
  dt  <- make_condition_dt()[model_id == "FMP_EDEN_v3"][c(3, 1, 5, 2, 4)]
  out <- plot_condition_factors(dt)$data
  expect_equal(out$position, 1:6)
  expect_equal(out$score[6], out$score[1])
})

test_that("a suspended model is hollow in the register", {
  dt    <- make_register_dt()
  drawn <- layer(plot_condition_register(dt), 2)
  expect_equal(sum(drawn$fill == flood_colours("paper")), sum(dt$status != "Active"))
})

test_that("every chart draws without a warning", {
  ens <- make_ensemble_dt()
  h   <- make_hydro_dt()
  charts <- list(
    plot_hydrograph(h, site_col = "site_id", show_raw = TRUE),
    plot_flow_duration(h, group_col = "site_id"), plot_flow_duration(h),
    plot_qc_heatmap(h), plot_qc_heatmap(h, period = "week"),
    plot_data_availability(h), plot_ensemble_spaghetti(ens),
    plot_exceedance_probability(ens, thresholds = c(Alert = 50, Severe = 130)),
    plot_obs_sim_scatter(make_obs_sim_dt(), colour_by = "period"),
    plot_performance_metrics(make_performance_dt(), thresholds = c(NSE = 0.6)),
    plot_condition_factors(make_condition_dt()), plot_condition_register(make_register_dt())
  )
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(device))
  for (chart in charts) expect_no_warning(ggplot2::ggplotGrob(chart))
})

test_that("plot_model_cascade() draws", {
  skip_if_not_installed("ggraph")
  skip_if_not_installed("igraph")
  p <- plot_model_cascade(make_connections_dt(), make_register_dt())
  expect_no_error(ggplot2::ggplot_build(p))
})

# Guards: one place holds the colours, so a change of palette reaches every chart
test_that("only palette.R holds hex colours", {
  folder <- testthat::test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(folder, "palette.R")), "the source is not here")
  files <- setdiff(list.files(folder, full.names = TRUE), file.path(folder, "palette.R"))
  hex   <- vapply(files, function(f) any(grepl("#[0-9A-Fa-f]{6}", readLines(f))), logical(1))
  expect_equal(basename(files[hex]), character(0))
})
