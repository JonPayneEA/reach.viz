# reach.viz 0.6.0

- `plot_obs_sim_ts()` can lay its panels several across (`ncol`) and name its axes. With hours from each
  peak for `x`, it draws several events side by side.

# reach.viz 0.5.0

- `plot_water_years()` draws a record with a panel for each water year, with thresholds such as QMED
  across them.
- `plot_cumulative_rain()` adds up each gauge's rain through each water year, with a line for each.
- `plot_event_season()` shows when in the year events happen, round a circle.
- The first two take the series classes in `reach.utils`, which this package now needs.

# reach.viz 0.4.2

- `plot_ensemble_ribbon()` takes any five rising `probs` around the median, such as 5 to 95% or 2.5
  to 97.5%. Those two stopped, as only two-digit percentages worked.
- `plot_obs_sim_scatter(log_axes = TRUE)` draws a record with dry steps. It stopped at the first zero.
  Points with a flow of 0 or less are left off, and it says how many.

# reach.viz 0.4.1

- The theme's `print()` method is registered as the class rules ask. It prints as before.

# reach.viz 0.4.0

- `flood_draw()` and `flood_ggplot()` draw one description of a chart in base R and in ggplot2, so
  a package's `plot()` and `autoplot()` show the same thing. `flood_layer()` makes the series. They
  come from `reach.hydro`, where they were internal, so that other packages can use them.
- ggplot2 4.0.0 or later is needed: a hydrograph's rain and flow panels differ in height.

# reach.viz 0.3.0

- `flood_palette()` gives the six group colours by name, for charts drawn without ggplot2.
- `flood_plot()`, `flood_bars()`, `flood_key()`, `flood_rain()` and `flood_par()` draw the same style
  in base R. Four of the packages have base R charts.
- `flood_rain()` draws a bar thinner than a line as a line, so the wettest hour of a long record
  keeps its full height.

# reach.viz 0.2.0

- **One chart style for Flode.** Observed values are black, the model is blue, and colour marks
  what needs attention. The colours are the Okabe-Ito set, which reads with any colour vision.
  Teal and navy are gone.
- `theme_flood()` puts the title and legend at the top left, drops the frame and hides legend
  titles. Every size follows from `base_size`.
- `flood_colours()` is new: the colours by what they mean, for charts outside this package.
- `scale_colour_flood()` has six group colours in a new order. It had seven, two of them hard to
  tell apart.
- Quality flags have a shape each as well as a colour, with `scale_shape_qc()`. Good readings
  stay plain.
- Condition ratings run from blue to orange, in place of green to red.

## Fixes

- `plot_hydrograph()` and `plot_data_availability()` drew every flag in the same grey. The flag
  scales now take codes, labels or both.
- `plot_exceedance_probability()` counted every time step of every member and divided by the
  number of members, so it gave probabilities far above 1 and hid them. It now gives the share of
  members whose highest value reaches each level. **Do not rely on earlier versions of this
  chart.**
- `plot_residuals()` drew bars one second wide, too thin to see.
- `plot_condition_factors()` closes its outline and no longer cuts off its labels.
- `plot_performance_metrics()` no longer colours a high value green whatever the metric. For a
  false alarm ratio, high is bad.
