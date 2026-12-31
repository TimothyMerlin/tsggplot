# Plot Time Series

Conveniently plot time series.

## Usage

``` r
tsggplot(
  ...,
  tsr = NULL,
  ci = NULL,
  left_as_bar = FALSE,
  group_bar_chart = FALSE,
  bar_group = NULL,
  relative_bar_chart = FALSE,
  left_as_band = FALSE,
  labs = NULL,
  x_tick_text = NULL,
  find_ticks_function = "findTicks",
  overall_xlim = NULL,
  overall_ylim = NULL,
  manual_date_ticks = NULL,
  manual_value_ticks_l = NULL,
  manual_value_ticks_r = NULL,
  manual_ticks_x = NULL,
  theme = NULL,
  quiet = TRUE,
  auto_legend = TRUE,
  output_format = "plot",
  save = list(height = 210, width = 297, units = "mm")
)
```

## Arguments

- ...:

  multiple objects of class ts or a list of time series. All objects
  passed through the ... parameter relate to the standard left y-axis.

- tsr:

  list of time series objects of class ts.

- ci:

  list of confidence intervals for time series, drawn as bands around
  lines and as whiskers on single and grouped bars. Ignored with a
  warning for stacked bars, unless no other series has a bar in the
  periods of the interval, as with a forecast that follows the data.
  Only periods that have both a lower and an upper bound are drawn. Use
  `Inf` or `-Inf` for an interval that is open on one side: it is drawn
  up to the edge of the plot. If a series on the left axis and a `tsr`
  series have the same name, the interval is drawn for the latter.

- left_as_bar:

  logical should the series that relate to the left bar be drawn as
  (stacked) bar charts?

- group_bar_chart:

  logical should a bar chart be grouped instead of stacked?

- bar_group:

  vector with the group of each bar series, to stack the series within a
  group and draw the groups side by side. Either in the order of the
  series, such as `c("A", "A", "B", "B")`, or named by series. Groups
  are drawn in the order in which they first appear here. They aren't
  labelled, so choose names or colours that tell them apart. Can't be
  used with `group_bar_chart = TRUE`, and `sum_as_line` is ignored if
  there are several groups. Defaults to NULL.

- relative_bar_chart:

  logical Should time series be normalized such that bars range from 0
  to 1, or from -1 to 1 if there are negative values? Defaults to FALSE.
  That way every sub bar (time series) is related to the tallest bar,
  measured from 0 in either direction. Hence do not expect every single
  bar to reach 1. This works for stacked and grouped charts and does not
  change anything but the scale of the chart.

- left_as_band:

  logical Should the time series assigned to the left axis be displayed
  as stacked area charts?

- labs:

  A named list containing plot text elements. Valid elements are:
  `title` for the main title, `subtitle` for the subtitle below the
  title, `caption` for the text in the bottom-right corner, `tag` for
  the label at the top-left of the plot, `alt` and `alt_insight` for
  alt-text generation (see
  [`get_alt_text`](https://ggplot2.tidyverse.org/reference/get_alt_text.html)
  for examples). You may also provide additional name-value pairs
  corresponding to aesthetics. See
  [`labs`](https://ggplot2.tidyverse.org/reference/labs.html) for
  further details. Use `y_right` to set the label of the right-side
  y-axis (secondary axis), if present.

- x_tick_text:

  text to draw below the labels of the x-axis, e.g. annual growth rates
  below the years. Either a vector named by period, such as
  `c("2024" = "1.2%", "2025" = "0.9%")`, or a data frame with the
  columns `x` (the period), `label` and optionally `colour`. A period
  can be a year (`"2024"`), quarter (`"2024 Q2"`), month (`"2024-04"`)
  or day (`"2024-04-15"`), and the text is centred below it. Text that
  would overlap an earlier one is left out, and so is that of a year
  whose own label doesn't fit on the axis. If some is missing, use a
  wider plot, or a smaller `x_tick_text_size` or `axis.text.x` (see
  [`init_tsggplot_theme`](https://timothymerlin.github.io/tsggplot/reference/init_tsggplot_theme.md)).

- find_ticks_function:

  function to compute ticks.

- overall_xlim:

  integer overall x-axis limits, defaults to NULL.

- overall_ylim:

  integer overall y-axis limits, defaults to NULL.

- manual_date_ticks:

  character vector of manual date ticks.

- manual_value_ticks_l:

  numeric vector, forcing ticks to the left y-axis

- manual_value_ticks_r:

  numeric vector, forcing ticks to the right y-axis. Needs as many ticks
  as the left y-axis has.

- manual_ticks_x:

  numeric vector, forcing ticks on the x axis

- theme:

  list of default plot output parameters. Defaults to NULL, which leads
  to
  [`init_tsggplot_theme`](https://timothymerlin.github.io/tsggplot/reference/init_tsggplot_theme.md)
  being called. Please see the vignette for details about tweaking
  themes.

- quiet:

  logical should only the plot be returned (default TRUE)? If FALSE,
  returns a list with the plot (`plot`) and the axis metadata used to
  build it (`global_x`, `left_y`, `right_y`, `y_right_label`).

- auto_legend:

  logical should legends be printed automatically, defaults to TRUE.

- output_format:

  character Should the plot be drawn on screen or written to a file?
  Possible values are "plot" for screen output and "pdf". Default "plot"

- save:

  list of arguments passed to
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  when `output_format` is not "plot". `filename` is required in that
  case; `height`, `width` and `units` default to 210, 297 and "mm" (A4
  landscape).

## Value

If `output_format` is "plot" and `quiet` is TRUE (the defaults), a
`ggplot` object. If `quiet` is FALSE, a list with the plot (`plot`) and
the axis metadata used to build it (`global_x`, `left_y`, `right_y`,
`y_right_label`). Otherwise the plot is written to a file and the file
name is returned invisibly.

## See also

[`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html)
for information on labels (title, subtitle, caption, tag)

## Author

Merlin Scherer

## Examples

``` r
# a single series; list names become legend labels
tsggplot(list(Passengers = AirPassengers))


# several series on one axis
tsggplot(list(Male = mdeaths, Female = fdeaths))


# a second y-axis with a different scale
tsggplot(list("Driver deaths" = UKDriverDeaths),
  tsr = list("Petrol price" = Seatbelts[, "PetrolPrice"])
)


# stacked bars with the sum drawn as a line
set.seed(1)
bars <- lapply(
  list(a = c(-30, 20), b = c(0, 50), c = c(0, 50)),
  function(r) ts(runif(20, r[1], r[2]), start = c(2015, 1), frequency = 4)
)
tsggplot(bars,
  left_as_bar = TRUE,
  theme = init_tsggplot_theme(sum_as_line = TRUE)
)


# confidence bands around a forecast
fit <- arima(ldeaths, order = c(1, 0, 0), seasonal = c(1, 0, 0))
fc <- predict(fit, n.ahead = 12)
tsggplot(list(Deaths = ldeaths, Forecast = fc$pred),
  ci = list(Forecast = list("95" = list(
    lb = fc$pred - 1.96 * fc$se,
    ub = fc$pred + 1.96 * fc$se
  )))
)


# the same as whiskers on bars
tsggplot(list(Forecast = fc$pred),
  ci = list(Forecast = list("95" = list(
    lb = fc$pred - 1.96 * fc$se,
    ub = fc$pred + 1.96 * fc$se
  ))),
  left_as_bar = TRUE
)


# two forecasts side by side, each after its own data
y <- ts(c(0.4, 0.2, 0.5, 0.3, 0.4, 0.6), start = c(2024, 1), frequency = 4)
tsggplot(
  list(
    "A data" = window(y, end = c(2024, 4)),
    "A forecast" = window(y, start = c(2025, 1)),
    "B data" = window(y, end = c(2024, 4)) - 0.1,
    "B forecast" = window(y, start = c(2025, 1)) - 0.3
  ),
  left_as_bar = TRUE,
  bar_group = c("A", "A", "B", "B")
)


# quarterly growth with annual figures below the years, 2025 in orange
growth <- ts(c(0.3, 0.5, 0.2, 0.4, 0.1, 0.3, 0.4, 0.2),
  start = c(2024, 1), frequency = 4
)
tsggplot(list(Growth = growth),
  left_as_bar = TRUE,
  x_tick_text = data.frame(
    x = c("2024", "2025"),
    label = c("1.4%", "1.0%"),
    colour = c("black", "#D55E00")
  )
)


# it is a ggplot object, so ggplot2 layers can be added
tsggplot(list(Passengers = AirPassengers)) +
  ggplot2::labs(title = "Airline passengers")


# write to a pdf file
tsggplot(list(Passengers = AirPassengers),
  output_format = "pdf",
  save = list(filename = tempfile(fileext = ".pdf"))
)
```
