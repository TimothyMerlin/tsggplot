# Changelog

## tsggplot (development version)

- The new argument `bar_group` puts bar series into groups. Series of a
  group are stacked, and the groups are drawn side by side, e.g. several
  forecasts that each follow their data in another colour.

- `tsggplotly(x_tick_mode = "auto")` works for stacked bars that start
  with missing values.

- The new theme option `y_tick_format` takes a function that turns the y
  ticks into labels, e.g. `98.5k` or `5%`, or a list of functions for
  the `left` and `right` axis. `y_tick_digits` understands these names
  too.

- `relative_bar_chart = TRUE` divides by the height of the tallest bar,
  also if that one is negative. Before, it used the largest value or
  sum, so that bars could exceed 1, and were turned upside down if all
  of them were negative. Charts without negative values are unchanged.

- The new theme option `ci_legend = FALSE` leaves confidence intervals,
  bands and whiskers, out of the legend.

- Long labels of y ticks are rounded, e.g. `-1.4` instead of
  `-1.39988550330582`. The ticks stay at their exact positions. The new
  theme option `y_tick_digits` sets the number of decimals, for both
  axes or for each.

- `ci` is drawn as whiskers on several bar series without
  `group_bar_chart = TRUE`, if no other series has a bar in the periods
  of the interval. Data and forecast can be two series with full-width
  bars in different colours.

- `relative_bar_chart = TRUE` works for stacked bars if series have
  missing values.

- The legend of `tsggplotly(axis_titles = TRUE)` keeps its distance to
  the title of the x-axis at any size. They overlapped in small figures.

- The x-axis of hourly series ends shortly after the data, instead of at
  the end of the year. The new default `"auto"` of the theme option
  `fill_year_with_nas` fills the year for all other series, as before.
  Use `TRUE` to get the whole year for hourly ones too.

- The new argument `x_tick_text` draws text below the labels of the
  x-axis, e.g. annual growth rates below the years, or a value below
  each quarter. It is styled by the new theme options
  `x_tick_text_color`, `x_tick_text_fontface` and `x_tick_text_size`,
  moved up or down by `x_tick_text_margin`, and shown by
  [`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md)
  too ([\#3](https://github.com/TimothyMerlin/tsggplot/issues/3)).

- `init_tsggplot_theme(axis.text.x = element_blank())` hides the labels
  of the x-axis, which used to be an error.

- The hover text of
  [`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md)
  shows the series, period and value, e.g. “GDP”, “2023 Q2: 0.25”, for
  all chart types. The new arguments `hover_digits` and `hover_format`
  change the number of decimals and the layout. Added text layers have
  no hover text
  ([\#4](https://github.com/TimothyMerlin/tsggplot/issues/4)).

- The hover text of right-axis series in bar and band charts shows their
  real values, not those rescaled to the left axis
  ([\#4](https://github.com/TimothyMerlin/tsggplot/issues/4)).

- Bars keep their width with `tsggplotly(x_tick_mode = "auto")`, where
  they were drawn as hairlines.

- [`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md)
  no longer cuts off series names that end in a parenthesis or in a
  comma and a number.

- `ci` is drawn as whiskers on single and grouped bars, styled by the
  new theme options `ci_bar_color`, `ci_bar_linewidth` and
  `ci_bar_width`. For stacked bars it is ignored with a warning, instead
  of silently
  ([\#2](https://github.com/TimothyMerlin/tsggplot/issues/2)).

- Confidence bands of right-axis series are drawn on the right axis’
  scale, next to their series, instead of on the left axis’ scale
  ([\#1](https://github.com/TimothyMerlin/tsggplot/issues/1)). In bar
  and band charts they are drawn in front of the bars or areas.

- The labels of the right axis are on the grid lines, as in
  [`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md),
  and follow `manual_value_ticks_r`. If that has another number of ticks
  than the left axis, it is an error, instead of returning a text.

- Confidence bands can be open on one side, with `Inf` or `-Inf` as
  bound. They are drawn up to the edge of the plot, which used to be an
  error for lines.

- If a line or area on the left axis and a right-axis series have the
  same name, the `ci` of that name is drawn for the latter only, as with
  bars. It was drawn for both and stretched the left axis.

- Confidence bands no longer add a dark box to the legend keys of other
  series.

- Confidence bands are no longer drawn across periods with missing
  bounds. The band of a single period covers that period.

- A confidence level without `lb` or `ub` is an error that names the
  series and level.

- Lower and upper bounds that cover different periods are drawn for the
  periods they share, which used to be an error or match the wrong
  periods.

- A right-axis series can have several confidence levels in a line
  chart, which used to be an error.

- [`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md)
  converts confidence bands in bar and band charts too, names them in
  the legend as in the static plot, and lists them with their axis’
  series. Bands no longer show hover text
  ([\#1](https://github.com/TimothyMerlin/tsggplot/issues/1)).

## tsggplot 0.1.0

- Initial release.
  [`tsggplot()`](https://timothymerlin.github.io/tsggplot/reference/tsggplot.md),
  [`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md)
  and
  [`init_tsggplot_theme()`](https://timothymerlin.github.io/tsggplot/reference/init_tsggplot_theme.md)
  were developed as an extension of the `tstools` package and are now
  published as their own package.
