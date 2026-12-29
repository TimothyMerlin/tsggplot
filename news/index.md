# Changelog

## tsggplot (development version)

- Confidence bands of right-axis series are drawn on the right axis’
  scale, next to their series, instead of on the left axis’ scale
  ([\#1](https://github.com/TimothyMerlin/tsggplot/issues/1)). In bar
  and band charts they are drawn in front of the bars or areas.
- Confidence bands no longer add a dark box to the legend keys of other
  series.
- Confidence bands are no longer drawn across periods with missing
  bounds. The band of a single period covers that period.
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
