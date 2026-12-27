# tsggplot (development version)

* Confidence bands of right-axis series are drawn on the right axis' scale,
  next to their series, instead of on the left axis' scale (#1).
* A right-axis series can have several confidence levels in a line chart,
  which used to be an error.
* `tsggplotly()` converts confidence bands in bar and band charts too, names
  them in the legend as in the static plot, and lists them with their axis'
  series. Bands no longer show hover text (#1).

# tsggplot 0.1.0

* Initial release. `tsggplot()`, `tsggplotly()` and `init_tsggplot_theme()`
  were developed as an extension of the `tstools` package and are now
  published as their own package.
