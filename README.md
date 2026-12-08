# tsggplot

<!-- badges: start -->
[![R-CMD-check](https://github.com/TimothyMerlin/tsggplot/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/TimothyMerlin/tsggplot/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`tsggplot` plots official statistics' time series with **ggplot2** and
**plotly**. It follows the chart layout of `tsplot()` from the
[tstools](https://github.com/KOF-ch/tstools) package, but returns real
`ggplot` objects that you can extend with any ggplot2 layer, scale or theme.

- `tsggplot()`: line, stacked or grouped bar, and band charts, with sum lines,
  confidence interval bands, highlight windows and a second y-axis whose
  grid fits the first one. Works with `ts`, `mts`, `xts` and `zoo` objects.
- `tsggplotly()`: an interactive Plotly version with hover tooltips and zoom.
- `init_tsggplot_theme()`: the defaults, as a list you can tweak.

## Installation

```r
# install.packages("remotes")
remotes::install_github("TimothyMerlin/tsggplot")
```

## Example

```r
library(tsggplot)

tsggplot(list(Passengers = AirPassengers))

tsggplot(
  list(Passengers = AirPassengers),
  tsr = list(Deaths = ldeaths)
)

tsggplotly(tsggplot(list(Passengers = AirPassengers)))
```

See `vignette("tsggplot")` for more examples.

## License

GPL-2. Parts of the code are derived from
[tstools](https://github.com/KOF-ch/tstools) by Matthias Bannert, Severin
Thoeni and Stéphane Bisinger.
