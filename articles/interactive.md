# Interactive plots with plotly

Any
[`tsggplot()`](https://timothymerlin.github.io/tsggplot/reference/tsggplot.md)
figure can be converted into an interactive Plotly chart with
[`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md),
including custom hover text and a real secondary axis when a `tsr`
(right-axis) series is present.

``` r

library(tsggplot)

p <- tsggplot(list("Driver deaths" = UKDriverDeaths),
  tsr = list("Petrol price" = Seatbelts[, "PetrolPrice"])
)
tsggplotly(p)
```

    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula

The series are named in the legend, not on the axes. To show the axis
titles set through `labs` (`x`, `y`, `y_right`), pass
`axis_titles = TRUE`.

Hovering over a point shows its series, period and value. `hover_digits`
sets the number of decimals, also separately for each axis, and
`hover_format` the layout:

``` r

tsggplotly(p,
  hover_digits = c(left = 0, right = 3),
  hover_format = "%series%, %period%: %value%"
)
```

    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula

Pass `x_tick_mode = "auto"` to let Plotly pick its own tick positions
dynamically as you zoom, instead of tsggplot’s default fixed yearly
ticks.

``` r

tsggplotly(p, x_tick_mode = "auto")
```

    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula

Bar charts (stacked, grouped, with `sum_as_line`, …) convert the same
way.

``` r

set.seed(42)
tsb1 <- ts(runif(30, -30, 20), start = c(2010, 1), frequency = 4)
tsb2 <- ts(runif(30, 0, 50), start = c(2010, 1), frequency = 4)
tsb3 <- ts(runif(30, 0, 50), start = c(2010, 1), frequency = 4)
tsggplotly(tsggplot(tsb1, tsb2, tsb3, left_as_bar = TRUE))
```

    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
    ## Warning in .local(x, ...): No method asJSON S3 class: formula
