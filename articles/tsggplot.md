# tsggplot

## Overview

[`tsggplot()`](https://timothymerlin.github.io/tsggplot/reference/tsggplot.md)
plots official statistics’ time series with convenient defaults (colors,
legends, dual y-axes, highlight windows, fan charts and more) and
returns a real `ggplot` object, so you can extend it with any ggplot2
layer, scale or theme. Its layout follows `tsplot()` from the ‘tstools’
package. An interactive sibling,
[`tsggplotly()`](https://timothymerlin.github.io/tsggplot/reference/tsggplotly.md),
turns a
[`tsggplot()`](https://timothymerlin.github.io/tsggplot/reference/tsggplot.md)
plot into a Plotly widget with hover tooltips and zooming; see the
*Interactive plots* article on the package website.

## Graphs

### Before we get started…

… let’s set up some data for our reproducible examples first. All of it
comes from base R’s **datasets** package or is generated randomly.

``` r

library(tsggplot)
set.seed(42)

short <- window(UKDriverDeaths, start = c(1979, 1), end = c(1984, 12))

# list of time series
ts1 <- ts(runif(40, -10, 40), start = c(1995, 1), frequency = 4)
ts2 <- ts(runif(80, 0, 50), start = c(2000, 1), frequency = 12)

tslist <- list()
tslist$ts1 <- ts1
tslist$ts2 <- ts2

# data for stacked bar charts...
tsb1 <- ts(runif(30, -30, 20), start = c(2010, 1), frequency = 4)
tsb2 <- ts(runif(30, 0, 50), start = c(2010, 1), frequency = 4)
tsb3 <- ts(runif(30, 0, 50), start = c(2010, 1), frequency = 4)
tsl <- list(tsb1, tsb2, tsb3)

min_series <- ts(runif(10, -10, 40), start = c(1995, 1), frequency = 4)
min_series_2 <- ts(runif(25, -20, 40), start = c(1995, 1), frequency = 12)
min_series_3 <- ts(runif(25, -20, 40), start = c(1995, 1), frequency = 4)
min_li <- list(
  series1 = min_series,
  series2 = min_series_2,
  series3 = min_series_3
)

missings <- ts(c(1, 2, 10, 3, 5, 6, NA, NA, 3, 2, 5, 3, 1, 1),
  start = c(1995, 1), frequency = 4
)
```

### Single time series: line chart

The most basic example of a time series plot is a time series line
chart. The object *short* is of class ts.

``` r

tsggplot(short)
```

![](tsggplot_files/figure-html/unnamed-chunk-3-1.png)

### Multiple time series (same y-axis) in one line chart

The function *tsggplot* can handle multiple time series objects or lists
at once. You can either pass multiple comma separated time series
objects to *tsggplot*

``` r

tsggplot(ts1, ts2, auto_legend = FALSE)
```

![](tsggplot_files/figure-html/unnamed-chunk-4-1.png)

or a list of time series…

``` r

tsggplot(tslist, auto_legend = FALSE)
```

![](tsggplot_files/figure-html/unnamed-chunk-5-1.png)

Even though *tsggplot* supports *mts* and single time series, we
recommend passing lists of time series to *tsggplot* for the best and
most tested experience. Lists are a convenient way to add legends to
time series charts, as *tsggplot* automatically uses the names of list
elements in its legend. You may also define your lists ad hoc within the
*tsggplot* call like so:

``` r

tsggplot(list(
  "Time Series 1" = ts1,
  "Time Series 2" = ts2
))
```

![](tsggplot_files/figure-html/unnamed-chunk-6-1.png)

### Auto-scale grids are there to help you, how to configure them!

By default, the top 15 percent of the outermost grid is kept clear of
lines and bars (*y_tick_margin*). The following example raises this
margin to an exaggerated 70 percent, which adds an extra grid line at
the top.

``` r

tsggplot(short,
  theme = init_tsggplot_theme(y_tick_margin = .7)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-7-1.png)

### Manual value ticks

Often you just want to have a fixed scale, e.g., for an index that
ranges from 0 to 100. Use the `manual_value_ticks_l` and
`manual_value_ticks_r` arguments to specify manual ticks and grids. If
you use two y-axes, make sure both manual value tick vectors are of the
same length.

``` r

tsggplot(list(Passengers = AirPassengers),
  manual_value_ticks_l = seq(0, 700, by = 100)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-8-1.png)

### Fan Charts: Plotting Confidence Intervals

*tsggplot* can assign confidence intervals to every time series line.
Choose the line and confidence level and define an upper and lower bound
*ts* object to draw shaded confidence bounds around a respective series.
A confidence interval definition is a nested list. For the sake of clear
code, define the CI list separately:

``` r

fit <- arima(UKDriverDeaths, order = c(1, 0, 0), seasonal = c(1, 0, 0))
fc <- predict(fit, n.ahead = 24)

ci <- list(
  "Forecast" = list(
    "80" = list(
      lb = fc$pred - qnorm(0.9) * fc$se,
      ub = fc$pred + qnorm(0.9) * fc$se
    ),
    "95" = list(
      lb = fc$pred - qnorm(0.975) * fc$se,
      ub = fc$pred + qnorm(0.975) * fc$se
    )
  )
)

tsggplot(
  list(
    "Driver deaths" = window(UKDriverDeaths, start = c(1980, 1)),
    "Forecast" = fc$pred
  ),
  ci = ci
)
```

![](tsggplot_files/figure-html/unnamed-chunk-9-1.png)

Notice that *tsggplot* does **not** do any forecasting or estimation of
confidence bands. It takes time series as upper and lower bounds and
assigns them to a particular series, so it is agnostic of the estimation
method.

### Stacked Bar Chart

Sometimes we want to display time series as bar charts. Most plotting
engines understand bar charts as something that has a categorical
x-axis. So even if you have time on the x-axis, periods are treated as
categories, which implies that a bar is centered above the category tick
for that period. *tsggplot* treats the x-axis for bar charts as
continuous and allows a quarterly series to truly represent an entire
quarter. Note that stacked bar charts imply that all involved series
have the same frequency.

``` r

tsggplot(tsb1, tsb2, tsb3,
  left_as_bar = TRUE,
  auto_legend = FALSE
)
```

![](tsggplot_files/figure-html/unnamed-chunk-10-1.png)

### Sum as line in stacked bar charts

One of the reasons for using bar charts with time series is to add up
positive and negative contributions. In this case it is also helpful to
plot the sum of the components on a per period basis. The following
draws a line on top of the bars that represents the sum.

``` r

tsggplot(tsl,
  left_as_bar = TRUE,
  manual_value_ticks_l = seq(-40, 80, by = 20),
  auto_legend = FALSE,
  theme = init_tsggplot_theme(sum_as_line = TRUE)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-11-1.png)

### Stacked bar charts with different start and end dates

It is even possible to produce stacked bar charts from time series of
different start and end dates.

``` r

tsb4 <- ts(runif(30, -40, 10), start = c(2005, 1), frequency = 4)
tsggplot(tsb1, tsb2, tsb3, tsb4,
  left_as_bar = TRUE,
  auto_legend = FALSE
)
```

![](tsggplot_files/figure-html/unnamed-chunk-12-1.png)

### Grouped bar charts

When different variables share the same scale but cannot be aggregated,
we want to display time series bars next to each other instead of
stacking them. In **tsggplot** stacking is the default, but it can be
changed using the *group_bar_chart* parameter.

``` r

tsg1 <- ts(runif(20, -30, 20), start = c(2010, 1), frequency = 12)
tsg2 <- ts(runif(20, 0, 50), start = c(2010, 1), frequency = 12)
tsg3 <- ts(runif(20, 0, 50), start = c(2010, 1), frequency = 12)
tsggplot(tsg1, tsg2, tsg3,
  left_as_bar = TRUE,
  group_bar_chart = TRUE,
  auto_legend = FALSE
)
```

![](tsggplot_files/figure-html/unnamed-chunk-13-1.png)

The padding between grouped bars can be adjusted using the **bar_gap**
theme parameter.

### Stacked Area Charts

Stacked area charts are another way of stacking time series. They might
be more illustrative than stacked bar charts, but are subject to certain
limitations: plots always start at zero and all series need to be either
positive or negative.

``` r

bands <- lapply(
  setNames(1987:1990, paste0("ts", 1:4)),
  function(s) ts(runif(60, 1, 3), start = c(s, 1), frequency = 12)
)
tsggplot(bands, left_as_band = TRUE)
```

![](tsggplot_files/figure-html/unnamed-chunk-14-1.png)

### Multiple Y-axes with different scales (line charts)

In order to compare indicators it’s convenient in some domains to plot
two time series of completely different scale against each other, e.g.,
a count and a price. Whenever the absolute level is not overly
interesting but rather the lead-lag structure and the co-movement, two
y-axes with different scales are popular. Hence *tsggplot* has a second
argument, *tsr* (time series right), which takes either an object of
class ts or a list of time series.

``` r

tsggplot(UKDriverDeaths,
  tsr = Seatbelts[, "PetrolPrice"], auto_legend = FALSE
)
```

![](tsggplot_files/figure-html/unnamed-chunk-15-1.png)

### Multiple Y-axes with different scales (bar and line charts)

Sometimes you want a bar chart on one axis and a line chart on the
other. Provide time series to both the `...` argument and the `tsr`
argument and choose *left_as_bar = TRUE*. Note that the line chart is
automatically moved to the middle of the quarterly bar.

``` r

tsr1 <- ts(runif(30, -4, 6), start = c(2010, 1), frequency = 4)
tsggplot(tsb1, tsb2, tsb3,
  tsr = tsr1,
  left_as_bar = TRUE,
  auto_legend = FALSE
)
```

![](tsggplot_files/figure-html/unnamed-chunk-16-1.png)

### Y-Grids: automatic vs. manual

*tsggplot* tries to guess a reasonable number of ticks (and horizontal
grids). This can be tricky when several time series and multiple axes
are involved. *tsggplot’s* standard procedure uses value ranges and a
logarithm based algorithm to find the order of magnitude of a scale. It
then tries a number of reasonable tick counts and chooses a suitable
one. If there is more than one y-axis, the choice is passed on to the
other axis.

### Using another function

The number of ticks and grids may come down to a matter of personal
taste. Hence, *tsggplot* not only lets you set grids manually, you can
also pass your own R function that returns a vector of ticks to the
`find_ticks_function` argument. Currently the range and the potential
tick count are the fixed arguments to these functions.

### Tweaking the defaults: Themes

Font size, line color, bar color, grid color, show or not show grid, and
a plethora of other options would lead to a ton of parameters. If you
had to specify all of those, it would be time consuming to create a
quick explorative plot. So *tsggplot* provides defaults for many
parameters and stores them in lists called themes. To tweak a default,
initialize the default theme, tweak a single list element and pass the
entire theme to *tsggplot*. By doing so you can also define properties
of multiple plots by passing the new theme to each *tsggplot* call.

``` r

def_theme <- init_tsggplot_theme()
names(def_theme)
```

    ##  [1] "axis.line.x"               "axis.line.y"              
    ##  [3] "axis.line.y.left"          "axis.line.y.right"        
    ##  [5] "axis.minor.ticks.length"   "axis.minor.ticks.x.bottom"
    ##  [7] "axis.text"                 "axis.text.x"              
    ##  [9] "axis.text.x.pos"           "axis.text.y.left"         
    ## [11] "axis.text.y.right"         "axis.ticks.length"        
    ## [13] "axis.ticks.x.bottom"       "axis.ticks.y"             
    ## [15] "text"                      "linetype"                 
    ## [17] "linewidth"                 "legend.justification"     
    ## [19] "legend.position"           "legend.title"             
    ## [21] "panel.background"          "panel.grid.major.x"       
    ## [23] "panel.grid.major.y"        "panel.grid.minor"         
    ## [25] "plot.title"                "plot.subtitle"            
    ## [27] "plot.caption"              "plot.tag"                 
    ## [29] "sum_as_line"               "sum_legend"               
    ## [31] "sum_line_color"            "sum_line_linetype"        
    ## [33] "sum_line_linewidth"        "axis_x_label_dt"          
    ## [35] "axis_x_tick_dt"            "axis_x_pad"               
    ## [37] "axis_x_date_ticks"         "band_fill_color"          
    ## [39] "bar_border_color"          "bar_border_linewidth"     
    ## [41] "bar_fill_color"            "bar_gap"                  
    ## [43] "ci_alpha"                  "ci_bar_color"             
    ## [45] "ci_bar_linewidth"          "ci_bar_width"             
    ## [47] "ci_colors"                 "ci_legend_label"          
    ## [49] "fill_up_start"             "fill_year_with_nas"       
    ## [51] "grids_x_count"             "grids_x_count_strict"     
    ## [53] "highlight_window"          "highlight_window_alpha"   
    ## [55] "highlight_window_color"    "highlight_window_end"     
    ## [57] "highlight_window_freq"     "highlight_window_start"   
    ## [59] "legend_all_left"           "line_colors"              
    ## [61] "line_to_middle"            "NA_continue_line"         
    ## [63] "point_symbol"              "preferred_y_gap_sizes"    
    ## [65] "quarterly_ticks"           "range_must_not_cross_zero"
    ## [67] "show_points"               "x_tick_text_color"        
    ## [69] "x_tick_text_fontface"      "x_tick_text_margin"       
    ## [71] "x_tick_text_size"          "y_range_min_size"         
    ## [73] "y_tick_force_integers"     "y_tick_margin"            
    ## [75] "yearly_ticks"

Please take a look at the help file
([`?init_tsggplot_theme`](https://timothymerlin.github.io/tsggplot/reference/init_tsggplot_theme.md))
for a comprehensive list and documentation of all theme parameters. The
hand-picked examples below should give you an idea of what you can do
with themes.

#### Highlight windows: mark a period

Let’s assume the last 2 years of the time series are a forecast which
should be highlighted by a shaded area behind the actual series. If you
know in advance which default parameter – in this case *highlight_window
= FALSE* – you want to overwrite, do so right in your call to
*init_tsggplot_theme*.

``` r

tsggplot(tsb1, tsb2, tsb3,
  left_as_bar = TRUE,
  theme = init_tsggplot_theme(highlight_window = TRUE)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-18-1.png)

#### Adjust the highlight window

Set `highlight_window_start`/`highlight_window_end` (`c(year, period)`
pairs) to highlight a specific window instead of the default last 2
years.

``` r

nt <- init_tsggplot_theme(highlight_window = TRUE)
nt$highlight_window_start <- c(2013, 1)
nt$highlight_window_end <- c(2013, 4)
tsggplot(tsb1, tsb2,
  theme = nt
)
```

![](tsggplot_files/figure-html/unnamed-chunk-19-1.png)

#### Add a Box Around Your Plot

Any `ggplot2` theme element works, since `tsggplot`’s theme is a regular
`ggplot2` theme underneath – here, `panel.border`.

``` r

tt <- init_tsggplot_theme(
  panel.border = ggplot2::element_rect(
    colour = "black", fill = NA, linewidth = 2
  )
)
tsggplot(tsb1, tsb2, tsb3,
  tsr = tsr1,
  left_as_bar = TRUE,
  theme = tt
)
```

![](tsggplot_files/figure-html/unnamed-chunk-20-1.png)

#### Change line types…

Note how you can simply change existing themes:

``` r

tt$linetype <- c(3, 2, 1)
tsggplot(tsb1, tsb2, tsb3,
  theme = tt
)
```

![](tsggplot_files/figure-html/unnamed-chunk-21-1.png)

#### Missing values (NA handling)

By default a gap in the series just breaks the line. `NA_continue_line`
draws through gaps instead, and `show_points` marks each observation.

``` r

tsggplot(missings,
  theme = init_tsggplot_theme(
    NA_continue_line = TRUE,
    show_points = TRUE
  )
)
```

![](tsggplot_files/figure-html/unnamed-chunk-22-1.png)

#### Fill up Year With NAs

`fill_year_with_nas` defaults to `TRUE`, padding the axis out to the
full calendar year even if the series doesn’t span it yet.

``` r

tsggplot(ts2)
```

![](tsggplot_files/figure-html/unnamed-chunk-23-1.png)

Turn it off to show only the actual data range instead.

``` r

tsggplot(ts2,
  theme = init_tsggplot_theme(fill_year_with_nas = FALSE)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-24-1.png)

### Legends

`tsggplot` builds the legend automatically from whatever names your
series already have.

#### Assign Names to Single Objects

Name each series directly in the call to control its legend label.

``` r

tsggplot(
  "An arbitrary ts object" = ts1,
  "another ts object" = ts2
)
```

![](tsggplot_files/figure-html/unnamed-chunk-25-1.png)

#### Legends Based on Names of List Elements

A named list works the same way – the legend uses the list’s own names.

``` r

names(bands)
```

    ## [1] "ts1" "ts2" "ts3" "ts4"

``` r

tsggplot(bands)
```

![](tsggplot_files/figure-html/unnamed-chunk-27-1.png)

#### Legends: multiple columns

Spread the legend across multiple columns with `legend_col`.

``` r

tsggplot(min_li,
  theme = init_tsggplot_theme(legend_col = 2)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-28-1.png)

#### Legends for Left and Right Y-Axis Series

When a `tsr` (right-axis) series is present, its legend entries are
grouped separately from the left-axis series’ legend entries – both
still sit below the plot, but as two distinct groups, so you can tell at
a glance which series belongs to which axis without adding suffixes like
“(right scale)”. Pass `legend_all_left = TRUE` (a
[`init_tsggplot_theme()`](https://timothymerlin.github.io/tsggplot/reference/init_tsggplot_theme.md)
parameter) to merge both groups back into a single legend instead.

``` r

tsggplot(list("Driver deaths" = UKDriverDeaths),
  tsr = list("Petrol price" = Seatbelts[, "PetrolPrice"])
)
```

![](tsggplot_files/figure-html/unnamed-chunk-29-1.png)

#### Line Breaks in Legends

A `\n` in a series name wraps its legend label onto multiple lines.

``` r

tsggplot("Some like\n loooong legends\n with so many words" = ts1)
```

![](tsggplot_files/figure-html/unnamed-chunk-30-1.png)

#### Remember: auto_legend = FALSE

Pass `auto_legend = FALSE` to turn the legend off entirely.

``` r

tsggplot(list(Passengers = AirPassengers), auto_legend = FALSE)
```

![](tsggplot_files/figure-html/unnamed-chunk-31-1.png)

## Working with xts and zoo objects

In addition to `ts`/`mts` objects, `tsggplot` accepts `xts` and `zoo`
objects directly, which is convenient for data that doesn’t fit neatly
into `ts`’s regular-period model – daily, weekly, or even hourly
observations.

``` r

library(xts)
library(zoo)

deaths_xts <- as.xts(UKDriverDeaths)
tsggplot(list("Driver deaths" = deaths_xts))
```

![](tsggplot_files/figure-html/unnamed-chunk-32-1.png)

### Supported frequencies

`tsggplot` supports `xts` series at daily, weekly, monthly, quarterly,
yearly, and hourly frequency, each with an appropriate x-axis.

``` r

weekly_idx <- seq(as.Date("2020-01-06"), as.Date("2023-01-01"), by = "week")
weekly_xts <- xts(cumsum(rnorm(length(weekly_idx))), order.by = weekly_idx)
tsggplot(list("Weekly series" = weekly_xts))
```

![](tsggplot_files/figure-html/unnamed-chunk-33-1.png)

``` r

yearly_idx <- as.Date(paste0(2000:2023, "-01-01"))
yearly_xts <- xts(cumsum(rnorm(length(yearly_idx))), order.by = yearly_idx)
tsggplot(list("Yearly series" = yearly_xts))
```

![](tsggplot_files/figure-html/unnamed-chunk-34-1.png)

``` r

hourly_idx <- seq(as.POSIXct("2023-01-01 00:00", tz = "UTC"),
  as.POSIXct("2023-01-05 00:00", tz = "UTC"),
  by = "hour"
)
hourly_xts <- xts(cumsum(rnorm(length(hourly_idx))), order.by = hourly_idx)
# fill_year_with_nas defaults to TRUE and pads the axis to a full year;
# turned off here since this example only spans a few days
tsggplot(list("Hourly series" = hourly_xts),
  theme = init_tsggplot_theme(fill_year_with_nas = FALSE)
)
```

![](tsggplot_files/figure-html/unnamed-chunk-35-1.png)

#### Highlight windows on a date/datetime x-axis

For daily/weekly/hourly xts series, pass a date string instead of the
`c(year, period)` pair used above:

``` r

tsggplot(list("Hourly series" = hourly_xts),
  theme = init_tsggplot_theme(
    fill_year_with_nas = FALSE,
    highlight_window = TRUE,
    highlight_window_start = "2023-01-03",
    highlight_window_end = "2023-01-04"
  )
)
```

![](tsggplot_files/figure-html/unnamed-chunk-36-1.png)

### zoo objects

A plain `zoo` object works the same way – it’s converted to `xts`
internally and produces identical output.

``` r

deaths_zoo <- as.zoo(UKDriverDeaths)
tsggplot(list("Driver deaths" = deaths_zoo))
```

![](tsggplot_files/figure-html/unnamed-chunk-37-1.png)

Note that a multi-column `xts`/`zoo` object passed directly isn’t split
into one series per column (unlike `mts`) – pass multiple series as a
named list instead, as in the examples above.

## Export your chart to .pdf

To save a **tsggplot** chart to a .pdf document, set
`output_format = "pdf"` and give a file name in `save`. The other
elements of `save` are passed on to
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

``` r

tsggplot(list(Passengers = AirPassengers),
  output_format = "pdf",
  save = list(filename = "passengers.pdf", width = 297, height = 167, units = "mm")
)
```

Do not wrap the call in [`pdf()`](https://rdrr.io/r/grDevices/pdf.html)
and [`dev.off()`](https://rdrr.io/r/grDevices/dev.html) calls when using
the `output_format = "pdf"` option.

## Frequently asked questions (FAQs)

### 1. Can I combine **tsggplot** with regular **ggplot2** code?

Yes, **tsggplot** is based on ggplot2. You can add enhancements to the
plot by passing the figure to subsequent ggplot2 calls.

### 2. How can I change the colors of my lines, bars and areas?

There are pre-defined vectors for the different chart types, all easy to
adjust:

``` r

init_tsggplot_theme(
  band_fill_color = c("#FF0000", "#00FF00"),
  line_colors = c("#FF0000", "#00FF00"),
  bar_fill_color = c("#FF0000", "#00FF00")
)
```
