qu <- ts(c(1, 2, 3, 2, 4, 3, 5, 4), start = c(2024, 1), frequency = 4)
long_l <- seq(-1.39988550330582, 6.2, length.out = 5)
long_r <- seq(97.9923294572034, 106, length.out = 5)

labels_of <- function(p, side = "y") {
  as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]][[side]]$get_labels())
}

chart <- function(...) {
  tsggplot(list(A = qu),
    tsr = list(B = qu + 99), manual_value_ticks_l = long_l,
    manual_value_ticks_r = long_r, theme = init_tsggplot_theme(...)
  )
}

test_that("long tick labels are shortened, at the same positions", {
  p <- chart()
  expect_equal(labels_of(p), c("-1.4", "0.5", "2.4", "4.3", "6.2"))
  expect_equal(labels_of(p, "y.sec"), c("98", "100", "102", "104", "106"))
  expect_equal(attr(p, "tsggplot_meta")$left_y$y_ticks, long_l)
  breaks <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_breaks()
  expect_equal(as.numeric(breaks), long_l)
})

test_that("short tick labels are left alone", {
  for (ticks in list(
    c(0, 0.25, 0.5), c(0, 1.25, 2.5), c(0, 1e6, 2e6), c(0, 2e-5, 4e-5),
    c(-0.1, 0, 0.1) + 0.2 - 0.2, 5, c(0, 0)
  )) {
    expect_identical(y_tick_labels(ticks), ticks)
  }
  # long, but needed to tell the ticks apart
  expect_equal(y_tick_labels(c(1000000, 1000001)), c("1000000", "1000001"))
  expect_equal(y_tick_labels(c(1000.125, 1000.25)), c("1000.125", "1000.25"))
})

test_that("a tick that is almost zero is labelled 0", {
  ticks <- seq(-0.3, 0.3, 0.1)
  expect_false(ticks[4] == 0)
  p <- tsggplot(list(A = qu / 20),
    tsr = list(B = qu / 20), manual_value_ticks_l = ticks, manual_value_ticks_r = ticks
  )
  expected <- c("-0.3", "-0.2", "-0.1", "0", "0.1", "0.2", "0.3")
  expect_equal(labels_of(p), expected)
  expect_equal(labels_of(p, "y.sec"), expected)
  layout <- plotly::plotly_build(tsggplotly(p))$x$layout
  expect_equal(as.character(layout$yaxis2$ticktext), expected)
  # small, but not next to the others
  expect_equal(y_tick_labels(c(0, 1e-12, 2e-12)), c(0, 1e-12, 2e-12))
})

test_that("y_tick_digits sets the decimals of both or each axis", {
  p <- chart(y_tick_digits = 1)
  expect_equal(labels_of(p), c("-1.4", "0.5", "2.4", "4.3", "6.2"))
  expect_equal(labels_of(p, "y.sec"), c("98.0", "100.0", "102.0", "104.0", "106.0"))

  p <- chart(y_tick_digits = c(2, 0))
  expect_equal(labels_of(p), c("-1.40", "0.50", "2.40", "4.30", "6.20"))
  expect_equal(labels_of(p, "y.sec"), c("98", "100", "102", "104", "106"))

  p <- chart(y_tick_digits = c(NA, 0))
  expect_equal(labels_of(p)[1], "-1.4")
  expect_equal(labels_of(p, "y.sec")[1], "98")

  # no negative zero
  expect_equal(y_tick_labels(c(-0.001, 1), 1), c("0.0", "1.0"))
})

test_that("wrong y_tick_digits are an error", {
  for (digits in list(-1, 1.5, "1", 1:3, numeric(0))) {
    expect_error(chart(y_tick_digits = digits), "`y_tick_digits` must be")
  }
})

test_that("y_tick_digits can be named, in any order", {
  p <- chart(y_tick_digits = c(right = 0, left = 2))
  expect_equal(labels_of(p)[1], "-1.40")
  expect_equal(labels_of(p, "y.sec")[1], "98")
  # the other axis has the default
  p <- chart(y_tick_digits = c(right = 1))
  expect_equal(labels_of(p)[1], "-1.4")
  expect_equal(labels_of(p, "y.sec")[1], "98.0")
  # names that have nothing to do with the axes are ignored
  digits <- c(gdp = 1, cpi = 0)
  expect_equal(labels_of(chart(y_tick_digits = digits["gdp"]), "y.sec")[1], "98.0")
  p <- chart(y_tick_digits = digits)
  expect_equal(labels_of(p)[1], "-1.4")
  expect_equal(labels_of(p, "y.sec")[1], "98")
  expect_error(chart(y_tick_digits = c(left = 1, rigth = 0)), "names of `y_tick_digits`")
  expect_error(chart(y_tick_digits = c(left = 1, left = 0)), "names of `y_tick_digits`")
})

test_that("y_tick_format makes the labels of both or each axis", {
  percent <- function(x) paste0(round(x, 1), "%")
  default <- chart()

  p <- chart(y_tick_format = percent)
  expect_equal(labels_of(p), c("-1.4%", "0.5%", "2.4%", "4.3%", "6.2%"))
  expect_equal(labels_of(p, "y.sec"), c("98%", "100%", "102%", "104%", "106%"))
  expect_equal(attr(p, "tsggplot_meta")$right_y$y_ticks, long_r)

  for (format in list(list(right = percent), list(NULL, percent), list(right = percent, left = NULL))) {
    p <- chart(y_tick_format = format, y_tick_digits = c(2, 5))
    expect_equal(labels_of(p)[1], "-1.40")
    expect_equal(labels_of(p, "y.sec")[1], "98%")
  }
  p <- chart(y_tick_format = list(left = percent))
  expect_equal(labels_of(p)[1], "-1.4%")
  expect_equal(labels_of(p, "y.sec"), labels_of(default, "y.sec"))

  # gets the exact ticks, but 0 for one that is almost 0
  seen <- NULL
  p <- tsggplot(list(A = qu / 20), manual_value_ticks_l = seq(-0.3, 0.3, 0.1), theme = init_tsggplot_theme(
    y_tick_format = function(x) {
      seen <<- x
      ifelse(x == 0, NA, x)
    }
  ))
  expect_equal(seen, seq(-0.3, 0.3, 0.1))
  expect_identical(seen[4], 0)
  expect_equal(labels_of(p)[4], "")
})

test_that("wrong y_tick_format are an error", {
  f <- function(x) x
  for (format in list("k", list(f), list(f, f, f), list(left = "k"), list())) {
    expect_error(chart(y_tick_format = format), "`y_tick_format` must be")
  }
  expect_error(chart(y_tick_format = list(top = f)), "names of `y_tick_format`")
  expect_error(chart(y_tick_format = list(right = function(x) "k")), "5 for the right axis, not 1")
})

test_that("tsggplotly() shows the labels of y_tick_format", {
  k <- function(x) paste0(round(x / 1000, 1), "k")
  p <- tsggplot(list(A = qu),
    tsr = list(B = qu * 1000), manual_value_ticks_l = c(0, 3, 6), manual_value_ticks_r = c(0, 3000, 6000),
    theme = init_tsggplot_theme(y_tick_format = list(right = k))
  )
  layout <- plotly::plotly_build(tsggplotly(p))$x$layout
  expect_equal(as.character(layout$yaxis$ticktext), c("0", "3", "6"))
  expect_equal(as.character(layout$yaxis2$ticktext), c("0k", "3k", "6k"))
})

test_that("tsggplotly() shows the same labels", {
  layout <- plotly::plotly_build(tsggplotly(chart(y_tick_digits = c(2, 0))))$x$layout
  expect_equal(as.character(layout$yaxis$ticktext), c("-1.40", "0.50", "2.40", "4.30", "6.20"))
  expect_equal(as.character(layout$yaxis2$ticktext), c("98", "100", "102", "104", "106"))
  expect_equal(as.numeric(layout$yaxis2$tickvals), long_r)

  p <- tsggplot(list(A = qu), tsr = list(B = qu * 10))
  expect_null(plotly::plotly_build(tsggplotly(p))$x$layout$yaxis2$ticktext)
})
