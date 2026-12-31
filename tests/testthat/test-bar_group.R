y <- ts(c(1, 3, 2, -4, 2, 3, 1, 2), start = c(2024, 1), frequency = 4)
z <- ts(c(2, 1, 3, 1, -1, 2, 2, 4), start = c(2024, 1), frequency = 4)
pad <- function(x, keep) {
  x[-keep] <- NA
  x
}
forecasts <- list(
  "A data" = pad(y, 1:4), "A forecast" = pad(y, 5:8),
  "B data" = pad(z, 1:4), "B forecast" = pad(z, 5:8)
)
by_letter <- c("A", "A", "B", "B")
levels_of <- function(x) list("80" = list(lb = x - 1, ub = x + 1))

layer_data_of <- function(p, geom) {
  is_geom <- vapply(p$layers, function(l) inherits(l$geom, geom), logical(1))
  if (any(is_geom)) ggplot2::ggplot_build(p)$data[is_geom][[1]]
}
# drawn bars from left to right, with the number of their series
bars_of <- function(p) {
  b <- layer_data_of(p, "GeomCol")
  b <- b[!is.na(b$xmin) & b$ymin != b$ymax, ]
  b[order(b$xmin, b$group), c("xmin", "xmax", "ymin", "ymax", "group")]
}
chart <- function(tsl = forecasts, bar_group = by_letter, ...) {
  tsggplot(tsl, left_as_bar = TRUE, bar_group = bar_group, ...)
}

test_that("each group has one place per period, before and after the switch", {
  b <- bars_of(chart())
  expect_equal(nrow(b), 16)
  # as for two grouped series
  two <- bars_of(tsggplot(list(A = y, B = z), left_as_bar = TRUE, group_bar_chart = TRUE))
  expect_equal(b[c("xmin", "xmax", "ymin", "ymax")], two[c("xmin", "xmax", "ymin", "ymax")], ignore_attr = TRUE)
  expect_equal(b$group, c(rep(c(1, 3), 4), rep(c(2, 4), 4)))
})

test_that("series are stacked within their group", {
  tsl <- list(a = y, b = z, c = z, d = y)
  b <- bars_of(chart(tsl, c("x", "x", "y", "y")))
  # in the first group as if it were alone, only narrower
  alone <- bars_of(tsggplot(tsl[1:2], left_as_bar = TRUE))
  first <- b[b$group %in% 1:2, ]
  expect_equal(first[c("ymin", "ymax", "group")], alone[c("ymin", "ymax", "group")], ignore_attr = TRUE)
  # within the period, without overlap
  second <- b[b$group %in% 3:4, ]
  expect_true(all(first$xmax < second$xmin))
  expect_true(all(second$xmax < alone$xmax))

  # the axis has room for the tallest stack, but not for all series
  p <- chart(list(a = y, b = y, c = y, d = y), c("x", "x", "y", "y"))
  range <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range
  expect_lte(range[1], -8)
  expect_gt(range[1], -16)
})

test_that("groups can be named, in any order", {
  named <- c("B forecast" = "B", "B data" = "B", "A data" = "A", "A forecast" = "A")
  b <- bars_of(chart(bar_group = named))
  # B comes first here
  expect_equal(b$group, c(rep(c(3, 1), 4), rep(c(4, 2), 4)))
  expect_equal(bars_of(chart(bar_group = c(1, 1, 2, 2))), bars_of(chart()))
  expect_equal(bars_of(chart(bar_group = factor(by_letter))), bars_of(chart()))
})

test_that("a single group is a stacked chart", {
  expect_equal(bars_of(chart(bar_group = rep("A", 4))), bars_of(tsggplot(forecasts, left_as_bar = TRUE)))
})

test_that("whiskers are at the bar of their group", {
  ci <- list("A forecast" = levels_of(window(y, start = 2025)), "B forecast" = levels_of(window(z, start = 2025)))
  expect_no_warning(p <- chart(ci = ci))
  w <- layer_data_of(p, "GeomErrorbar")
  w <- w[order(w$x), ]
  b <- bars_of(p)
  b <- b[b$group %in% c(2, 4), ]
  expect_equal(w$x, (b$xmin + b$xmax) / 2)
  expect_equal((w$ymin + w$ymax) / 2, ifelse(b$ymax > 0, b$ymax, b$ymin))

  # also for a series without values
  tsl <- forecasts
  tsl[["B forecast"]][] <- NA
  w2 <- layer_data_of(chart(tsl, ci = ci), "GeomErrorbar")
  expect_equal(w2[order(w2$x), "x"], w$x)

  # not on stacks
  expect_warning(
    p <- chart(list(a = y, b = z, c = z), c("x", "x", "y"), ci = list(b = levels_of(z), c = levels_of(z))),
    "ignored for stacked bars: b. Give each its own group"
  )
  expect_equal(nrow(layer_data_of(p, "GeomErrorbar")), length(z))
})

test_that("relative bars are scaled across all groups", {
  b <- bars_of(chart(list(a = y, b = y, c = z), c("x", "x", "y"), relative_bar_chart = TRUE))
  expect_equal(min(b$ymin), -1)
  expect_equal(max(b$ymax[b$group == 3]), 4 / 8)
})

test_that("bars of daily and hourly series stay within their period", {
  daily <- xts::xts(c(1, 2, 3, 2), as.Date("2024-03-01") + 0:3)
  hourly <- xts::xts(c(1, 2, 3, 2), as.POSIXct("2024-03-01", tz = "UTC") + 3600 * 0:3)
  for (x in list(daily, hourly)) {
    period <- if (inherits(zoo::index(x), "Date")) 1 else 3600
    b <- bars_of(chart(list(a = x, b = x, c = x), c("x", "y", "y"), ci = list(a = levels_of(x))))
    expect_equal(as.numeric(unique(b$xmax - b$xmin)), rep(0.9 * 0.9 / 2 * period, length(unique(b$xmax - b$xmin))))
    start <- as.numeric(b$xmin) - rep(as.numeric(zoo::index(x)), each = 3)
    expect_true(all(start > 0 & start < 0.5 * period))
  }
})

test_that("tsggplotly() keeps the places, widths and hover text of the bars", {
  for (mode in c("thin", "auto")) {
    p <- chart()
    traces <- plotly::plotly_build(tsggplotly(p, x_tick_mode = mode))$x$data
    bars <- Filter(function(d) identical(d$type, "bar"), traces)
    expect_equal(vapply(bars, `[[`, character(1), "name"), names(forecasts))
    if (mode == "thin") {
      static <- layer_data_of(p, "GeomCol")
      for (i in seq_along(bars)) {
        s <- static[static$group == i & !is.na(static$xmin), ]
        shown <- !is.na(bars[[i]]$x)
        expect_equal(as.numeric(bars[[i]]$x)[shown], (s$xmin + s$xmax) / 2)
        expect_equal(as.numeric(bars[[i]]$width)[shown], s$xmax - s$xmin)
      }
    }
    text <- unlist(lapply(bars, `[[`, "text"))
    expect_true(all(c("A data<br>2024 Q1: 1.00", "B forecast<br>2025 Q4: 4.00") %in% text))
  }
})

test_that("bar_group is checked", {
  expect_error(chart(bar_group = c("A", "B")), "one group for each of the 4 bar series")
  expect_error(chart(bar_group = c("A", NA, "B", "B")), "one group for each")
  expect_error(chart(bar_group = c(a = 1, b = 1, c = 2, d = 2)), "names of `bar_group` must be")
  expect_error(chart(group_bar_chart = TRUE), "either `bar_group` or `group_bar_chart")
  expect_warning(tsggplot(forecasts[c(1, 3)], bar_group = 1:2), "ignored without `left_as_bar")

  sum <- init_tsggplot_theme(sum_as_line = TRUE)
  expect_warning(p <- chart(theme = sum), "`sum_as_line` is ignored")
  expect_null(layer_data_of(p, "GeomLine"))
  expect_no_warning(chart(list(a = y, b = z), c("x", "x"), theme = sum))
  # once, also if the chart is built twice for tsggplotly()
  warnings <- capture_warnings(chart(theme = sum, tsr = list(R = y * 10)))
  expect_length(warnings, 1)
})

test_that("grouped bars stay grouped if left_as_band is set as well", {
  tsl <- list(a = abs(y), b = abs(z))
  grouped <- function(...) tsggplot(tsl, left_as_bar = TRUE, group_bar_chart = TRUE, ...)
  y_range <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range

  ci <- list(a = levels_of(tsl$a))
  expect_no_warning(both <- grouped(left_as_band = TRUE, ci = ci))
  expect_equal(layer_data_of(both, "GeomErrorbar"), layer_data_of(grouped(ci = ci), "GeomErrorbar"))
  expect_equal(y_range(both), y_range(grouped(ci = ci)))

  relative <- bars_of(grouped(left_as_band = TRUE, relative_bar_chart = TRUE))
  expect_equal(max(relative$ymax), 1)

  # areas are still stacked
  areas <- function(...) y_range(tsggplot(tsl, left_as_band = TRUE, ...))
  expect_equal(areas(group_bar_chart = TRUE), areas())
})

test_that("bar_group works for all kinds of input", {
  expected <- bars_of(chart(list(series_1 = y, series_2 = z, series_3 = y), c(1, 1, 2)))
  expect_equal(bars_of(tsggplot(y, z, y, left_as_bar = TRUE, bar_group = c(1, 1, 2))), expected)
  mts <- cbind(a = y, b = z, c = y)
  expect_equal(bars_of(tsggplot(mts, left_as_bar = TRUE, bar_group = c(a = 1, b = 1, c = 2))), expected)
  x <- lapply(list(y, z, y), xts::as.xts)
  expect_equal(bars_of(tsggplot(x[[1]], x[[2]], x[[3]], left_as_bar = TRUE, bar_group = c(1, 1, 2))), expected)
})
