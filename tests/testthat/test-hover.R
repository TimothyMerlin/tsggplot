qu <- ts(c(1.234, 2.5, -0.25, 3), start = c(2023, 1), frequency = 4)
quarters <- paste("2023", c("Q1", "Q2", "Q3", "Q4"))

# hover text by trace, as character(0) for those without hover
hover_of <- function(p, ...) {
  traces <- plotly::plotly_build(tsggplotly(p, ...))$x$data
  text <- lapply(traces, function(d) if (identical(d$hoverinfo, "skip")) character() else as.vector(d$text))
  setNames(text, vapply(traces, function(d) d$name %||% "", character(1)))
}

test_that("hover shows the series, period and value of lines on both axes (#4)", {
  hover <- hover_of(tsggplot(list(A = qu), tsr = list(B = qu * 100)))
  expect_equal(hover$A, paste0("A<br>", quarters, ": ", c("1.23", "2.50", "-0.25", "3.00")))
  expect_equal(hover$B, paste0("B<br>", quarters, ": ", c("123.40", "250.00", "-25.00", "300.00")))
})

test_that("hover shows the true values in bar charts with a right axis (#4)", {
  tsr <- list(B = qu * 100, A = qu * 10)
  for (group in c(TRUE, FALSE)) {
    for (mode in c("thin", "auto")) {
      p <- tsggplot(list(A = qu, C = 2 * qu), tsr = tsr, left_as_bar = TRUE, group_bar_chart = group)
      hover <- hover_of(p, x_tick_mode = mode)
      expect_equal(hover$C, paste0("C<br>", quarters, ": ", c("2.47", "5.00", "-0.50", "6.00")))
      expect_equal(hover$B, paste0("B<br>", quarters, ": ", c("123.40", "250.00", "-25.00", "300.00")))
      # the same name on both axes
      a <- hover[names(hover) == "A"]
      expect_equal(a[[1]], paste0("A<br>", quarters, ": ", c("1.23", "2.50", "-0.25", "3.00")))
      expect_equal(a[[2]], paste0("A<br>", quarters, ": ", c("12.34", "25.00", "-2.50", "30.00")))
    }
  }
})

test_that("hover of the sum line and of areas (#4)", {
  sum_text <- paste0(quarters, ": ", c("2.47", "5.00", "-0.50", "6.00"))
  theme <- init_tsggplot_theme(sum_as_line = TRUE)
  p <- tsggplot(list(A = qu, C = qu), left_as_bar = TRUE, theme = theme)
  expect_equal(hover_of(p)$sum, paste0("sum<br>", sum_text))

  theme["sum_legend"] <- list(NULL)
  p <- tsggplot(list(A = qu, C = qu), left_as_bar = TRUE, theme = theme)
  expect_equal(hover_of(p)[[3]], sum_text)

  # the series' own value, not the stacked one, and none where it has none
  late <- window(abs(qu), start = c(2023, 3))
  p <- tsggplot(list(A = abs(qu), C = late), left_as_band = TRUE)
  for (mode in c("thin", "auto")) {
    traces <- plotly::plotly_build(tsggplotly(p, x_tick_mode = mode))$x$data
    expect_equal(vapply(traces, `[[`, character(1), "hoverinfo"), c("skip", "skip", "text", "text"))
    # only along the top edges: the bottom one of C is the top one of A
    expect_equal(as.vector(traces[[3]]$text), paste0("A<br>", quarters, ": ", c("1.23", "2.50", "0.25", "3.00")))
    expect_equal(as.numeric(traces[[3]]$y), as.numeric(abs(qu)))
    expect_equal(as.vector(traces[[4]]$text), paste0("C<br>", quarters[3:4], ": ", c("0.25", "3.00")))
    expect_equal(as.numeric(traces[[4]]$y), 2 * as.numeric(late))
    expect_equal(as.numeric(traces[[4]]$x), as.numeric(traces[[3]]$x)[3:4])
    # invisible and not in the legend
    expect_equal(traces[[3]]$opacity, 0)
    expect_false(traces[[3]]$showlegend)
  }
})

test_that("hover of daily series in a chart with hourly ones (#4)", {
  hourly <- xts::xts(1:72, as.POSIXct("2023-06-01", tz = "UTC") + 3600 * 0:71)
  daily <- xts::xts(c(5, 9, 7), as.Date("2023-06-01") + 0:2)
  text <- paste0("D<br>2023-06-0", 1:3, ": ", c("5.00", "9.00", "7.00"))
  expect_equal(hover_of(tsggplot(list(D = daily), tsr = list(H = hourly), left_as_bar = TRUE))$D, text)
  expect_equal(hover_of(tsggplot(list(H = hourly), tsr = list(D = daily)))$D, text)
})

test_that("series names with parentheses or numbers aren't cut off (#4)", {
  tsl <- list("GDP (real)" = abs(qu), "Sector, 2" = abs(qu) + 1)
  for (args in list(list(), list(left_as_bar = TRUE), list(left_as_band = TRUE))) {
    traces <- plotly::plotly_build(tsggplotly(do.call(tsggplot, c(list(tsl), args))))$x$data
    expect_equal(vapply(traces[1:2], `[[`, character(1), "name"), names(tsl))
    text <- unlist(lapply(traces, function(d) if (d$hoverinfo == "text") d$text[1]))
    expect_equal(as.vector(text), paste0(names(tsl), "<br>2023 Q1: ", c("1.23", "2.23")))
  }
})

test_that("missing values don't shift the hover text (#4)", {
  x <- qu
  x[2] <- NA
  for (continue in c(TRUE, FALSE)) {
    p <- tsggplot(list(A = x), theme = init_tsggplot_theme(NA_continue_line = continue))
    expect_equal(setdiff(hover_of(p)$A, ""), paste0("A<br>", quarters[-2], ": ", c("1.23", "-0.25", "3.00")))
  }
  hover <- suppressWarnings(hover_of(tsggplot(list(A = x), left_as_bar = TRUE)))
  text <- hover$A[!is.na(hover$A) & nzchar(hover$A)]
  expect_equal(text, paste0("A<br>", quarters[-2], ": ", c("1.23", "-0.25", "3.00")))
})

test_that("periods are labelled by frequency (#4)", {
  expect_equal(period_labels(ts(1:2, start = 2020)), c("2020", "2021"))
  expect_equal(period_labels(ts(1:2, start = c(2020, 4), frequency = 4)), c("2020 Q4", "2021 Q1"))
  expect_equal(period_labels(ts(1:2, start = c(2020, 12), frequency = 12)), c("2020-12", "2021-01"))

  on <- function(...) xts::xts(seq_along(c(...)), c(...))
  day <- as.Date("2023-01-02")
  expect_equal(period_labels(on(day, day + 1)), c("2023-01-02", "2023-01-03"))
  expect_equal(period_labels(on(day, day + 7)), c("2023-01-02", "2023-01-09"))
  expect_equal(period_labels(on(day)), "2023-01-02")
  expect_equal(period_labels(on(as.Date(c("2022-03-31", "2022-06-30")))), c("2022 Q1", "2022 Q2"))
  # counts as yearly for xts
  expect_equal(
    period_labels(on(as.Date(c("2022-01-01", "2022-07-01", "2023-01-01")))),
    c("2022 Q1", "2022 Q3", "2023 Q1")
  )
  midnight <- as.POSIXct("2023-01-02", tz = "Europe/Zurich")
  expect_equal(period_labels(on(midnight, midnight + 3600)), c("2023-01-02 00:00", "2023-01-02 01:00"))
  expect_equal(period_labels(on(midnight, midnight + 86400)), c("2023-01-02", "2023-01-03"))
})

test_that("hover text on date axes, also with dynamicTicks (#4)", {
  daily <- xts::xts(c(1, 3, 2), as.Date("2023-01-02") + 0:2)
  text <- paste0("D<br>2023-01-0", 2:4, ": ", c("1.00", "3.00", "2.00"))
  for (bar in c(TRUE, FALSE)) {
    p <- tsggplot(list(D = daily), left_as_bar = bar)
    expect_equal(hover_of(p)$D, text)
    expect_equal(hover_of(p, x_tick_mode = "auto")$D, text)
    expect_equal(hover_of(p, dynamicTicks = TRUE)$D, text)
  }
})

test_that("hover_digits and hover_format (#4)", {
  p <- tsggplot(list("A" = qu), tsr = list(B = qu * 100))
  hover <- hover_of(p, hover_digits = c(right = 0, left = 1), hover_format = "%period%: %value%")
  expect_equal(hover$A[1:2], c("2023 Q1: 1.2", "2023 Q2: 2.5"))
  expect_equal(hover$B[1:2], c("2023 Q1: 123", "2023 Q2: 250"))
  expect_equal(hover_of(p, hover_format = "%value%% (%series%)")$A[1], "1.23% (A)")
  # no negative zero
  expect_equal(hover_text("%value%", "A", "2023", -0.001, 2), "0.00")

  for (digits in list(-1, 1.5, "2", NA, c(1, 2), c(left = 1), c(left = 1, middle = 2))) {
    expect_error(tsggplotly(p, hover_digits = digits), "`hover_digits` must be")
  }
  expect_error(tsggplotly(p, hover_format = c("a", "b")), "`hover_format` must be")
})

test_that("added text has no hover, added lines keep plotly's (#4)", {
  p <- tsggplot(list(A = qu), theme = init_tsggplot_theme(show_points = TRUE)) +
    ggplot2::annotate("text", x = 2023.5, y = 1, label = "note") +
    ggplot2::geom_line(ggplot2::aes(x, y), data = data.frame(x = c(2023, 2024), y = 1.5))
  traces <- plotly::plotly_build(tsggplotly(p))$x$data
  hover <- vapply(traces, function(d) d$hoverinfo, character(1))
  # the line, its points, the note and the added line
  expect_equal(hover, c("text", "skip", "skip", "text"))
  expect_match(traces[[4]]$text[1], "y: 1.5")
})

test_that("added points keep their hover, also on a line (#4)", {
  point <- ggplot2::geom_point(ggplot2::aes(x, y), data = data.frame(x = 2023.375, y = 2.5))
  for (args in list(
    list(), list(left_as_bar = TRUE),
    list(theme = init_tsggplot_theme(show_points = TRUE))
  )) {
    p <- do.call(tsggplot, c(list(list(A = qu)), args)) + point
    expect_no_warning(traces <- plotly::plotly_build(tsggplotly(p))$x$data)
    added <- traces[[length(traces)]]
    expect_equal(added$hoverinfo, "text")
    expect_match(added$text[1], "y: 2.5")
  }
})
