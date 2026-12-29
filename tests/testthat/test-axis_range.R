x_range_of <- function(...) attr(tsggplot(...), "tsggplot_meta")$global_x$x_range

start <- as.POSIXct("2025-03-01", tz = "UTC")
hourly <- xts::xts(1:72, start + 3600 * 1:72)
daily <- xts::xts(1:20, as.Date("2025-03-01") + 1:20)

test_that("the x-axis of hourly series ends shortly after the data", {
  expect_lt(as.numeric(difftime(max(x_range_of(list(A = hourly))), start, units = "days")), 5)
  # also if only one of the series is hourly
  days <- as.numeric(difftime(max(x_range_of(list(A = daily), tsr = list(B = hourly))), start, units = "days"))
  expect_true(days > 20 && days < 30)

  expect_no_error(ggplot2::ggplotGrob(tsggplot(list(A = hourly), left_as_bar = TRUE)))
  expect_no_error(plotly::plotly_build(tsggplotly(tsggplot(list(A = hourly)))))

  filled <- x_range_of(list(A = hourly), theme = init_tsggplot_theme(fill_year_with_nas = TRUE))
  expect_equal(max(filled), as.POSIXct("2026-01-01", tz = "UTC"))
})

test_that("the year is filled up for other series by default", {
  monthly <- ts(1:4, start = c(2025, 3), frequency = 12)
  for (x in list(daily, monthly)) {
    expect_equal(
      x_range_of(list(A = x)),
      x_range_of(list(A = x), theme = init_tsggplot_theme(fill_year_with_nas = TRUE))
    )
  }
})

test_that("fill_year_with_nas is checked", {
  expect_error(
    tsggplot(list(A = daily), theme = init_tsggplot_theme(fill_year_with_nas = "yes")),
    "must be TRUE, FALSE or \"auto\""
  )
})
