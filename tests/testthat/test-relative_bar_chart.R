qu <- function(...) ts(c(...), start = 2024, frequency = 4)

# values of the bars by series
relative <- function(tsl, ...) {
  p <- tsggplot(tsl, left_as_bar = TRUE, relative_bar_chart = TRUE, ...)
  data <- p$layers[[1]]$data
  lapply(split(data$value, data$series), as.numeric)
}

test_that("relative bars keep their sign and stay within -1 and 1", {
  expect_equal(relative(list(A = qu(1, 2, 4, 2))), list(A = c(0.25, 0.5, 1, 0.5)))
  expect_equal(relative(list(A = qu(-1, -2, -4, -2))), list(A = -c(0.25, 0.5, 1, 0.5)))
  expect_equal(relative(list(A = qu(1, -4, 2, 1))), list(A = c(0.25, -1, 0.5, 0.25)))
})

test_that("stacked bars are related to the tallest stack", {
  expect_equal(
    relative(list(A = qu(1, 2, 3, 4), B = qu(4, 3, 2, 4))),
    list(A = c(1, 2, 3, 4) / 8, B = c(4, 3, 2, 4) / 8)
  )
  # positive and negative values are stacked separately
  expect_equal(
    relative(list(A = qu(5, 3, 4, 5), B = qu(-4, -2, -3, -4))),
    list(A = c(5, 3, 4, 5) / 5, B = -c(4, 2, 3, 4) / 5)
  )
  expect_equal(
    relative(list(A = qu(1, 2, 1, 1), B = qu(-4, -2, -3, -4), C = qu(-1, -2, -3, -4))),
    list(A = c(1, 2, 1, 1) / 8, B = -c(4, 2, 3, 4) / 8, C = -c(1, 2, 3, 4) / 8)
  )
})

test_that("grouped bars are related to the tallest one", {
  expect_equal(
    relative(list(A = qu(1, 2, 3, 4), B = qu(-5, -3, -2, -4)), group_bar_chart = TRUE),
    list(A = c(1, 2, 3, 4) / 5, B = -c(5, 3, 2, 4) / 5)
  )
})

test_that("relative bars can have missing values, or only zeros", {
  expect_equal(relative(list(A = qu(-1, -2, -4, NA))), list(A = c(-0.25, -0.5, -1, NA)))
  expect_equal(
    relative(list(A = qu(1, 2, NA, NA), B = qu(NA, NA, -4, 3))),
    list(A = c(0.25, 0.5, NA, NA), B = c(NA, NA, -1, 0.75))
  )
  # no ticks can be computed for only zeros, in any chart
  expect_equal(relative(list(A = qu(0, 0, 0, 0)), manual_value_ticks_l = c(0, 1)), list(A = rep(0, 4)))
})

test_that("whiskers are scaled like the bars", {
  x <- qu(-1, -2, -4, -2)
  p <- tsggplot(list(A = x),
    ci = list(A = list("80" = list(lb = x - 1, ub = x + 1))),
    left_as_bar = TRUE, relative_bar_chart = TRUE
  )
  is_whisker <- vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))
  whiskers <- ggplot2::ggplot_build(p)$data[is_whisker][[1]]
  expect_equal(whiskers$ymin, as.numeric(x - 1) / 4)
  expect_equal(whiskers$ymax, as.numeric(x + 1) / 4)
})
