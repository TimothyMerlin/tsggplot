qu <- ts(c(1, 2, 3, 2, 4, 3, 5, 4), start = c(2024, 1), frequency = 4)

# positions (0 to 1) and labels of the y-axes, as drawn
drawn_axis <- function(p, side) {
  view <- ggplot2::ggplot_build(p)$layout$panel_params[[1]][[side]]
  position <- view$break_positions()
  list(
    position = position[!is.na(position)],
    label = as.character(view$get_labels())[!is.na(position)]
  )
}

test_that("labels of the right axis are on the grid lines", {
  for (right in list(qu * 23 + 88, qu * 0.013, qu * 1e6, -qu * 3.7)) {
    for (args in list(list(), list(left_as_bar = TRUE), list(left_as_band = TRUE))) {
      p <- do.call(tsggplot, c(list(list(A = qu), tsr = list(B = right)), args))
      left_axis <- drawn_axis(p, "y")
      right_axis <- drawn_axis(p, "y.sec")
      # ggplot2 rounds the former to 3 digits
      expect_equal(right_axis$position, round(left_axis$position, 3))
      expect_equal(as.numeric(right_axis$label), attr(p, "tsggplot_meta")$right_y$y_ticks)
    }
  }
})

test_that("manual ticks of the right axis are used, and checked", {
  p <- tsggplot(list(A = qu),
    tsr = list(B = qu * 10),
    manual_value_ticks_l = c(0, 3, 6), manual_value_ticks_r = c(0, 35, 70)
  )
  expect_equal(drawn_axis(p, "y.sec"), list(position = c(0, 0.5, 1), label = c("0", "35", "70")))

  expect_error(
    tsggplot(list(A = qu),
      tsr = list(B = qu * 10),
      manual_value_ticks_l = c(0, 3, 6), manual_value_ticks_r = c(0, 70)
    ),
    "has 2 ticks, but the left axis has 3"
  )
})
