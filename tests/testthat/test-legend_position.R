qu <- ts(1:8, start = c(2024, 1), frequency = 4)

layout_of <- function(p) plotly::plotly_build(p)$x$layout
hook_of <- function(p) p$jsHooks$render[[1]]$data

test_that("the legend is below the title of the x-axis in tsggplotly()", {
  one <- function(title, ...) {
    tsggplotly(tsggplot(list(A = qu), labs = list(x = title)), axis_titles = TRUE, ...)
  }
  p <- one("Year")
  # the title is centred about 40 pixels below the axis
  expect_gt(hook_of(p)$distance, 45)
  expect_equal(hook_of(p)$y, layout_of(p)$legend$y)
  expect_lt(layout_of(p)$legend$y, -0.15)

  # more lines and smaller figures need more room
  expect_gt(hook_of(one("Year\nand quarter"))$distance, hook_of(p)$distance + 10)
  expect_lt(layout_of(one("Year", height = 300))$legend$y, layout_of(p)$legend$y)
  expect_gt(hook_of(one("Year", x_tick_mode = "auto"))$distance, hook_of(p)$distance)
})

test_that("both legends of a chart with two axes are moved", {
  p <- tsggplot(list(A = qu), tsr = list(B = qu * 10), labs = list(x = "Year"), left_as_bar = TRUE)
  p <- tsggplotly(p, axis_titles = TRUE)
  expect_equal(unlist(hook_of(p)$legends), intersect(c("legend", "legend2"), names(layout_of(p))))
  y <- lapply(unlist(hook_of(p)$legends), function(l) layout_of(p)[[l]]$y)
  expect_length(unique(y), 1)
})

test_that("legends stay where they were without a title, or elsewhere", {
  p <- tsggplotly(tsggplot(list(A = qu), labs = list(x = "Year")))
  expect_null(p$jsHooks$render)
  expect_equal(layout_of(p)$legend$y, -0.15)

  top <- tsggplot(list(A = qu), labs = list(x = "Year"), theme = init_tsggplot_theme(legend.position = "top"))
  expect_null(tsggplotly(top, axis_titles = TRUE)$jsHooks$render)
})
