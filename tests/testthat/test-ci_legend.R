qu <- ts(c(1, 2, 3, 2, 4, 3, 5, 4), start = c(2024, 1), frequency = 4)
band <- function(x) list("80" = list(lb = x - 0.5, ub = x + 0.5), "95" = list(lb = x - 1, ub = x + 1))

# all texts in the legends of a static chart
legend_text <- function(p) {
  texts <- function(g) {
    c(
      if (inherits(g, "text")) as.character(g$label),
      unlist(lapply(g$children, texts)),
      unlist(lapply(g$grobs, texts))
    )
  }
  table <- ggplot2::ggplotGrob(p)
  unlist(lapply(table$grobs[grepl("guide-box", table$layout$name)], texts))
}

# the names in the legend of an interactive chart
plotly_legend <- function(p) {
  traces <- plotly::plotly_build(tsggplotly(p))$x$data
  shown <- Filter(function(d) !isFALSE(d$showlegend), traces)
  unlist(lapply(shown, `[[`, "name"))
}

charts <- list(
  lines = list(list(A = qu), ci = list(A = band(qu))),
  bars = list(list(A = qu), ci = list(A = band(qu)), left_as_bar = TRUE),
  two_axes = list(list(A = qu), tsr = list(B = qu * 10), ci = list(A = band(qu), B = band(qu * 10))),
  bars_and_line = list(list(A = qu),
    tsr = list(B = qu * 10), ci = list(A = band(qu), B = band(qu * 10)), left_as_bar = TRUE
  )
)

test_that("ci_legend = FALSE brings back the layout without a ci", {
  box <- function(ci, ...) {
    p <- tsggplot(list(A = qu),
      tsr = list(B = qu * 10), ci = ci, left_as_bar = TRUE, theme = init_tsggplot_theme(...)
    )
    p$theme$legend.box
  }
  expect_equal(box(list(A = band(qu))), "vertical")
  expect_equal(box(list(A = band(qu)), ci_legend = FALSE), box(NULL))
})

for (name in names(charts)) {
  test_that(paste("ci_legend = FALSE only removes the ci from the legend:", name), {
    draw <- function(...) do.call(tsggplot, c(charts[[name]], list(theme = init_tsggplot_theme(...))))
    series <- c(names(charts[[name]][[1]]), names(charts[[name]]$tsr))
    with <- draw()
    without <- draw(ci_legend = FALSE)

    expect_true(any(grepl("ci", legend_text(with))))
    expect_setequal(legend_text(without), series)
    expect_true(any(grepl("ci", plotly_legend(with))))
    expect_setequal(plotly_legend(without), series)

    # still drawn, and in the same way
    expect_equal(ggplot2::ggplot_build(without)$data, ggplot2::ggplot_build(with)$data)
  })
}
