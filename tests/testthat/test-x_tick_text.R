qu <- ts(1:12 / 10, start = c(2024, 1), frequency = 4)

text_info <- function(p) {
  info <- lapply(unname(p$layers), function(l) attr(l$data, "tsggplot_x_tick_text"))
  do.call(c, info)$text
}

# the text that is drawn on a plot of some width, as a text grob
drawn_grob <- function(p, width = 7) {
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file, width = width, height = 4)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  })
  print(p)
  grid::grid.force()
  grobs <- grid::grid.ls(print = FALSE, viewports = FALSE)$name
  trees <- lapply(unique(grobs), function(n) grid::grid.get(n, global = TRUE))
  trees <- do.call(c, lapply(trees, function(g) if (inherits(g, "gList")) as.list(g) else list(g)))
  tree <- Filter(function(g) !is.null(g$text_gp), trees)
  if (length(tree) == 0 || length(tree[[1]]$children) == 0) NULL else tree[[1]]$children[[1]]
}

drawn_text <- function(p, width = 7) as.character(drawn_grob(p, width)$label)
drawn_y <- function(p) as.numeric(drawn_grob(p)$y)[1]

long <- ts(1:120, start = c(1996, 1), frequency = 4)
years <- setNames(1996:2025, 1996:2025)

annotations_of <- function(p, ...) {
  a <- plotly::plotly_build(tsggplotly(p, ...))$x$layout$annotations
  Filter(function(i) !is.null(i$yshift), a)
}

test_that("periods are centred on every kind of axis (#3)", {
  expect_equal(
    period_middle(c("2024", "2024 Q2", "2024-01", "2023-07-02"), "quarterly"),
    c(2024.5, 2024.375, 2024 + 1 / 24, 2023.5)
  )
  expect_equal(
    period_middle(c("2024-04-15", "2024-02", "2023"), "daily"),
    as.numeric(as.Date(c("2024-04-15", "2024-02-15", "2023-07-02"))) + c(0.5, 0.5, 0.5)
  )
  expect_equal(
    period_middle("2024-04-15 13:00", "hourly", tz = "Europe/Zurich"),
    as.numeric(as.POSIXct("2024-04-15 13:30", tz = "Europe/Zurich"))
  )
  expect_true(all(is.na(period_middle(c("24", "2024 Q5", "2024-13", "2024-02-30", "x"), "monthly"))))
})

test_that("x_tick_text takes a named vector or a data frame (#3)", {
  p <- tsggplot(list(A = qu), x_tick_text = c("2025" = "b", "2024 Q1" = "a"))
  expect_equal(text_info(p)$label, c("a", "b"))
  expect_equal(unique(text_info(p)$colour), init_tsggplot_theme()$x_tick_text_color)

  text <- data.frame(x = 2024:2026, label = 1:3, colour = c("black", NA, "#D55E00"))
  p <- tsggplot(qu, x_tick_text = text, theme = init_tsggplot_theme(x_tick_text_color = "red"))
  expect_equal(text_info(p)$colour, c("black", "red", "#D55E00"))
  expect_equal(drawn_text(p), c("1", "2", "3"))
})

test_that("x_tick_text is checked (#3)", {
  expect_error(tsggplot(list(A = qu), x_tick_text = c("a", "b")), "named by period")
  expect_error(tsggplot(list(A = qu), x_tick_text = data.frame(x = 2024)), "columns `x` and `label`")
  expect_error(tsggplot(list(A = qu), x_tick_text = c("2024 Q7" = "a")), "2024 Q7")
  expect_error(
    tsggplot(list(A = qu), x_tick_text = data.frame(x = 2024, label = "a", colour = "nocolour")),
    "nocolour"
  )
  expect_warning(
    tsggplot(list(A = qu), x_tick_text = c("2024" = "a", "2031" = "b")),
    "outside of the x-axis: 2031"
  )
  blank <- init_tsggplot_theme(axis.line.x = ggplot2::element_blank())
  expect_warning(tsggplot(list(A = qu), x_tick_text = c("2024" = "a"), theme = blank), "no x-axis")
})

test_that("a split legend warns once and keeps the text in tsggplotly() (#3)", {
  warned <- 0
  p <- withCallingHandlers(
    tsggplot(list(A = qu), tsr = list(B = qu), left_as_bar = TRUE, x_tick_text = c("2024" = "a", "2031" = "b")),
    warning = function(w) {
      warned <<- warned + 1
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(warned, 1)
  expect_length(annotations_of(p), 1)
})

test_that("text that doesn't fit is left out, with that of hidden years (#3)", {
  expect_equal(keep_apart(c(0, 5, 10, 20), c(8, 8, 8, 8), pad = 1), c(TRUE, FALSE, TRUE, TRUE))
  # first, last, middle, then those between
  expect_equal(shown_axis_labels(1:5, rep(1.5, 5)), c(TRUE, FALSE, TRUE, FALSE, TRUE))

  # blank ones hide no others, and vertical ones need little room
  expect_equal(shown_axis_labels(1:5, c(1.5, 0, 1.5, 0, 1.5)), rep(TRUE, 5))
  expect_equal(shown_axis_labels(1:5, rep(9, 5), 0.9, angle = 90), rep(TRUE, 5))

  p <- tsggplot(list(A = long), x_tick_text = years)
  expect_length(drawn_text(p, width = 25), 30)
  narrow <- drawn_text(p, width = 7)
  expect_true(all(c("1996", "2025") %in% narrow))
  expect_lt(length(narrow), 30)

  layout <- plotly::plotly_build(tsggplotly(p))$x$layout
  shown <- layout$xaxis$ticktext[nzchar(layout$xaxis$ticktext)]
  text <- vapply(annotations_of(p), function(a) gsub("<.*?>", "", a$text), character(1))
  expect_true(all(text %in% shown))
})

test_that("tsggplotly() shows the text below the axis (#3)", {
  p <- tsggplot(list(A = qu), x_tick_text = data.frame(
    x = c("2024", "2025 Q2"), label = c("1 < 2", "b"), colour = c("black", "#D55E00")
  ))
  a <- annotations_of(p)
  expect_equal(a[[1]]$text, "<b>1 &lt; 2</b>")
  expect_equal(a[[1]]$x, 2024.5)
  expect_equal(a[[2]]$x, 2025.375)
  expect_equal(a[[2]]$font$color, "rgba(213,94,0,1)")
  expect_lt(a[[1]]$yshift, 0)

  # room below the axis
  with <- plotly::plotly_build(tsggplotly(p))$x$layout
  without <- plotly::plotly_build(tsggplotly(tsggplot(list(A = qu))))$x$layout
  expect_gt(with$margin$b, without$margin$b)
  expect_lt(with$legend$y, without$legend$y)

  a <- annotations_of(p, x_tick_mode = "auto")
  expect_lt(abs(as.numeric(as.Date(a[[1]]$x) - as.Date("2024-07-01"))), 3)
  expect_lt(abs(as.numeric(as.Date(a[[2]]$x) - as.Date("2025-05-16"))), 3)
})

test_that("x_tick_text_margin moves the text and makes room for it (#3)", {
  with_margin <- function(m) {
    tsggplot(list(A = qu), x_tick_text = c("2024" = "a"), theme = init_tsggplot_theme(x_tick_text_margin = m))
  }
  room <- function(p) {
    as.numeric(ggplot2::calc_element("axis.text.x.bottom", ggplot2::complete_theme(p$theme))$margin)[3]
  }
  expect_equal(room(with_margin(20)) - room(with_margin(4)), 16)
  expect_equal(drawn_y(with_margin(4)) - drawn_y(with_margin(20)), 16)

  near <- plotly::plotly_build(tsggplotly(with_margin(4)))$x$layout
  far <- plotly::plotly_build(tsggplotly(with_margin(20)))$x$layout
  px <- 16 * 96 / 72.27
  shift <- function(p) annotations_of(p)[[1]]$yshift
  expect_equal(shift(with_margin(4)) - shift(with_margin(20)), px)
  expect_equal(far$margin$b - near$margin$b, px)
  expect_lt(far$legend$y, near$legend$y)

  expect_no_error(ggplot2::ggplotGrob(with_margin(-30)))
  expect_error(with_margin("a"), "x_tick_text_margin")
})

test_that("text is drawn on date and datetime axes (#3)", {
  days <- xts::xts(1:300, as.Date("2025-01-10") + 1:300)
  p <- tsggplot(list(A = days), x_tick_text = c("2025-02" = "a", "2025-07-15" = "b"))
  expect_equal(drawn_text(p), c("a", "b"))
  # days since 1970, or a date if plotly draws the ticks
  expect_equal(annotations_of(p)[[2]]$x, as.numeric(as.Date("2025-07-15")) + 0.5)
  expect_match(annotations_of(p, x_tick_mode = "auto")[[2]]$x, "^2025-07-15 12:00")

  hours <- xts::xts(1:72, as.POSIXct("2025-03-01", tz = "UTC") + 3600 * 1:72)
  p <- tsggplot(list(A = hours), x_tick_text = c("2025-03-02" = "a", "2025-03-03 06:00" = "b"))
  # the axis covers the whole year, so there is only room for the first
  expect_equal(drawn_text(p), "a")
  expect_equal(text_info(p)$position, as.numeric(as.POSIXct(c("2025-03-02 12:00", "2025-03-03 06:30"), tz = "UTC")))
  expect_equal(annotations_of(p)[[1]]$x, as.numeric(as.POSIXct("2025-03-02 12:00", tz = "UTC")))
  expect_match(annotations_of(p, x_tick_mode = "auto")[[1]]$x, "^2025-03-02 12:00")
})

test_that("text stands below the labels that ggplot2 shows (#3)", {
  text_with <- function(..., x = long, text = years, width = 9) {
    drawn_text(tsggplot(list(A = x), x_tick_text = text, theme = init_tsggplot_theme(...)), width = width)
  }
  # vertical labels all fit
  vertical <- ggplot2::element_text(size = 13, angle = 90)
  expect_length(text_with(axis.text.x = vertical, x_tick_text_size = 5), 30)
  # labelled years aren't hidden by the blank labels of others
  labelled <- as.character(seq(1996, 2021, 5))
  expect_true(all(labelled %in% text_with(axis_x_label_dt = 5, x_tick_text_size = 5)))

  # the first year has no label, as its middle is left of the axis
  late <- ts(1:121, start = c(1995, 4), frequency = 4)
  p <- tsggplot(list(A = late), x_tick_text = years, theme = init_tsggplot_theme(fill_year_with_nas = FALSE))
  shown <- drawn_text(p)
  view <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x
  expect_true(all(shown %in% view$get_labels()))
  expect_true("1996" %in% shown)
})

test_that("text of a year follows its label if ticks are years apart (#3)", {
  theme <- init_tsggplot_theme(axis_x_tick_dt = 5, axis_x_label_dt = 5)
  annual <- ts(1:30, start = 1996)
  expect_warning(
    p <- tsggplot(list(A = annual), x_tick_text = c("1996" = "a", "1998" = "b", "2001" = "c"), theme = theme),
    "without a tick on the x-axis: 1998"
  )
  expect_equal(text_info(p)$label, c("a", "c"))
  expect_equal(text_info(p)$position, c(1998.5, 2003.5))
  expect_match(annotations_of(p, x_tick_mode = "auto")[[1]]$x, "^1996")
})

test_that("text stays below tall labels, also those set later (#3)", {
  p <- tsggplot(list(A = qu), x_tick_text = c("2024" = "a"))
  turned <- tsggplot(list(A = qu),
    x_tick_text = c("2024" = "a"),
    theme = init_tsggplot_theme(axis.text.x = ggplot2::element_text(size = 13, angle = 90))
  )
  expect_lt(drawn_y(turned), drawn_y(p) - 10)
  expect_lt(drawn_y(p + ggplot2::theme(axis.text.x = ggplot2::element_text(size = 30))), drawn_y(p) - 10)
  expect_lt(annotations_of(turned)[[1]]$yshift, annotations_of(p)[[1]]$yshift - 10)

  days <- xts::xts(1:60, as.Date("2025-03-03") + 0:59)
  p <- tsggplot(list(A = days), x_tick_text = c("2025-03" = "a"))
  two_lines <- suppressMessages(p + ggplot2::scale_x_date(date_labels = "%b\n%Y"))
  expect_lt(drawn_y(two_lines), drawn_y(p) - 10)
  # Plotly can write a second line
  shift <- function(...) annotations_of(p, ...)[[1]]$yshift
  expect_lt(shift(x_tick_mode = "auto"), shift() - 15)
})

test_that("only text of visible periods is drawn, within the figure (#3)", {
  p <- tsggplot(list(A = qu), x_tick_text = c("2024" = "a", "2025" = "b", "2026" = "c"))
  zoomed <- suppressMessages(p + ggplot2::coord_cartesian(xlim = c(2024.55, 2026.45)))
  expect_equal(drawn_text(zoomed), "b")

  end_of <- function(label) {
    p <- tsggplot(list(A = qu), x_tick_text = setNames(label, "2026 Q4"))
    as.numeric(drawn_grob(p)$x)
  }
  expect_lt(end_of("a very long text at the end"), end_of("a"))
})

test_that("neighbours don't touch in tsggplotly() next to two y-axes (#3)", {
  text <- setNames(rep("+1.23%", 12), period_labels(qu))
  p <- tsggplot(list(A = qu), tsr = list(B = qu * 100), x_tick_text = text)
  expect_lt(length(annotations_of(p, width = 700)), 12)
  expect_length(annotations_of(p, width = 1400), 12)
})

test_that("creating a plot with x_tick_text opens no device and warns of no font (#3)", {
  before <- grDevices::dev.list()
  theme <- init_tsggplot_theme(text = ggplot2::element_text(family = "Georgia"))
  expect_no_warning(tsggplot(list(A = qu), theme = theme, x_tick_text = c("2024" = "a")))
  expect_identical(grDevices::dev.list(), before)
})

test_that("date-times keep their time across time zones (#3)", {
  hours <- xts::xts(1:72, as.POSIXct("2025-03-01", tz = "UTC") + 3600 * 1:72)
  noon <- as.POSIXct("2025-03-02 07:00", tz = "America/New_York") # 12:00 UTC
  p <- tsggplot(list(A = hours), x_tick_text = data.frame(x = noon, label = "a"))
  expect_equal(text_info(p)$position, as.numeric(noon) + 1800)
})

test_that("the labels of the x-axis can be hidden", {
  theme <- init_tsggplot_theme(axis.text.x = ggplot2::element_blank())
  expect_no_error(ggplot2::ggplotGrob(tsggplot(list(A = qu), theme = theme)))
  p <- tsggplot(list(A = qu), theme = theme, x_tick_text = c("2024" = "a"))
  expect_equal(drawn_text(p), "a")

  # never a negative height, which would pull the legend up
  theme$x_tick_text_margin <- -30
  p <- tsggplot(list(A = qu), theme = theme, x_tick_text = c("2024" = "a"))
  margins <- as.numeric(ggplot2::calc_element("axis.text.x.bottom", ggplot2::complete_theme(p$theme))$margin)
  expect_true(all(margins >= 0))
})
