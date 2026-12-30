gr <- ts(c(1, 3, 2, -4, 2, 3, 1, 2), start = c(2020, 1), frequency = 4)
co <- ts(c(2, 1, 3, 1, -1, 2, 2, 4), start = c(2020, 1), frequency = 4)
levels_of <- function(x) {
  list("80" = list(lb = x - 1, ub = x + 1), "95" = list(lb = x - 2, ub = x + 5))
}

# built layer data of a plot's bars and, by level, of its whiskers
built_layers <- function(p) {
  b <- ggplot2::ggplot_build(p)
  is_bar <- vapply(p$layers, function(l) inherits(l$geom, "GeomCol"), logical(1))
  is_whisker <- vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))
  level <- vapply(p$layers[is_whisker], function(l) l$data$level[1], character(1))
  list(
    bars = b$data[is_bar][[1]],
    whiskers = setNames(b$data[is_whisker], level),
    y_range = b$layout$panel_params[[1]]$y.range
  )
}

test_that("ci of a bar series is drawn as nested whiskers centred on the bars (#2)", {
  p <- tsggplot(list(Growth = gr), ci = list(Growth = levels_of(gr)), left_as_bar = TRUE)
  b <- built_layers(p)

  # wide interval first, so the narrow, thicker one is drawn over it
  expect_named(b$whiskers, c("95", "80"))
  expect_lt(b$whiskers[["95"]]$linewidth[1], b$whiskers[["80"]]$linewidth[1])

  w <- b$whiskers[["95"]]
  expect_equal(w$x, (b$bars$xmin + b$bars$xmax) / 2)
  expect_equal(w$ymin, as.numeric(gr - 2))
  expect_equal(w$ymax, as.numeric(gr + 5))
  expect_equal(w$xmax - w$xmin, 0.3 * (b$bars$xmax - b$bars$xmin))

  # not clipped
  expect_lte(b$y_range[1], min(gr - 2))
  expect_gte(b$y_range[2], max(gr + 5))
})

test_that("whiskers of grouped bars follow the dodged bars (#2)", {
  ci <- list(Growth = levels_of(gr), Consumption = levels_of(co))
  p <- tsggplot(list(Growth = gr, Consumption = co), ci = ci, left_as_bar = TRUE, group_bar_chart = TRUE)
  b <- built_layers(p)

  bars <- b$bars[order(b$bars$xmin), ]
  w <- b$whiskers[["80"]][order(b$whiskers[["80"]]$x), ]
  expect_equal(w$x, (bars$xmin + bars$xmax) / 2)
  expect_equal((w$ymin + w$ymax) / 2, bars$y)

  # one legend entry per level, which names the series if not all have it
  expect_equal(p$scales$get_scales("linewidth")$labels, c("80% ci", "95% ci"))
  ci$Consumption[["95"]] <- NULL
  p <- tsggplot(list(Growth = gr, Consumption = co), ci = ci, left_as_bar = TRUE, group_bar_chart = TRUE)
  expect_equal(p$scales$get_scales("linewidth")$labels, c("80% ci", "95% ci for Growth"))
})

test_that("a forecast after the data gets whiskers on full-width bars", {
  data <- gr
  data[5:8] <- NA
  forecast <- gr
  forecast[1:4] <- NA
  future <- window(gr, start = c(2021, 1))
  ci <- list(Forecast = levels_of(future))
  single <- built_layers(tsggplot(list(Growth = gr), left_as_bar = TRUE))$bars

  # padded with NA or 0, or of different length
  zeros <- data
  zeros[5:8] <- 0
  for (tsl in list(
    list(Data = data, Forecast = forecast),
    list(Data = zeros, Forecast = forecast),
    list(Data = window(gr, end = c(2020, 4)), Forecast = future)
  )) {
    expect_no_warning(p <- tsggplot(tsl, ci = ci, left_as_bar = TRUE))
    w <- built_layers(p)$whiskers[["80"]]
    expect_equal(w$x, ((single$xmin + single$xmax) / 2)[5:8])
    expect_equal(w$ymin, as.numeric(future - 1))
    expect_equal(w$ymax, as.numeric(future + 1))
    expect_equal(w$xmax - w$xmin, (0.3 * (single$xmax - single$xmin))[5:8])
    expect_no_error(plotly::plotly_build(tsggplotly(p)))
  }

  p <- tsggplot(list(Data = data, Forecast = forecast), ci = ci, left_as_bar = TRUE, relative_bar_chart = TRUE)
  expect_equal(built_layers(p)$whiskers[["80"]]$ymax, as.numeric(future + 1) / max(gr))
})

test_that("only the ci of bars that share a period is ignored", {
  data <- gr
  data[6:8] <- NA
  forecast <- gr
  forecast[1:4] <- NA
  past <- window(gr, end = c(2020, 4))
  # the forecast starts in the last period of the data
  ci <- list(Data = levels_of(past), Forecast = levels_of(window(gr, start = c(2021, 1))))
  expect_warning(
    p <- tsggplot(list(Data = data, Forecast = forecast), ci = ci, left_as_bar = TRUE),
    "ignored for stacked bars: Forecast. Use"
  )
  expect_equal(built_layers(p)$whiskers[["80"]]$ymax, as.numeric(past + 1))
})

test_that("shared periods are found if the ci has dates and the bars don't", {
  for (freq in c(4, 12)) {
    a <- ts(rep(2, freq), start = 2024, frequency = freq)
    dates <- seq(as.Date("2024-01-01"), by = paste(12 / freq, "months"), length.out = freq)
    # one period at a time, as only some of them differ
    for (i in 2:(freq - 1)) {
      x <- xts::xts(c(2, 2), dates[i + 0:1])
      ci <- list(A = list("80" = list(lb = x - 1, ub = x + 1)))
      expect_warning(
        p <- tsggplot(list(A = a, B = a), ci = ci, left_as_bar = TRUE),
        "ignored for stacked bars: A"
      )
      expect_length(built_layers(p)$whiskers, 0)
    }

    # but the next period isn't shared
    n <- freq / 2
    ci <- list(B = list("80" = list(
      lb = xts::xts(rep(1, n), dates[n + 1:n]), ub = xts::xts(rep(3, n), dates[n + 1:n])
    )))
    first <- window(a, end = c(2024, n))
    second <- window(a, start = c(2024, n + 1))
    expect_no_warning(p <- tsggplot(list(A = first, B = second), ci = ci, left_as_bar = TRUE))
    expect_equal(nrow(built_layers(p)$whiskers[["80"]]), n)
  }
})

test_that("a series without values can have whiskers, one without levels has none", {
  data <- gr
  data[5:8] <- NA
  future <- window(gr, start = c(2021, 1))
  ci <- list(Forecast = levels_of(future))
  none <- gr * NA
  w <- built_layers(tsggplot(list(Data = data, Forecast = none), ci = ci, left_as_bar = TRUE))$whiskers[["80"]]
  full <- built_layers(tsggplot(list(Data = data, Forecast = future), ci = ci, left_as_bar = TRUE))$whiskers[["80"]]
  expect_equal(w[c("x", "ymin", "ymax", "xmin", "xmax")], full[c("x", "ymin", "ymax", "xmin", "xmax")])

  tsl <- list(Data = data, Forecast = future)
  for (empty in list(list(Forecast = list()), list(Forecast = NULL), list())) {
    for (args in list(list(), list(left_as_bar = TRUE), list(left_as_bar = TRUE, group_bar_chart = TRUE))) {
      expect_no_warning(p <- do.call(tsggplot, c(list(tsl, ci = empty), args)))
      expect_false(any(vapply(p$layers, function(l) !is.null(attr(l$data, "tsggplot_ci")), logical(1))))
    }
  }
  # next to a series that has some
  p <- tsggplot(tsl, ci = c(list(Data = list()), ci), left_as_bar = TRUE)
  expect_named(built_layers(p)$whiskers, c("95", "80"))
})

test_that("relative_bar_chart works for negative bars and periods without values", {
  x <- ts(c(-1, -2, -4, NA), start = 2024, frequency = 4)
  for (tsl in list(list(A = x), list(A = x, B = x))) {
    p <- tsggplot(tsl, left_as_bar = TRUE, relative_bar_chart = TRUE)
    values <- p$layers[[1]]$data
    expect_equal(values$value[values$series == "A"][1:3], c(1, 2, 4) / length(tsl))
  }
})

test_that("ci of unnamed series is matched by their default names (#2)", {
  ci <- list(series_1 = levels_of(gr), series_2 = levels_of(co))
  expect_warning(
    p <- tsggplot(gr, co, ci = ci, left_as_bar = TRUE),
    "ignored for stacked bars: series_1, series_2"
  )
  expect_length(built_layers(p)$whiskers, 0)

  p <- tsggplot(gr, ci = ci[1], left_as_bar = TRUE, relative_bar_chart = TRUE)
  expect_equal(built_layers(p)$whiskers[["80"]]$ymax, as.numeric(gr + 1) / max(gr))
})

test_that("ci of a name used on both axes isn't drawn for left lines and areas", {
  gr <- abs(gr)
  co <- abs(co)
  ci <- list(GDP = levels_of(gr + 100), Other = levels_of(co))
  for (band in c(FALSE, TRUE)) {
    p <- tsggplot(list(GDP = gr, Other = co), tsr = list(GDP = gr + 100), ci = ci, left_as_band = band)
    sides <- unlist(lapply(unname(p$layers), function(l) attr(l$data, "tsggplot_ci")))
    # the other left series keeps its own
    expect_equal(sort(sides), c("left", "left", "right", "right"))
    # its own scale, not that of the values around 100
    expect_lt(max(attr(p, "tsggplot_meta")$left_y$y_range), 20)
  }
})

test_that("ci of a name used on both axes is the right-axis series' (#2)", {
  tsr <- list(GDP = gr + 100)
  with_ci <- tsggplot(list(GDP = gr), tsr = tsr, ci = list(GDP = levels_of(gr + 100)), left_as_bar = TRUE)
  expect_length(built_layers(with_ci)$whiskers, 0)
  # still the bars' scale, not that of the values around 100
  expect_lt(built_layers(with_ci)$y_range[2], 10)

  sides <- function(p) unlist(lapply(unname(p$layers), function(l) attr(l$data, "tsggplot_ci")))
  expect_equal(sides(with_ci), c("right", "right"))
  expect_no_warning(
    p <- tsggplot(list(GDP = gr, Other = co), tsr = tsr, ci = list(GDP = levels_of(gr + 100)), left_as_bar = TRUE)
  )
  expect_equal(sides(p), c("right", "right"))
})

test_that("a missing value doesn't cut off the other bars (#2)", {
  x <- ts(c(10, NA, 100, 50), start = c(2020, 1), frequency = 4)
  bounds <- list(lb = x - 2, ub = x + 2)
  bounds$lb[3] <- NA
  p <- tsggplot(list(a = x), ci = list(a = list("90" = bounds)), left_as_bar = TRUE)
  expect_gte(suppressWarnings(built_layers(p))$y_range[2], 100)
})

test_that("levels are ordered within the series that share them (#2)", {
  ci <- list(
    Growth = levels_of(gr),
    Consumption = list("80" = list(lb = co - 20, ub = co + 20))
  )
  p <- tsggplot(list(Growth = gr, Consumption = co), ci = ci, left_as_bar = TRUE, group_bar_chart = TRUE)
  b <- built_layers(p)
  expect_named(b$whiskers, c("95", "80"))
  expect_lt(b$whiskers[["95"]]$linewidth[1], b$whiskers[["80"]]$linewidth[1])

  # no series has both 50 and 99, 95 links them
  whiskers <- data.frame(
    lb = 0, ub = c(30, 60, 1, 2),
    level = c("50", "95", "95", "99"), series = c("a", "a", "b", "b")
  )
  expect_equal(order_ci_levels(whiskers), c("99", "95", "50"))
})

test_that("levels without a name or with the same name are all drawn (#2)", {
  ci <- list(Growth = unname(levels_of(gr)))
  p <- tsggplot(list(Growth = gr), ci = ci, left_as_bar = TRUE)
  b <- built_layers(p)
  expect_length(b$whiskers, 2)
  expect_equal(b$whiskers[[1]]$ymax, as.numeric(gr + 5))
  expect_equal(b$whiskers[[2]]$ymax, as.numeric(gr + 1))
  expect_equal(p$scales$get_scales("linewidth")$labels, rep("% ci for Growth", 2))

  names(ci$Growth) <- c("x", "x")
  p <- tsggplot(list(Growth = gr), ci = ci, left_as_bar = TRUE)
  expect_equal(unname(vapply(built_layers(p)$whiskers, function(w) w$ymax[1], numeric(1))), c(6, 2))
})

test_that("whiskers of daily bars next to hourly ones are on the bars (#2)", {
  hourly <- xts::xts(1:72, as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (0:71))
  daily <- xts::xts(c(5, 6, 7), as.Date("2024-01-01") + 0:2)
  p <- tsggplot(list(H = hourly, D = daily),
    ci = list(D = list("80" = list(lb = daily - 1, ub = daily + 1))),
    left_as_bar = TRUE, group_bar_chart = TRUE
  )
  b <- built_layers(p)
  bars <- b$bars[b$bars$group == 2, ]
  expect_equal(as.numeric(b$whiskers[["80"]]$x), as.numeric(bars$xmin + bars$xmax) / 2)
})

test_that("bounds are matched by period, for whiskers and bands (#2)", {
  late <- window(gr + 1, start = c(2021, 1))
  ci <- list(Growth = list("80" = list(lb = gr - 1, ub = late)))
  w <- built_layers(tsggplot(list(Growth = gr), ci = ci, left_as_bar = TRUE))$whiskers[["80"]]
  expect_equal(w$ymin, as.numeric(gr - 1)[5:8])
  expect_equal(w$ymax, as.numeric(late))

  band <- ggplot2::ggplot_build(tsggplot(list(Growth = gr), ci = ci))$data[[1]]
  expect_equal(band$y, c(as.numeric(gr - 1)[5:8], rev(as.numeric(late))))

  ci$Growth[["80"]]$lb <- window(gr, end = c(2020, 4))
  expect_error(tsggplot(list(Growth = gr), ci = ci), "no periods in common")
})

test_that("whiskers of daily bars keep their caps in auto tick mode (#2)", {
  daily <- xts::xts(c(1, 3, 2, 4, 2), as.Date("2022-01-03") + 0:4)
  p <- tsggplot(list(D = daily), ci = list(D = levels_of(daily)["80"]), left_as_bar = TRUE)
  traces <- plotly::plotly_build(tsggplotly(p, x_tick_mode = "auto"))$x$data
  whisker <- as.numeric(traces[[1]]$x)[1:6] / 86400
  static <- built_layers(p)$whiskers[["80"]]
  expect_equal(range(whisker), as.numeric(c(static$xmin[1], static$xmax[1])))
  expect_equal(as.numeric(traces[[2]]$x) / 86400, as.numeric(static$x))
})

test_that("a missing bound is an error that says where (#2)", {
  for (bar in c(TRUE, FALSE)) {
    expect_error(
      tsggplot(list(Growth = gr), ci = list(Growth = list("95" = list(ub = gr + 1))), left_as_bar = bar),
      "Level \"95\" of the `ci` for series \"Growth\" has no `lb`"
    )
  }
  expect_error(
    tsggplot(list(Growth = gr), ci = list(Growth = list(list(lower = gr, upper = gr)))),
    "Level 1 of the `ci` for series \"Growth\" has no `lb` and no `ub`"
  )
})

test_that("bands with an open end leave the panel, on both axes", {
  up <- gr + 1
  up[3:4] <- Inf
  open <- list(
    lower = list(lb = gr - Inf, ub = gr + 1),
    upper = list(lb = gr - 1, ub = gr + Inf),
    partly = list(lb = gr - 1, ub = up)
  )
  for (bounds in open) {
    ci <- list(Growth = list("95" = bounds))
    for (p in list(
      tsggplot(list(Growth = gr), ci = ci),
      tsggplot(list(Other = co), tsr = list(Growth = gr), ci = ci),
      tsggplot(list(Other = abs(co)), tsr = list(Growth = gr), ci = ci, left_as_band = TRUE)
    )) {
      meta <- attr(p, "tsggplot_meta")
      y_range <- meta$left_y$y_range
      # the finite bounds decide on the range
      expect_lt(max(abs((meta$right_y %||% meta$left_y)$y_range)), 20)
      is_band <- vapply(p$layers, function(l) !is.null(attr(l$data, "tsggplot_ci")), logical(1))
      y <- p$layers[[which(is_band)]]$data$y
      expect_true(all(is.finite(y)))
      expect_true(min(y) < y_range[1] || max(y) > y_range[2])
      expect_no_error(ggplot2::ggplotGrob(p))

      traces <- plotly::plotly_build(tsggplotly(p))$x$data
      band <- Filter(function(d) grepl("ci for", d$name %||% ""), traces)
      expect_true(all(is.finite(stats::na.omit(unlist(lapply(band, `[[`, "y"))))))
    }
  }
})

test_that("whiskers with an open end leave the panel (#2)", {
  ci <- list(Growth = list("95" = list(lb = gr - Inf, ub = gr + 1)))
  p <- tsggplot(list(Growth = gr), ci = ci, left_as_bar = TRUE)
  b <- built_layers(p)
  expect_true(all(is.finite(b$y_range)))
  expect_true(all(b$whiskers[["95"]]$ymin < b$y_range[1]))
  expect_equal(b$whiskers[["95"]]$ymax, as.numeric(gr + 1))
  expect_no_warning(plotly::plotly_build(tsggplotly(p)))
})

test_that("the legend with whiskers fits below the plot (#2)", {
  grDevices::pdf(NULL, width = 7, height = 4)
  on.exit(grDevices::dev.off())
  legend_width <- function(p) {
    grob <- ggplot2::ggplotGrob(p)
    box <- grob$grobs[[which(grob$layout$name == "guide-box-bottom")]]
    # the boxes are what must fit, the table around them spans the plot
    boxes <- box$grobs[box$layout$name == "guides"]
    max(vapply(boxes, function(g) grid::convertWidth(sum(g$widths), "in", valueOnly = TRUE), numeric(1)))
  }
  countries <- c("Switzerland", "Germany", "France", "Italy", "Austria")
  x <- setNames(rep(list(gr), 5), countries)
  p <- tsggplot(x, ci = lapply(x, levels_of), left_as_bar = TRUE, group_bar_chart = TRUE)
  expect_equal(p$theme$legend.box, "vertical")
  expect_lt(legend_width(p), 7)

  p <- tsggplot(list(Growth = gr),
    tsr = list(Level = co + 100), left_as_bar = TRUE,
    ci = list(Growth = levels_of(gr), Level = levels_of(co + 100))
  )
  expect_equal(p$theme$legend.box, "vertical")
  expect_lt(legend_width(p), 7)
})

test_that("whiskers handle ci for part of the bars, missing bounds and dates (#2)", {
  part <- lapply(list(lb = gr - 1, ub = gr + 1), window, start = c(2021, 1))
  part$lb[2] <- NA
  p <- tsggplot(list(Growth = gr), ci = list(Growth = list("90" = part)), left_as_bar = TRUE)
  expect_no_warning(b <- built_layers(p))
  centres <- (b$bars$xmin + b$bars$xmax) / 2
  expect_equal(b$whiskers[["90"]]$x, centres[c(5, 7, 8)])

  daily <- xts::xts(c(1, 3, 2, 4, 2), as.Date("2022-01-03") + 0:4)
  p <- tsggplot(list(D = daily), ci = list(D = levels_of(daily)), left_as_bar = TRUE)
  b <- built_layers(p)
  expect_equal(as.numeric(b$whiskers[["80"]]$x), as.numeric(b$bars$xmin + b$bars$xmax) / 2)
  expect_no_warning(plotly::plotly_build(tsggplotly(p)))
})

test_that("whiskers are rescaled in relative bar charts (#2)", {
  p <- tsggplot(list(Growth = gr), ci = list(Growth = levels_of(gr)), left_as_bar = TRUE, relative_bar_chart = TRUE)
  b <- built_layers(p)
  expect_equal(b$whiskers[["80"]]$ymax, as.numeric(gr + 1) / max(gr))
})

test_that("ci of stacked bars is ignored with one warning (#2)", {
  ci <- list(Growth = levels_of(gr), Level = levels_of(co + 100))
  warnings <- testthat::capture_warnings(
    p <- tsggplot(list(Growth = gr, Consumption = co),
      tsr = list(Level = co + 100), ci = ci, left_as_bar = TRUE,
      theme = init_tsggplot_theme(sum_as_line = TRUE)
    )
  )
  expect_length(warnings, 1)
  expect_match(warnings, "ignored for stacked bars: Growth", fixed = TRUE)
  expect_length(built_layers(p)$whiskers, 0)
})

test_that("tsggplotly converts whiskers to paths that match the static ones (#2)", {
  theme <- init_tsggplot_theme(sum_as_line = TRUE, ci_bar_color = "red")
  for (tsr in list(NULL, list(Level = co + 100))) {
    for (mode in c("thin", "auto")) {
      p <- tsggplot(list(Growth = gr), tsr = tsr, ci = list(Growth = levels_of(gr)), left_as_bar = TRUE, theme = theme)
      expect_no_warning(built <- plotly::plotly_build(tsggplotly(p, x_tick_mode = mode)))
      traces <- built$x$data
      nms <- vapply(traces, function(d) d$name %||% "", character(1))
      expect_setequal(nms[nzchar(nms)], c("80% ci for Growth", "95% ci for Growth", "Growth", "sum", names(tsr)))

      w <- traces[[which(nms == "95% ci for Growth")]]
      expect_equal(range(as.numeric(w$y), na.rm = TRUE), c(min(gr - 2), max(gr + 5)))
      expect_equal(w$line$color, "rgba(255,0,0,1)")
      expect_equal(w$hoverinfo, "skip")
      expect_true(w$showlegend)
      if (mode == "thin") {
        static <- built_layers(p)$whiskers[["95"]]
        expect_equal(range(as.numeric(w$x), na.rm = TRUE), c(min(static$xmin), max(static$xmax)))
      }
    }
  }
})
