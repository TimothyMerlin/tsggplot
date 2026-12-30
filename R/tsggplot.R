#' Plot Time Series
#'
#' Conveniently plot time series.
#'
#' @param ... multiple objects of class ts or a list of time series. All objects
#'        passed through the ... parameter relate to the standard left y-axis.
#' @param tsr list of time series objects of class ts.
#' @param ci list of confidence intervals for time series, drawn as bands
#'        around lines and as whiskers on single and grouped bars. Ignored with
#'        a warning for stacked bars, unless no other series has a bar in the
#'        periods of the interval, as with a forecast that follows the data.
#'        Only periods that have both a lower and
#'        an upper bound are drawn. Use \code{Inf} or \code{-Inf} for an
#'        interval that is open on one side: it is drawn up to the edge of the
#'        plot. If a series on the left axis and a
#'        \code{tsr} series have the same name, the interval is drawn for the
#'        latter.
#' @param left_as_bar logical should the series that relate to the left bar be
#'        drawn as (stacked) bar charts?
#' @param group_bar_chart logical should a bar chart be grouped instead of
#'        stacked?
#' @param bar_group vector with the group of each bar series, to stack the
#'        series within a group and draw the groups side by side. Either in the
#'        order of the series, such as \code{c("A", "A", "B", "B")}, or named by
#'        series. Groups are drawn in the order in which they first appear here.
#'        They aren't labelled, so choose names or colours that tell them apart.
#'        Can't be used with \code{group_bar_chart = TRUE}, and
#'        \code{sum_as_line} is ignored if there are several groups. Defaults to
#'        NULL.
#' @param relative_bar_chart logical Should time series be normalized such that
#'        bars range from 0 to 1, or from -1 to 1 if there are negative values?
#'        Defaults to FALSE. That way every sub bar (time series) is related to
#'        the tallest bar, measured from 0 in either direction. Hence do not
#'        expect every single bar to reach 1. This works for stacked and grouped
#'        charts and does not change anything but the scale of the chart.
#' @param left_as_band logical Should the time series assigned to the left axis
#'        be displayed as stacked area charts?
#' @param labs A named list containing plot text elements. Valid elements are:
#'        \code{title} for the main title, \code{subtitle} for the subtitle
#'        below the title, \code{caption} for the text in the bottom-right
#'        corner, \code{tag} for the label at the top-left of the plot,
#'        \code{alt} and \code{alt_insight} for alt-text generation (see
#'        \code{\link[ggplot2]{get_alt_text}} for examples). You may also
#'        provide additional name-value pairs corresponding to aesthetics. See
#'        \code{\link[ggplot2]{labs}} for further details.
#'        Use \code{y_right} to set the label of the right-side y-axis
#'        (secondary axis), if present.
#' @param x_tick_text text to draw below the labels of the x-axis, e.g. annual
#'        growth rates below the years. Either a vector named by period, such as
#'        \code{c("2024" = "1.2\%", "2025" = "0.9\%")}, or a data frame with
#'        the columns \code{x} (the period), \code{label} and optionally
#'        \code{colour}. A period can be a year (\code{"2024"}), quarter
#'        (\code{"2024 Q2"}), month (\code{"2024-04"}) or day
#'        (\code{"2024-04-15"}), and the text is centred below it. Text that
#'        would overlap an earlier one is left out, and so is that of a year
#'        whose own label doesn't fit on the axis. If some is missing, use a
#'        wider plot, or a smaller \code{x_tick_text_size} or
#'        \code{axis.text.x} (see \code{\link{init_tsggplot_theme}}).
#' @param find_ticks_function function to compute ticks.
#' @param overall_xlim integer overall x-axis limits, defaults to NULL.
#' @param overall_ylim integer overall y-axis limits, defaults to NULL.
#' @param manual_date_ticks character vector of manual date ticks.
#' @param manual_value_ticks_l numeric vector, forcing ticks to the left y-axis
#' @param manual_value_ticks_r numeric vector, forcing ticks to the right y-axis.
#'        Needs as many ticks as the left y-axis has.
#' @param manual_ticks_x numeric vector, forcing ticks on the x axis
#' @param theme list of default plot output parameters. Defaults to NULL, which
#'        leads to \code{\link{init_tsggplot_theme}} being called. Please see
#'        the vignette for details about tweaking themes.
#' @param quiet logical should only the plot be returned (default TRUE)? If
#'        FALSE, returns a list with the plot (\code{plot}) and the axis
#'        metadata used to build it (\code{global_x}, \code{left_y},
#'        \code{right_y}, \code{y_right_label}).
#' @param auto_legend logical should legends be printed automatically, defaults
#'        to TRUE.
#' @param output_format character Should the plot be drawn on screen or written
#'        to a file? Possible values are "plot" for screen output and "pdf".
#'        Default "plot"
#' @param save list of arguments passed to [ggplot2::ggsave()] when
#'        \code{output_format} is not "plot". \code{filename} is required in
#'        that case; \code{height}, \code{width} and \code{units} default to
#'        210, 297 and "mm" (A4 landscape).
#'
#' @return If \code{output_format} is "plot" and \code{quiet} is TRUE (the
#'         defaults), a \code{ggplot} object. If \code{quiet} is FALSE, a
#'         list with the plot (\code{plot}) and the axis metadata used to
#'         build it (\code{global_x}, \code{left_y}, \code{right_y},
#'         \code{y_right_label}). Otherwise the plot is written to a file and
#'         the file name is returned invisibly.
#'
#' @examples
#' # a single series; list names become legend labels
#' tsggplot(list(Passengers = AirPassengers))
#'
#' # several series on one axis
#' tsggplot(list(Male = mdeaths, Female = fdeaths))
#'
#' # a second y-axis with a different scale
#' tsggplot(list("Driver deaths" = UKDriverDeaths),
#'   tsr = list("Petrol price" = Seatbelts[, "PetrolPrice"])
#' )
#'
#' # stacked bars with the sum drawn as a line
#' set.seed(1)
#' bars <- lapply(
#'   list(a = c(-30, 20), b = c(0, 50), c = c(0, 50)),
#'   function(r) ts(runif(20, r[1], r[2]), start = c(2015, 1), frequency = 4)
#' )
#' tsggplot(bars,
#'   left_as_bar = TRUE,
#'   theme = init_tsggplot_theme(sum_as_line = TRUE)
#' )
#'
#' # confidence bands around a forecast
#' fit <- arima(ldeaths, order = c(1, 0, 0), seasonal = c(1, 0, 0))
#' fc <- predict(fit, n.ahead = 12)
#' tsggplot(list(Deaths = ldeaths, Forecast = fc$pred),
#'   ci = list(Forecast = list("95" = list(
#'     lb = fc$pred - 1.96 * fc$se,
#'     ub = fc$pred + 1.96 * fc$se
#'   )))
#' )
#'
#' # the same as whiskers on bars
#' tsggplot(list(Forecast = fc$pred),
#'   ci = list(Forecast = list("95" = list(
#'     lb = fc$pred - 1.96 * fc$se,
#'     ub = fc$pred + 1.96 * fc$se
#'   ))),
#'   left_as_bar = TRUE
#' )
#'
#' # two forecasts side by side, each after its own data
#' y <- ts(c(0.4, 0.2, 0.5, 0.3, 0.4, 0.6), start = c(2024, 1), frequency = 4)
#' tsggplot(
#'   list(
#'     "A data" = window(y, end = c(2024, 4)),
#'     "A forecast" = window(y, start = c(2025, 1)),
#'     "B data" = window(y, end = c(2024, 4)) - 0.1,
#'     "B forecast" = window(y, start = c(2025, 1)) - 0.3
#'   ),
#'   left_as_bar = TRUE,
#'   bar_group = c("A", "A", "B", "B")
#' )
#'
#' # quarterly growth with annual figures below the years, 2025 in orange
#' growth <- ts(c(0.3, 0.5, 0.2, 0.4, 0.1, 0.3, 0.4, 0.2),
#'   start = c(2024, 1), frequency = 4
#' )
#' tsggplot(list(Growth = growth),
#'   left_as_bar = TRUE,
#'   x_tick_text = data.frame(
#'     x = c("2024", "2025"),
#'     label = c("1.4%", "1.0%"),
#'     colour = c("black", "#D55E00")
#'   )
#' )
#'
#' # it is a ggplot object, so ggplot2 layers can be added
#' tsggplot(list(Passengers = AirPassengers)) +
#'   ggplot2::labs(title = "Airline passengers")
#'
#' # write to a pdf file
#' tsggplot(list(Passengers = AirPassengers),
#'   output_format = "pdf",
#'   save = list(filename = tempfile(fileext = ".pdf"))
#' )
#'
#' @importFrom ggplot2 aes coord_cartesian element_blank element_line element_text geom_rect geom_segment ggplot
#' @importFrom ggplot2 ggplot_build ggsave guides guide_axis guide_legend margin sec_axis scale_color_manual
#' @importFrom ggplot2 scale_fill_manual scale_x_continuous scale_y_continuous waiver .data
#' @importFrom ggplot2 scale_x_date scale_x_datetime
#'
#' @seealso [ggplot2::labs()] for information on labels (title, subtitle,
#'          caption, tag)
#'
#'
#' @author Merlin Scherer
#' @export
tsggplot <- function(...,
                     tsr = NULL,
                     ci = NULL,
                     left_as_bar = FALSE,
                     group_bar_chart = FALSE,
                     bar_group = NULL,
                     relative_bar_chart = FALSE,
                     left_as_band = FALSE,
                     labs = NULL,
                     x_tick_text = NULL,
                     find_ticks_function = "findTicks",
                     overall_xlim = NULL,
                     overall_ylim = NULL,
                     manual_date_ticks = NULL,
                     manual_value_ticks_l = NULL,
                     manual_value_ticks_r = NULL,
                     manual_ticks_x = NULL,
                     theme = NULL,
                     quiet = TRUE,
                     auto_legend = TRUE,
                     output_format = "plot",
                     save = list(
                       height = 210,
                       width = 297,
                       units = "mm"
                     )) {
  UseMethod("tsggplot")
}

#' @export
tsggplot.ts <- function(...,
                        tsr = NULL,
                        ci = NULL,
                        left_as_bar = FALSE,
                        group_bar_chart = FALSE,
                        bar_group = NULL,
                        relative_bar_chart = FALSE,
                        left_as_band = FALSE,
                        labs = NULL,
                        x_tick_text = NULL,
                        find_ticks_function = "findTicks",
                        overall_xlim = NULL,
                        overall_ylim = NULL,
                        manual_date_ticks = NULL,
                        manual_value_ticks_l = NULL,
                        manual_value_ticks_r = NULL,
                        manual_ticks_x = NULL,
                        theme = NULL,
                        quiet = TRUE,
                        auto_legend = TRUE,
                        output_format = "plot",
                        save = list(
                          height = 210,
                          width = 297,
                          units = "mm"
                        )) {
  li <- list(...)
  tsggplot(li,
    tsr = tsr,
    ci = ci,
    left_as_bar = left_as_bar,
    group_bar_chart = group_bar_chart,
    bar_group = bar_group,
    relative_bar_chart = relative_bar_chart,
    left_as_band = left_as_band,
    labs = labs,
    x_tick_text = x_tick_text,
    find_ticks_function = find_ticks_function,
    manual_date_ticks = manual_date_ticks,
    overall_xlim = overall_xlim,
    overall_ylim = overall_ylim,
    manual_value_ticks_l = manual_value_ticks_l,
    manual_value_ticks_r = manual_value_ticks_r,
    manual_ticks_x = manual_ticks_x,
    auto_legend = auto_legend,
    theme = theme,
    quiet = quiet,
    output_format = output_format,
    save = save
  )
}

#' @export
tsggplot.mts <- function(...,
                         tsr = NULL,
                         ci = NULL,
                         left_as_bar = FALSE,
                         group_bar_chart = FALSE,
                         bar_group = NULL,
                         relative_bar_chart = FALSE,
                         left_as_band = FALSE,
                         labs = NULL,
                         x_tick_text = NULL,
                         find_ticks_function = "findTicks",
                         overall_xlim = NULL,
                         overall_ylim = NULL,
                         manual_date_ticks = NULL,
                         manual_value_ticks_l = NULL,
                         manual_value_ticks_r = NULL,
                         manual_ticks_x = NULL,
                         theme = NULL,
                         quiet = TRUE,
                         auto_legend = TRUE,
                         output_format = "plot",
                         save = list(
                           height = 210,
                           width = 297,
                           units = "mm"
                         )) {
  li <- list(...)
  if (length(li) > 1) {
    stop("If you use multivariate time series objects (mts), make sure to pass only one object per axis. Place all time series you want to plot on one y-axis in one mts object or list of time series.")
  } else {
    data <- li[[1]]

    if (nrow(data) == 1) {
      warning("mts contains only a single row! This means it contains multiple time series of length 1, did you
create a ts out of a row of a data.frame? Converting to single ts.")
      data <- ts(data[1, ], start = start(data), frequency = frequency(data))
    }

    tsggplot(as.list(data),
      tsr = tsr,
      ci = ci,
      left_as_bar = left_as_bar,
      group_bar_chart = group_bar_chart,
      bar_group = bar_group,
      relative_bar_chart = relative_bar_chart,
      left_as_band = left_as_band,
      labs = labs,
      x_tick_text = x_tick_text,
      find_ticks_function = find_ticks_function,
      overall_xlim = overall_xlim,
      overall_ylim = overall_ylim,
      manual_date_ticks = manual_date_ticks,
      manual_value_ticks_l = manual_value_ticks_l,
      manual_value_ticks_r = manual_value_ticks_r,
      manual_ticks_x = manual_ticks_x,
      auto_legend = auto_legend,
      theme = theme,
      quiet = quiet,
      output_format = output_format,
      save = save
    )
  }
}

#' @export
tsggplot.xts <- function(...,
                         tsr = NULL,
                         ci = NULL,
                         left_as_bar = FALSE,
                         group_bar_chart = FALSE,
                         bar_group = NULL,
                         relative_bar_chart = FALSE,
                         left_as_band = FALSE,
                         labs = NULL,
                         x_tick_text = NULL,
                         find_ticks_function = "findTicks",
                         overall_xlim = NULL,
                         overall_ylim = NULL,
                         manual_date_ticks = NULL,
                         manual_value_ticks_l = NULL,
                         manual_value_ticks_r = NULL,
                         manual_ticks_x = NULL,
                         theme = NULL,
                         quiet = TRUE,
                         auto_legend = TRUE,
                         output_format = "plot",
                         save = list(
                           height = 210,
                           width = 297,
                           units = "mm"
                         )) {
  li <- list(...)
  tsggplot(li,
    tsr = tsr,
    ci = ci,
    left_as_bar = left_as_bar,
    group_bar_chart = group_bar_chart,
    bar_group = bar_group,
    relative_bar_chart = relative_bar_chart,
    left_as_band = left_as_band,
    labs = labs,
    x_tick_text = x_tick_text,
    find_ticks_function = find_ticks_function,
    manual_date_ticks = manual_date_ticks,
    overall_xlim = overall_xlim,
    overall_ylim = overall_ylim,
    manual_value_ticks_l = manual_value_ticks_l,
    manual_value_ticks_r = manual_value_ticks_r,
    manual_ticks_x = manual_ticks_x,
    auto_legend = auto_legend,
    theme = theme,
    quiet = quiet,
    output_format = output_format,
    save = save
  )
}

#' @export
tsggplot.zoo <- function(...,
                         tsr = NULL,
                         ci = NULL,
                         left_as_bar = FALSE,
                         group_bar_chart = FALSE,
                         bar_group = NULL,
                         relative_bar_chart = FALSE,
                         left_as_band = FALSE,
                         labs = NULL,
                         x_tick_text = NULL,
                         find_ticks_function = "findTicks",
                         overall_xlim = NULL,
                         overall_ylim = NULL,
                         manual_date_ticks = NULL,
                         manual_value_ticks_l = NULL,
                         manual_value_ticks_r = NULL,
                         manual_ticks_x = NULL,
                         theme = NULL,
                         quiet = TRUE,
                         auto_legend = TRUE,
                         output_format = "plot",
                         save = list(
                           height = 210,
                           width = 297,
                           units = "mm"
                         )) {
  li <- list(...)
  li <- lapply(li, xts::as.xts)
  tsggplot(li,
    tsr = tsr,
    ci = ci,
    left_as_bar = left_as_bar,
    group_bar_chart = group_bar_chart,
    bar_group = bar_group,
    relative_bar_chart = relative_bar_chart,
    left_as_band = left_as_band,
    labs = labs,
    x_tick_text = x_tick_text,
    find_ticks_function = find_ticks_function,
    manual_date_ticks = manual_date_ticks,
    overall_xlim = overall_xlim,
    overall_ylim = overall_ylim,
    manual_value_ticks_l = manual_value_ticks_l,
    manual_value_ticks_r = manual_value_ticks_r,
    manual_ticks_x = manual_ticks_x,
    auto_legend = auto_legend,
    theme = theme,
    quiet = quiet,
    output_format = output_format,
    save = save
  )
}

#' @export
tsggplot.list <- function(...,
                          tsr = NULL,
                          ci = NULL,
                          left_as_bar = FALSE,
                          group_bar_chart = FALSE,
                          bar_group = NULL,
                          relative_bar_chart = FALSE,
                          left_as_band = FALSE,
                          labs = NULL,
                          x_tick_text = NULL,
                          find_ticks_function = "findTicks",
                          overall_xlim = NULL,
                          overall_ylim = NULL,
                          manual_date_ticks = NULL,
                          manual_value_ticks_l = NULL,
                          manual_value_ticks_r = NULL,
                          manual_ticks_x = NULL,
                          theme = NULL,
                          quiet = TRUE,
                          auto_legend = TRUE,
                          output_format = "plot",
                          save = list(
                            height = 210,
                            width = 297,
                            units = "mm"
                          )) {
  tsl <- c(...)
  tsl <- lapply(tsl, xts::as.xts)

  if (inherits(tsr, "ts")) {
    tsr <- list(tsr)
  }

  class_l <- lapply(tsl, class)
  non_xts_l <- !vapply(class_l, function(cl) "xts" %in% cl, logical(1))
  if (any(non_xts_l)) {
    warning(sprintf(
      "Ignoring non-xts objects in list: %s\nCheck if those belong in the theme!",
      paste(names(tsl)[non_xts_l], collapse = ", ")
    ))
    tsl <- tsl[!non_xts_l]
  }


  tsl_lengths <- sapply(tsl, length)
  if (any(tsl_lengths == 1) && !left_as_bar) {
    warning("tsl contains series of length 1! Omitting those.")
    tsl <- tsl[tsl_lengths > 1]
    if (length(tsl) == 0) {
      stop("No series with length greater 1 left, stopping!")
    }
  }

  if (!is.null(tsr)) {
    tsr_lengths <- sapply(tsr, length)
    if (any(tsr_lengths == 1)) {
      warning("tsr contains series of length 1! omitting those.")
      tsr <- tsr[tsr_lengths > 1]
      if (length(tsr) == 0) {
        tsr <- NULL
      }
    }

    tsr <- lapply(tsr, xts::as.xts)
  }

  # series without any levels have no ci
  ci <- ci[lengths(ci) > 0]
  if (length(ci) == 0) ci <- NULL
  if (!is.null(ci)) {
    check_ci_bounds(ci)
    ci <- lapply(ci, function(x) {
      lapply(x, function(y) {
        align_ci_bounds(lapply(y, xts::as.xts))
      })
    })
  }


  # Sanity check for band plots
  if (left_as_band) {
    all_signs <- sign(unlist(tsl))
    signs_consistent <- (any(all_signs < 0) & all(all_signs <= 0)) | (any(all_signs > 0) & all(all_signs >= 0))
    if (!signs_consistent) {
      warning("Found both positive and negative contributions in tsl!\nAre you sure a band plot is what you want?")
    }
  }

  if (is.null(theme)) {
    if (output_format != "plot") {
      # theme <- init_tsplot_print_theme()
      theme <- init_tsggplot_theme()
    } else {
      theme <- init_tsggplot_theme()
    }
  } else {
    if (!inherits(theme, "tsggplot_theme")) {
      stop("Invalid theme: please pass a theme created via init_tsggplot_theme.")
    }
  }

  # Expand per-line parameters for recycling
  total_n_ts <- length(tsl) + length(tsr)
  expand_param <- function(theme, param_name) {
    rep(theme[[param_name]], ceiling(total_n_ts / length(theme[[param_name]])))
  }

  theme$line_colors <- expand_param(theme, "line_colors")
  theme$linewidth <- expand_param(theme, "linewidth")
  theme$linetype <- expand_param(theme, "linetype")
  theme$show_points <- expand_param(theme, "show_points")
  theme$point_symbol <- expand_param(theme, "point_symbol")
  theme$NA_continue_line <- expand_param(theme, "NA_continue_line")
  theme$ci_colors <- expand_param(theme, "ci_colors")

  # Set default names for legend if none provided. Has to come before anything
  # that looks up a series' ci by name.
  right_name_start <- 0
  if (is.null(names(tsl))) {
    names(tsl) <- paste0("series_", seq_along(tsl))
    right_name_start <- length(tsl)
  }
  if (is.null(names(tsr)) && !is.null(tsr)) {
    if (is.list(tsr)) {
      names(tsr) <- paste0("series_", seq_along(tsr) + right_name_start)
    } else {
      tsr <- list(tsr)
      names(tsr) <- paste0("series_", right_name_start + 1)
    }
  }

  # Series on the left axis with a ci. If a right-axis series has the same name,
  # the ci is that one's: its values would be on the wrong scale here.
  left_ci_names <- setdiff(intersect(names(ci), names(tsl)), names(tsr))
  bar_ci_names <- if (left_as_bar) left_ci_names

  # Place of each bar series within a period. Those with the same one are stacked.
  if (!is.null(bar_group) && !left_as_bar) {
    warning("`bar_group` is ignored without `left_as_bar = TRUE`.", call. = FALSE)
    bar_group <- NULL
  }
  if (!is.null(bar_group) && group_bar_chart) {
    stop(
      "Use either `bar_group` or `group_bar_chart = TRUE`. The latter gives each ",
      "series a group of its own.",
      call. = FALSE
    )
  }
  bar_slot <- if (!is.null(bar_group)) {
    get_bar_slots(bar_group, names(tsl))
  } else if (group_bar_chart && !left_as_band) {
    seq_along(tsl)
  } else {
    rep(1, length(tsl))
  }
  if (!is.null(bar_group) && max(bar_slot) > 1 && isTRUE(theme$sum_as_line)) {
    warning("`sum_as_line` is ignored if `bar_group` has several groups.", call. = FALSE)
    theme$sum_as_line <- FALSE
  }

  if (left_as_bar && relative_bar_chart) {
    # Normalize ts by the height of the tallest bar, from 0 in either direction
    m <- max(abs(get_bar_range(tsl, bar_slot)))
    # bars that are all 0 stay as they are
    if (m == 0) m <- 1
    tsl <- lapply(tsl, "/", m)
    ci[bar_ci_names] <- lapply(ci[bar_ci_names], function(levels) {
      lapply(levels, function(bounds) lapply(bounds, "/", m))
    })
  }

  # Whiskers on the segments of a stacked bar would depend on the segments
  # below them, so they're only drawn for bars that stand alone, like those of
  # a forecast that follows the data
  if (length(bar_ci_names) > 0) {
    is_stacked <- vapply(bar_ci_names, function(s) {
      i <- match(s, names(tsl))
      has_other_bars(ci[[s]], tsl[bar_slot == bar_slot[i] & seq_along(tsl) != i])
    }, logical(1))
    if (any(is_stacked)) {
      warning(
        "`ci` is ignored for stacked bars: ",
        paste(bar_ci_names[is_stacked], collapse = ", "),
        if (is.null(bar_group)) {
          ". Use `group_bar_chart = TRUE` to draw it as whiskers."
        } else {
          ". Give each its own group in `bar_group` to draw it as whiskers."
        },
        call. = FALSE
      )
      ci <- ci[!names(ci) %in% bar_ci_names[is_stacked]]
      bar_ci_names <- bar_ci_names[!is_stacked]
    }
  }

  if (left_as_bar || left_as_band) {
    # Ensure any whiskers are part of the range too.
    # Open ends (infinite bounds) are drawn up to the edge of the panel.
    whisker_r <- as.numeric(unlist(ci[bar_ci_names]))
    whisker_r <- whisker_r[is.finite(whisker_r)]
    tsl_r <- range(get_bar_range(tsl, bar_slot), whisker_r)
  } else {
    # Determine range of tsl plus any potential confidence bands, whose open
    # ends (infinite bounds) are drawn up to the edge of the panel
    tsl_r <- range(as.numeric(unlist(c(tsl, ci[left_ci_names]))), na.rm = TRUE, finite = TRUE)
  }


  if (!is.null(tsr)) {
    tsr <- sanitizeTsr(tsr)
    tsr_r <- range(as.numeric(unlist(c(tsr, ci[names(tsr)]))), na.rm = TRUE, finite = TRUE)

    if (!is.null(theme$y_range_min_size)) {
      tsr_r_size <- diff(tsr_r)
      if (tsr_r_size < theme$y_range_min_size) {
        tsr_r_mid <- 0.5 * tsr_r_size + tsr_r[1]
        half_min_range_size <- 0.5 * theme$y_range_min_size
        tsr_r <- c(tsr_r_mid - half_min_range_size, tsr_r_mid + half_min_range_size)
      }
    } else if (tsr_r[1] == tsr_r[2]) {
      level <- tsr_r[1]
      offset <- level %% 10
      tsr_r <- c(level - 10 - offset, level + 10 - offset)
    }
  }

  global_x <- getGlobalXInfo_tsggplot(
    tsl, tsr,
    fill_up = theme$fill_year_with_nas,
    fill_up_start = theme$fill_up_start,
    tick_dt = theme$axis_x_tick_dt,
    label_dt = theme$axis_x_label_dt,
    manual_ticks_x,
    pad = theme$axis_x_pad
  )

  # daily/weekly xts data is plotted on a Date-based x-axis (scale_x_date),
  # hourly on a POSIXct-based one (scale_x_datetime); everything else (ts,
  # monthly/quarterly/annual xts) is plotted on a numeric decimal-year
  # x-axis (scale_x_continuous) -- draw functions need to know which, so
  # their data lines up with the axis built below.
  use_date_scale <- global_x$dominant_freq %in% c("daily", "weekly", "hourly")

  if (!is.null(x_tick_text)) {
    if (inherits(theme$axis.line.x, "element_blank")) {
      warning("`x_tick_text` is ignored, as the theme has no x-axis.", call. = FALSE)
      x_tick_text <- NULL
    } else {
      x_tick_text <- prepare_x_tick_text(x_tick_text, global_x, theme$x_tick_text_color)
    }
  }

  # scale_x_date() would convert a POSIXct index via UTC, putting midnight
  # timestamps on the previous day in time zones ahead of UTC.
  if (global_x$dominant_freq %in% c("daily", "weekly")) {
    tsl <- lapply(tsl, xtsIndexToDate)
    if (!is.null(tsr)) tsr <- lapply(tsr, xtsIndexToDate)
    if (!is.null(ci)) {
      ci <- lapply(ci, function(levels) {
        lapply(levels, function(bounds) lapply(bounds, xtsIndexToDate))
      })
    }
  }

  # y can't be global in the first place, cause
  # tsr and tsl have different scales....
  # time series left
  if (!is.null(manual_value_ticks_l)) {
    left_ticks <- manual_value_ticks_l
    left_y <- list(
      y_range = range(manual_value_ticks_l),
      y_ticks = manual_value_ticks_l
    )
  } else {
    left_ticks <- do.call(find_ticks_function, list(tsl_r, theme$grids_x_count, theme$preferred_y_gap_sizes, theme$y_tick_force_integers, theme$range_must_not_cross_zero))
    left_y <- list(y_range = range(left_ticks), y_ticks = left_ticks)
  }
  # time series right
  if (!is.null(tsr)) {
    if (!is.null(manual_value_ticks_r)) {
      if (length(manual_value_ticks_r) != length(left_y$y_ticks)) {
        stop(
          "`manual_value_ticks_r` has ", length(manual_value_ticks_r), " ticks, but the left axis has ",
          length(left_y$y_ticks), ". Both need the same number, to share the grid lines.",
          if (is.null(manual_value_ticks_l)) " Use `manual_value_ticks_l` to set those of the left axis.",
          call. = FALSE
        )
      }
      right_ticks <- manual_value_ticks_r
      right_y <- list(
        y_range = range(manual_value_ticks_r),
        y_ticks = manual_value_ticks_r
      )
    } else {
      right_ticks <- do.call(find_ticks_function, list(tsr_r, length(left_ticks), theme$preferred_y_gap_sizes, theme$y_tick_force_integers, theme$range_must_not_cross_zero))
      right_y <- list(y_range = range(right_ticks), y_ticks = right_ticks)
    }
  } else {
    # define right_ticks anyway to avoid having to check for it further down
    right_ticks <- 1
  }

  if (!theme$grids_x_count_strict && is.null(manual_value_ticks_l) && is.null(manual_value_ticks_r)) {
    left_diff <- diff(left_ticks)
    left_d <- left_diff[1]
    left_ub <- left_ticks[length(left_ticks)]
    left_lb <- left_ticks[1]

    if (!is.null(tsr)) {
      right_diff <- diff(right_ticks)
      right_d <- right_diff[1]
      right_ub <- right_ticks[length(left_ticks)]
      right_lb <- right_ticks[1]
    }

    left_needs_extra_tick_top <- tsl_r[2] > left_ub - left_d * theme$y_tick_margin

    if (left_needs_extra_tick_top) {
      left_ticks <- c(left_ticks, left_ub + left_d)
      if (!is.null(tsr)) {
        right_ticks <- c(right_ticks, right_ub + right_d)
        right_ub <- right_ub + right_d
      }
    }

    left_needs_exta_tick_bottom <- tsl_r[1] < left_lb + left_d * theme$y_tick_margin

    if (left_needs_exta_tick_bottom) {
      left_ticks <- c(left_lb - left_d, left_ticks)
      if (!is.null(tsr)) {
        right_ticks <- c(right_lb - right_d, right_ticks)
        right_lb <- right_lb - right_d
      }
    }

    if (!is.null(tsr)) {
      right_needs_extra_tick_top <- tsr_r[2] > right_ub - right_d * theme$y_tick_margin

      if (right_needs_extra_tick_top) {
        left_ticks <- c(left_ticks, left_ub + left_d)
        right_ticks <- c(right_ticks, right_ub + right_d)
      }

      right_needs_extra_tick_bottom <- tsr_r[1] < right_lb + right_d * theme$y_tick_margin

      if (right_needs_extra_tick_bottom) {
        left_ticks <- c(left_lb - left_d, left_ticks)
        right_ticks <- c(right_lb - right_d, right_ticks)
      }
    }

    # Technically we could save ourselves all that correcting if manual ticks are not null.
    # This is just a convenient place to check.

    left_sign_ok <- (
      sign(left_ticks[1]) == sign(left_y$y_ticks[1]) || sign(left_ticks[1]) == 0
    ) && (
      sign(max(left_ticks)) == sign(max(left_y$y_ticks)) || sign(max(left_ticks)) == 0
    )

    right_sign_ok <-
      is.null(tsr) || (
        (
          sign(right_ticks[1]) == sign(right_y$y_ticks[1]) || sign(right_ticks[1]) == 0
        ) && (
          sign(max(right_ticks)) == sign(max(right_y$y_ticks)) || sign(max(right_ticks)) == 0
        )
      )

    # Only touch ticks if both sides are ok
    if (!theme$range_must_not_cross_zero || (left_sign_ok && right_sign_ok)) {
      left_y <- list(y_range = range(left_ticks), y_ticks = left_ticks)

      if (!is.null(tsr)) {
        right_y <- list(y_range = range(right_ticks), y_ticks = right_ticks)
      }
    }
  }

  # Set below (Global X-Axis section) if a quarterly-tick decoration layer
  # (geom_segment(), not a real ggplot2 axis element) gets added -- kept
  # around so tsggplotly() can find and strip the resulting trace, which
  # ggplotly() has no way to tell apart from real plotted data on its own.
  quarterly_tick_marks <- NULL

  # Extract valid theme elements from the provided theme listents]
  # by matching their names with the formal arguments of ggplot2::theme
  valid_theme_elements <- names(formals(ggplot2::theme))
  # Filter the theme list to include only valid theme elements
  theme_args <- theme[names(theme) %in% valid_theme_elements]

  if (is.null(labs$x)) {
    theme_args$axis.title.x <- element_blank()
  }
  # [[ ]]: labs$y would partial-match y_right
  if (is.null(labs[["y"]])) {
    theme_args$axis.title.y <- element_blank()
  }
  if (!is.null(labs$y_right)) {
    theme_args$axis.title.y.right <- element_text()
  }
  if (is.null(labs$color)) {
    theme_args$legend.title <- element_blank()
  }
  if (!auto_legend) {
    theme_args$legend.position <- "none"
  }

  if (!is.null(tsr) && !isTRUE(theme$legend_all_left)) {
    # Left- and right-axis series get their own, separately grouped guide-box
    # below the plot. ggplot2 places guide-boxes right next to each other by
    # default, which reads as one continuous legend -- add spacing so the two
    # groups are visually distinguishable, matching tsplot's topleft/topright
    # placement.
    theme_args$legend.spacing.x <- unit(2, "cm")
  }

  if (length(bar_ci_names) > 0 && !isFALSE(theme$ci_legend) && is.null(theme_args$legend.box)) {
    # The whiskers' legend is one more guide-box, and next to the others the
    # legend easily gets wider than the plot. Give each a row of its own.
    theme_args$legend.box <- "vertical"
    if (is.null(theme_args$legend.spacing.y)) theme_args$legend.spacing.y <- unit(0, "cm")
  }

  if (!inherits(theme$axis.line.y, "element_blank")) {
    # If the y-axis line theme is not identical to the default ggplot2
    # element_line
    if (!identical(theme$axis.line.y, element_line())) {
      # Assign the y-axis line theme to both left and right y-axis line
      # arguments
      theme_args$axis.line.y.left <- theme$axis.line.y
      theme_args$axis.line.y.right <- theme$axis.line.y
    } else {
      theme_args$axis.line.y.left <- theme$axis.line.y.left
      theme_args$axis.line.y.right <- theme$axis.line.y.right
    }
  } else {
    element_blank()
  }

  if (!inherits(theme$axis.text, "element_blank")) {
    if (identical(theme$axis.text, element_text())) {
      theme_args$axis.text.x <- theme$axis.text.x
      theme_args$axis.text.y.left <- theme$axis.text.y.left
      theme_args$axis.text.y.right <- theme$axis.text.y.right
    }

    if (theme$axis.text.x.pos == "mid") {
      # To position the labels between major tick marks, we repurpose minor
      # ticks as the actual tick marks, and use major
      # breaks only for positioning labels (hiding their tick lines).
      # segments are used to draw the minor ticks
      theme_args$axis.minor.ticks.length <- theme$axis.ticks.length
      theme_args$axis.minor.ticks.x.bottom <- theme$axis.ticks.x.bottom
      theme_args$axis.ticks.length <- unit(0, "cm") # hide major ticks as they are used only for labels
      theme_args$axis.minor.ticks.length <- -theme$axis.ticks.length # draw minor ticks inward
      segment_length <- as.numeric(theme$axis.minor.ticks.length)
      segment_x_bottom <- theme$axis.minor.ticks.x.bottom
      if (!inherits(theme$axis.text.x, "element_blank") && is.null(theme$axis.text.x$margin)) {
        theme_args$axis.text.x <- theme$axis.text.x
        theme_args$axis.text.x$margin <- margin(t = 10, unit = "pt")
      }
    }
  } else {
    # Explicitly set all axis text elements to blank
    theme_args$axis.text.x <- element_blank()
    theme_args$axis.text.y.left <- element_blank()
    theme_args$axis.text.y.right <- element_blank()
  }

  p <- ggplot() +
    do.call(ggplot2::theme, theme_args)

  if (theme$highlight_window) {
    p <- draw_tsggplot_highlight(p, global_x, left_y, theme)
  }

  # Split theme into left/right
  tt_r <- theme
  # Make sure we do not reuse line specs for the right axis (if left is not bars)
  if (!(left_as_bar || left_as_band)) {
    total_le <- length(tsl) + length(tsr)
    start_r <- (total_le - (length(tsr) - 1)):total_le

    tt_r$line_colors <- tt_r$line_colors[start_r]
    tt_r$linewidth <- tt_r$linewidth[start_r]
    tt_r$linetype <- tt_r$linetype[start_r]
    tt_r$show_points <- tt_r$show_points[start_r]
    tt_r$point_symbol <- tt_r$point_symbol[start_r]
    tt_r$NA_continue_line <- tt_r$NA_continue_line[start_r]
    tt_r$ci_colors <- tt_r$ci_colors[start_r]
  }

  # Whether the left- and right-axis series get two separately grouped
  # legends below the plot (one per axis) instead of one legend merged from
  # both. Only relevant when both axes are plain lines and thus share a
  # single "colour" aesthetic -- left_as_bar/left_as_band already put the
  # left series on a separate "fill" aesthetic, so those get a split legend
  # "for free" further down without needing this. Static (print/save) output
  # only: tsggplotly() still renders one merged legend for tsr charts.
  # The sum line of a bar chart is a colour-aesthetic entry too, so with a
  # tsr it needs the same treatment to stay in the left-axis group.
  sum_own_scale <- left_as_bar && isTRUE(theme$sum_as_line) && !is.null(theme$sum_legend) &&
    !is.null(tsr) && !isTRUE(theme$legend_all_left)
  split_legend <- sum_own_scale ||
    (!left_as_bar && !left_as_band && !is.null(tsr) && !isTRUE(theme$legend_all_left))

  # tsggplotly() can't convert the split legend (ggnewscale's scale-renaming
  # trick breaks plotly::ggplotly()'s geom conversion), so build the merged-
  # legend equivalent here too and stash it for tsggplotly() to use
  # transparently instead of erroring. Recursing with legend_all_left = TRUE
  # makes the inner call's own split_legend FALSE, so this doesn't recurse
  # further.
  merged_legend_fallback <- NULL
  if (split_legend) {
    fallback_args <- as.list(environment())
    fallback_args <- fallback_args[intersect(names(formals(tsggplot.list)), names(fallback_args))]
    fallback_args$theme <- theme
    fallback_args$theme$legend_all_left <- TRUE
    fallback_args$quiet <- TRUE
    fallback_args$output_format <- "plot"
    merged_legend_fallback <- do.call(tsggplot.list, c(list(tsl), fallback_args))
  }

  # Right-axis series, and their confidence bands, are drawn on the left
  # axis' scale; sec_axis() below labels them with the inverse transform.
  if (!is.null(tsr)) {
    scale <- function(x, min1, max1, min2, max2) {
      ((x - min1) / (max1 - min1)) * (max2 - min2) + min2
    }
    # Define the ranges
    left_min <- min(left_y$y_range)
    left_max <- max(left_y$y_range)
    right_min <- min(right_y$y_range)
    right_max <- max(right_y$y_range)
  }

  # Each CI's shaded band is its own fill scale (scale_fill_manual(), keyed
  # by CI group id) -- ggplot2 only allows one scale per aesthetic, so
  # without ggnewscale a second fill consumer (the other axis' CI, or the
  # band/bar fill scale added further down) would silently replace it,
  # leaving the replaced band's fill unmapped/invisible (#14).
  # new_scale_fill() starts a fresh "fill" generation for whatever comes
  # next, but is only added when something actually follows -- calling it
  # unconditionally would rename even a lone CI's scale away from plain
  # "fill", breaking e.g. plot$scales$get_scales("fill") for a chart that
  # never collides in the first place.
  ci_left <- if (!left_as_bar) ci[names(ci) %in% left_ci_names] else NULL
  ci_right <- if (!is.null(tsr)) ci[names(ci) %in% names(tsr)] else NULL
  band_or_bar_fill <- left_as_band || left_as_bar

  # length() rather than is.null(): subsetting ci by name gives an empty
  # list, not NULL, when none of an axis' series has a band
  if (length(ci_left) > 0) {
    p <- draw_tsggplot_ci(p, ci_left, theme,
      use_date_scale = use_date_scale,
      x = tsl, x_range = global_x$x_range, y_range = left_y$y_range
    )
    if (length(ci_right) > 0 || band_or_bar_fill) {
      p <- p + ggnewscale::new_scale_fill()
    }
  }

  if (length(ci_right) > 0) {
    ci_right <- lapply(ci_right, function(levels) {
      lapply(levels, function(bounds) {
        lapply(bounds, scale, right_min, right_max, left_min, left_max)
      })
    })
    # Colours start at the first right-axis line's, or after those the left
    # bands use, if they have more levels than there are left-axis lines
    n_left_colors <- max(if (band_or_bar_fill) 0 else length(tsl), sum(lengths(ci_left)))
    n_colors <- length(theme$ci_colors)
    tt_r$ci_colors <- theme$ci_colors[(n_left_colors + seq_len(sum(lengths(ci_right))) - 1) %% n_colors + 1]
    p <- draw_tsggplot_ci(p, ci_right, tt_r,
      use_date_scale = use_date_scale, side = "right",
      x = tsr, x_range = global_x$x_range, y_range = left_y$y_range
    )
    if (band_or_bar_fill) {
      p <- p + ggnewscale::new_scale_fill()
    }
  }

  ci_bars <- ci[bar_ci_names]
  if (left_as_bar) {
    ## draw barplot
    p <- draw_tsggplot_bars(p, tsl,
      group_bar_chart = group_bar_chart,
      slot = if (!is.null(bar_group)) bar_slot,
      theme = theme,
      use_date_scale = use_date_scale,
      as_datetime = global_x$dominant_freq == "hourly"
    )
    if (length(ci_bars) > 0) {
      # right after the bars' legend, see the guides at the end
      guide_args <- list(ncol = theme$legend_col, order = 2)
      if (!is.null(tsr) && !isTRUE(theme$legend_all_left)) {
        guide_args$position <- "bottom"
      }
      p <- draw_tsggplot_bar_ci(p, ci_bars, tsl, theme,
        y_range = left_y$y_range,
        slot = if (!is.null(bar_group)) bar_slot,
        use_date_scale = use_date_scale,
        as_datetime = global_x$dominant_freq == "hourly",
        guide_args = guide_args
      )
    }
    if (theme$sum_as_line) {
      reduced <- Reduce("+", tsl)
      p <- draw_sum_as_ggline(p, reduced, theme, use_date_scale = use_date_scale)
      if (sum_own_scale) {
        # the sum belongs to the left axis: own colour scale/guide, so it
        # isn't listed with the right-axis lines (cf. the split legend below)
        p <- p + scale_color_manual(
          values = setNames(unname(theme$sum_line_color), theme$sum_legend)
        )
        if (auto_legend) {
          p <- p + guides(color = guide_legend(ncol = theme$legend_col, position = "bottom", order = 2, override.aes = list(fill = NA)))
        }
        p <- p + ggnewscale::new_scale_color()
      }
    }
  } else {
    # draw lineplot
    p <- draw_tsggplot_lines(p, tsl, theme = theme, bandplot = left_as_band, use_date_scale = use_date_scale)

    if (split_legend) {
      # tsl and tsr would otherwise share one "colour" aesthetic and get
      # merged by ggplot2 into a single legend. Give the left-axis series
      # their own colour scale/guide now, then start a fresh colour scale
      # via new_scale_color() before the right-axis lines are drawn below,
      # so each side ends up with its own, independently positioned guide.
      # This has to happen right here, interleaved with the geoms it
      # applies to -- ggnewscale tracks which "generation" of the colour
      # aesthetic a scale belongs to by the order components are added to
      # the plot, not by aesthetic name, so this scale/guide pair can't be
      # deferred to the end the way the merged-legend case does below.
      p <- p + scale_color_manual(
        values = setNames(theme$line_colors[seq_along(tsl)], names(tsl))
      )
      if (auto_legend) {
        p <- p + guides(color = guide_legend(ncol = theme$legend_col, position = "bottom", override.aes = list(fill = NA)))
      }
      p <- p + ggnewscale::new_scale_color()
    }
  }

  # RIGHT PLOT #######################
  if (!is.null(tsr)) {
    # Apply the scaling function to the secondary data
    scaled_tsr <- lapply(tsr, scale, right_min, right_max, left_min, left_max)

    if (band_or_bar_fill) {
      # Opaque bars/areas would cover the right-axis bands. Only the layers
      # are moved: adding the bands after the bars would make ggnewscale
      # rename the bars' geom, which ggplotly() can't convert.
      is_right_ci <- vapply(p$layers, function(l) identical(attr(l$data, "tsggplot_ci"), "right"), logical(1))
      p$layers <- c(p$layers[!is_right_ci], p$layers[is_right_ci])
    }

    # Add `tsr` as secondary time series
    p <- draw_tsggplot_lines(p, scaled_tsr, theme = tt_r, bandplot = FALSE, true_values = tsr, use_date_scale = use_date_scale)
  }

  if (!inherits(theme$axis.line.y, "element_blank")) {
    # Compute y-axis limits in a separate variable
    y_lim <- if (!inherits(theme$axis.line.y.left, "element_blank") &&
      inherits(theme$axis.line.y.right, "element_blank") &&
      !is.null(tsr)) {
      range(left_y$y_range, scaled_tsr, 0)
    } else if (!inherits(theme$axis.line.y.left, "element_blank")) {
      left_y$y_range
    } else {
      NULL
    }

    left_y$y_labels <- y_tick_labels(left_y$y_ticks, theme$y_tick_digits, format = theme$y_tick_format)
    if (!is.null(tsr)) {
      right_y$y_labels <- y_tick_labels(right_y$y_ticks, theme$y_tick_digits,
        side = 2, format = theme$y_tick_format
      )
    }

    # Remove limits from scale_y_continuous and add coord_cartesian
    p <- p + scale_y_continuous(
      labels = if (!inherits(theme$axis.line.y.left, "element_blank")) {
        left_y$y_labels
      } else {
        NULL
      },
      breaks = if (!inherits(theme$axis.line.y.left, "element_blank")) {
        left_y$y_ticks
      } else {
        NULL
      },
      minor_breaks = NULL,
      sec.axis = if (!inherits(theme$axis.line.y.right, "element_blank") && !is.null(tsr)) {
        sec_axis(
          transform = ~ scale(., left_min, left_max, right_min, right_max),
          # chosen to be on the same grid lines as the left ones
          breaks = right_y$y_ticks,
          labels = right_y$y_labels,
          name = labs$y_right
        )
      } else {
        waiver()
      },
      expand = c(0, 0)
    ) + coord_cartesian(ylim = y_lim)
  } else {
    p <- p +
      scale_y_continuous(
        minor_breaks = NULL,
        expand = c(0, 0)
      )
  }

  # Global X-Axis ###################
  year_labels <- NULL
  if (!inherits(theme$axis.line.x, "element_blank")) {
    if (exists("segment_length")) {
      brks <- global_x$yearly_tick_pos
      is_date_scale <- global_x$dominant_freq %in% c("daily", "weekly", "hourly")

      # Label mid-points (labels centered within each year's bin) are only
      # used by the numeric (ts/monthly/quarterly/annual) scale below --
      # date-based scales (daily/weekly/hourly) hand tick placement to
      # ggplot2's own scale_x_date()/scale_x_datetime() instead, and their
      # yearly_tick_pos/quarterly_tick_pos are Date/POSIXct, for which this
      # arithmetic (e.g. summing two Date/POSIXct values) isn't meaningful.
      if (!is_date_scale) {
        if (length(brks) < 2) {
          # A single tick (e.g. a series short enough that only one yearly/
          # quarterly boundary falls within its padded range) has no "next"
          # tick to center a mid-point label between -- and the usual
          # mid-point formula's result would fall outside [min(brks),
          # max(brks)] and get filtered out anyway, leaving no breaks/labels
          # at all. Label the single tick directly at its own position
          # instead.
          mid_pts <- brks
          labs_pt <- global_x$year_labels_start
        } else {
          tick_spacing <- diff(brks)[1]
          mid_all <- c(
            (brks[-length(brks)] + brks[-1]) / 2,
            brks[length(brks)] + tick_spacing / 2
          )
          is_valid <- mid_all >= min(brks) & mid_all <= max(brks)
          mid_pts <- mid_all[is_valid]
          labs_pt <- global_x$year_labels_start[is_valid]
        }
        year_labels <- data.frame(
          x = mid_pts, label = as.character(labs_pt),
          year = floor(as.numeric(if (length(brks) < 2) brks else brks[is_valid]) + 1e-6)
        )
        # ggplot2 drops labels outside of the axis
        year_labels <- year_labels[mid_pts >= global_x$x_range[1] & mid_pts <= global_x$x_range[2], ]
      }

      # choose scale type depending on frequency
      if (global_x$dominant_freq %in% c("daily", "weekly")) {
        date_scale_args <- list(
          limits = as.Date(global_x$x_range),
          expand = c(0, 0)
        )
        if (identical(theme$axis_x_date_ticks, "years")) {
          # Fixed year-based spacing, regardless of the series' own span --
          # matches the numeric (ts/monthly/quarterly/annual) x-axis'
          # always-year-based convention, but produces an NA tick for
          # anything shorter than a year (the "auto" default's whole
          # reason for existing).
          date_scale_args$date_breaks <- paste0(theme$axis_x_label_dt, " years")
          date_scale_args$date_labels <- "%Y"
        }
        p <- p +
          do.call(scale_x_date, date_scale_args) +
          guides(x = guide_axis(check.overlap = TRUE))
      } else if (global_x$dominant_freq == "hourly") {
        datetime_scale_args <- list(
          limits = global_x$x_range,
          expand = c(0, 0)
        )
        if (identical(theme$axis_x_date_ticks, "years")) {
          datetime_scale_args$date_breaks <- paste0(theme$axis_x_label_dt, " years")
          datetime_scale_args$date_labels <- "%Y"
        }
        p <- p +
          do.call(scale_x_datetime, datetime_scale_args) +
          guides(x = guide_axis(check.overlap = TRUE))
      } else {
        p <- p +
          scale_x_continuous(
            breaks = mid_pts,
            minor_breaks = global_x$yearly_tick_pos,
            labels = labs_pt,
            limits = c(global_x$x_range[1], global_x$x_range[2]),
            expand = c(0, 0)
          ) +
          # check.overlap drops whichever yearly labels would collide, the
          # same fallback base R's axis() applies automatically in tsplot().
          guides(x = guide_axis(minor.ticks = TRUE, check.overlap = TRUE))
      }

      if (theme$quarterly_ticks && is.null(manual_ticks_x) && !is.null(global_x$quarterly_tick_pos)) {
        # Filter out overlapping quarterly ticks -- a very short series (or
        # a small axis_x_pad) may leave none beyond the yearly ones already
        # drawn
        q_ticks <- setdiff(global_x$quarterly_tick_pos, brks)

        if (length(q_ticks) > 0) {
          # Build a df of segment endpoints plotted in data coordinates
          panel <- ggplot_build(p)$layout$panel_params[[1]]
          y_min <- panel$y.range[1]
          y_rng <- diff(panel$y.range)
          # cheating here a bit because we neeed to translate grid units
          # (axis.minor.ticks.length) that make sense in the drawing coordinate
          # to data coordinates
          tick_h <- y_rng * segment_length / 100

          tick_df <- data.frame(
            x    = q_ticks,
            xend = q_ticks,
            y    = y_min,
            yend = y_min + tick_h
          )
          quarterly_tick_marks <- list(
            x = q_ticks,
            y_range = range(y_min, y_min + tick_h),
            # tick height as a fraction of the panel, so tsggplotly() can
            # redraw the marks in plotly's own "y domain" units
            height_frac = tick_h / y_rng
          )

          geom_args <- c(
            list(
              data = tick_df,
              mapping = aes(
                x = .data$x, y = .data$y,
                xend = .data$xend, yend = .data$yend
              ),
              inherit.aes = FALSE
            ),
            segment_x_bottom
          )

          p <- p + do.call(geom_segment, geom_args)
        }
      }
    } else {
      # no segment_length case
      if (global_x$dominant_freq %in% c("daily", "weekly")) {
        p <- p +
          scale_x_date(
            limits = as.Date(global_x$x_range, origin = "1970-01-01"),
            expand = c(0, 0)
          ) +
          guides(x = guide_axis(check.overlap = TRUE))
      } else if (global_x$dominant_freq == "hourly") {
        p <- p +
          scale_x_datetime(
            limits = global_x$x_range,
            expand = c(0, 0)
          ) +
          guides(x = guide_axis(check.overlap = TRUE))
      } else {
        p <- p +
          scale_x_continuous(
            breaks = global_x$yearly_tick_pos,
            limits = c(global_x$x_range[1], global_x$x_range[2]),
            expand = c(0, 0)
          ) +
          guides(x = guide_axis(check.overlap = TRUE))
      }
    }
  } else {
    p <- p +
      scale_x_continuous(
        breaks = NULL, labels = NULL, minor_breaks = NULL
      )
  }

  # Set the colors
  if (left_as_band || left_as_bar) {
    line_names <- names(tsr)
    fill_colors <- if (left_as_band) {
      theme$band_fill_color
    } else {
      theme$bar_fill_color
    }
    p <- p + scale_fill_manual(
      values = setNames(fill_colors, names(tsl)),
    )
    color_values <- setNames(theme$line_colors[seq_along(line_names)], line_names)
    if (left_as_bar && isTRUE(theme$sum_as_line) && !is.null(theme$sum_legend) && !sum_own_scale) {
      color_values <- c(color_values, setNames(unname(theme$sum_line_color), theme$sum_legend))
    }
    p <- p + scale_color_manual(values = color_values)
    if (auto_legend) {
      if (!is.null(tsr) && !isTRUE(theme$legend_all_left)) {
        # left series (bars/bands) and right series (lines) are already on
        # separate aesthetics (fill vs colour), so they already render as
        # two separate guide boxes below the plot, no new_scale_color()
        # needed.
        p <- p + guides(
          fill = guide_legend(ncol = theme$legend_col, position = "bottom", order = 1),
          color = guide_legend(ncol = theme$legend_col, position = "bottom", order = 3, override.aes = list(fill = NA))
        )
      } else {
        p <- p + guides(
          # before the whiskers' legend, 0 is ggplot2's default order
          fill = guide_legend(ncol = theme$legend_col, order = if (length(ci_bars) > 0) 1 else 0),
          color = guide_legend(ncol = theme$legend_col, override.aes = list(fill = NA))
        )
      }
    }
  } else if (split_legend) {
    # The left-axis colour scale/guide was already added above, right
    # before new_scale_color() and the right-axis lines were drawn.
    p <- p + scale_color_manual(
      values = setNames(tt_r$line_colors, names(tsr))
    )
    if (auto_legend) {
      p <- p + guides(color = guide_legend(ncol = theme$legend_col, position = "bottom", override.aes = list(fill = NA)))
    }
  } else {
    line_names <- c(names(tsl), names(tsr))
    p <- p + scale_color_manual(
      values = setNames(theme$line_colors, line_names)
    )
    if (auto_legend) {
      p <- p + guides(
        color = guide_legend(
          ncol = theme$legend_col,
          override.aes = list(fill = NA)
        )
      )
    }
  }

  if (!is.null(labs)) {
    lab_args <- labs[!vapply(labs, is.null, logical(1))]
    # y_right isn't a real ggplot2 label; passing it to labs() only
    # triggers an "Ignoring unknown labels" message on every build.
    lab_args$y_right <- NULL
    p <- p + do.call(ggplot2::labs, lab_args)
  }

  if (!is.null(x_tick_text)) {
    x_tick_text <- align_with_years(x_tick_text, year_labels)
    p <- draw_x_tick_text(p, x_tick_text, theme, global_x$dominant_freq, ticks = year_labels)
  }

  # Attach the axis metadata already computed above, so tsggplotly() can
  # build a real plotly yaxis2 for the secondary axis instead of guessing.
  attr(p, "tsggplot_meta") <- list(
    global_x = global_x,
    left_y = left_y,
    right_y = if (!is.null(tsr)) right_y else NULL,
    y_right_label = labs$y_right,
    # tsggplotly() can't convert the ggnewscale-based split legend directly
    # (ggplotly() drops the split-off geom's data), so it converts
    # merged_legend_fallback instead and re-splits the resulting plotly
    # traces into two plotly legends using these series names -- computed
    # here (not on merged_legend_fallback, whose own split_legend is always
    # FALSE) since it's the same tsl/tsr split either way.
    split_legend = split_legend,
    legend_groups = list(
      left = c(names(tsl), if (sum_own_scale) theme$sum_legend),
      right = names(tsr)
    ),
    merged_legend_fallback = merged_legend_fallback,
    quarterly_tick_marks = quarterly_tick_marks
  )

  if (output_format != "plot") {
    save <- modifyList(list(height = 210, width = 297, units = "mm"), as.list(save))
    if (is.null(save$filename)) {
      stop(
        "`save$filename` is required when `output_format` is not \"plot\", ",
        "e.g. save = list(filename = \"chart.pdf\")."
      )
    }
    if (!grepl(sprintf("[.]%s$", output_format), save$filename)) {
      save$filename <- sprintf("%s.%s", save$filename, output_format)
    }
    save$plot <- p
    do.call(ggsave, save)
    invisible(save$filename)
  } else if (quiet) {
    p
  } else {
    c(list(plot = p), attr(p, "tsggplot_meta"))
  }
}
