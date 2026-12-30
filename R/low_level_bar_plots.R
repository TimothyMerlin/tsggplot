#' Places of the bar series within a period
#'
#' @param bar_group as passed to tsggplot()
#' @param series names of the bar series
#' @return the number of each series' group
#' @noRd
get_bar_slots <- function(bar_group, series) {
  if (!is.atomic(bar_group) || anyNA(bar_group) || length(bar_group) != length(series)) {
    stop(
      "`bar_group` must have one group for each of the ", length(series), " bar series.",
      call. = FALSE
    )
  }
  # unlike as.character(), keeps the names
  group <- vapply(bar_group, as.character, character(1))
  names(group) <- names(bar_group)
  groups <- unique(unname(group))
  if (!is.null(names(group))) {
    if (anyDuplicated(series) > 0 || !setequal(names(group), series)) {
      stop(
        "The names of `bar_group` must be those of the bar series: ",
        paste(series, collapse = ", "), ". Without names, it is in their order.",
        call. = FALSE
      )
    }
    group <- group[series]
  }
  match(group, groups)
}

#' Range of stacked bars or areas, including 0
#'
#' @param x list of series
#' @param slot number for each of them, those with the same one are stacked
#' @noRd
get_bar_range <- function(x, slot) {
  values <- do.call("cbind", unname(x))
  values <- matrix(as.numeric(values), nrow = NROW(values))
  values[is.na(values)] <- 0
  # positive and negative values are stacked separately
  range(0, unlist(lapply(unique(slot), function(s) {
    stack <- values[, slot == s, drop = FALSE]
    c(rowSums(pmin(stack, 0)), rowSums(pmax(stack, 0)))
  })))
}

#' Draw the bars
#'
#' @param p ggplot
#' @param x list of the bar series
#' @param group_bar_chart as passed to tsggplot()
#' @param slot NULL, or the place of each series from get_bar_slots()
#' @param theme,use_date_scale as in the other draw functions
#' @param as_datetime logical, are the bars on a POSIXct-based x-axis?
#' @importFrom ggplot2 aes geom_col position_dodge2 position_stack resolution
#' @noRd
draw_tsggplot_bars <- function(p, x, group_bar_chart = FALSE, slot = NULL, theme = NULL, use_date_scale = FALSE,
                               as_datetime = FALSE) {
  n_ts <- length(x)
  series <- names(x)

  data <- do.call(rbind, lapply(1:n_ts, function(i) {
    data.frame(
      time = getNumericTimeIndex(x[[i]], use_date_scale = use_date_scale),
      value = as.numeric(x[[i]]),
      series = factor(series[i], levels = series)
    )
  }))

  attr(data, "tsggplot_hover") <- lapply(seq_len(n_ts), function(i) {
    d <- data[data$series == series[i], ]
    hover_entry(series[i], "bar", d$time, d$value, period_labels(x[[i]]), d$value)
  })

  if (group_bar_chart && n_ts > 1) {
    position <- position_dodge2(padding = theme$bar_gap, preserve = "single")
  } else {
    position <- position_stack()
  }

  # Bars of a group are stacked, as they're at the same place. Groups are where
  # position_dodge2() would put as many single series.
  width <- NULL
  if (!is.null(slot) && max(slot) > 1) {
    # Dates count days, but a datetime axis (and the width on it) seconds
    if (as_datetime && inherits(data$time, "Date")) data$time <- as.POSIXct(data$time)
    # as wide as geom_col() makes a single bar
    slot_width <- 0.9 * resolution(as.numeric(data$time), zero = FALSE) / max(slot)
    width <- slot_width * (1 - theme$bar_gap)
    data$time <- data$time + slot_width * (slot[as.integer(data$series)] - 1 + theme$bar_gap / 2)
  }
  # fill colors/legend are applied once by the caller's own
  # scale_fill_manual() (tsggplot.list()), which would otherwise replace
  # this one anyway and print a "Scale for fill is already present" message
  bar_args <- list(
    data = data,
    mapping = aes(
      x = time,
      y = value,
      fill = series
    ),
    position = position,
    just = 0,
    colour = theme$bar_border_color,
    linewidth = theme$bar_border_linewidth
  )
  # NULL isn't the default for ggplot2, it warns
  if (!is.null(width)) bar_args$width <- width
  p + do.call(geom_col, bar_args)
}
