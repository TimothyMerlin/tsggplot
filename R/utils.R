# Only part of base R since 4.4.0
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Labels of y ticks
#'
#' Only the labels are rounded, the ticks stay at their positions. Without
#' \code{digits}, ticks of up to 6 significant digits are their own labels.
#' Longer ones get as few decimals as possible without moving a label by more
#' than 1 percent of the gap between ticks.
#'
#' @param ticks numeric vector
#' @param digits NULL, or number of decimals, for both axes or the left and
#' right one. NA is the same as NULL for one axis.
#' @param side 1 for the left axis, 2 for the right one
#' @param format NULL, or a function that turns ticks into labels, or a list of
#' one for the left and right axis. Takes precedence over \code{digits}.
#' @return \code{ticks} if they're fine as they are (but with an exact 0), else a
#' character vector
#' @noRd
y_tick_labels <- function(ticks, digits = NULL, side = 1, format = NULL) {
  if (!is.null(digits)) {
    valid <- length(digits) %in% 1:2 && (is.numeric(digits) || all(is.na(digits))) &&
      all(is.na(digits) | (digits >= 0 & digits <= 15 & digits == round(digits)))
    if (!valid) {
      stop(
        "`y_tick_digits` must be a whole number from 0 to 15, or two of them ",
        "for the left and right axis.",
        call. = FALSE
      )
    }
    # other names can be left over from picking the numbers out of a vector
    if (!any(names(digits) %in% c("left", "right"))) digits <- unname(digits)
    digits <- option_of_axis(digits, side, "y_tick_digits")
  }
  if (!is.null(format) && !is.function(format)) {
    is_valid <- function(f) is.null(f) || is.function(f)
    if (!is.list(format) || !all(vapply(format, is_valid, logical(1))) ||
      (is.null(names(format)) && length(format) != 2)) {
      stop(
        "`y_tick_format` must be a function, or a list of functions with the names ",
        "\"left\" and \"right\".",
        call. = FALSE
      )
    }
    format <- option_of_axis(format, side, "y_tick_format")
  }

  gaps <- diff(sort(unique(ticks)))
  # e.g. 5.55e-17 instead of 0, from seq(-0.3, 0.3, 0.1)
  if (length(gaps) > 0) ticks[abs(ticks) < 1e-9 * max(gaps)] <- 0

  if (!is.null(format)) {
    labels <- format(ticks)
    if (!is.atomic(labels) || length(labels) != length(ticks)) {
      stop(
        "`y_tick_format` must return one label per tick: ", length(ticks), " for the ",
        c("left", "right")[side], " axis, not ", length(labels), ".",
        call. = FALSE
      )
    }
    labels <- unname(as.character(labels))
    labels[is.na(labels)] <- ""
    return(labels)
  }

  # adding 0 turns -0 into 0
  if (!is.null(digits) && !is.na(digits)) {
    return(formatC(round(ticks, digits) + 0, format = "f", digits = digits))
  }

  is_long <- abs(signif(ticks, 6) - ticks) > 1e-9 * max(abs(ticks))
  if (!any(is_long) || length(gaps) == 0) {
    return(ticks)
  }
  digits <- 0
  while (digits < 15 && any(abs(round(ticks, digits) - ticks) > 0.01 * min(gaps))) {
    digits <- digits + 1
  }
  vapply(round(ticks, digits) + 0, base::format, character(1), digits = 15, scientific = FALSE)
}

#' Value of a theme option for one of the y-axes
#'
#' @param x vector or list with a single value for both axes, or one for the left
#' and one for the right axis, in this order or with these names
#' @param side 1 for the left axis, 2 for the right one
#' @param option name of the option, for the error message
#' @return NULL if \code{x} has names, but not that of this axis
#' @noRd
option_of_axis <- function(x, side, option) {
  if (is.null(names(x))) {
    return(x[[min(side, length(x))]])
  }
  axes <- c("left", "right")
  if (!all(names(x) %in% axes) || anyDuplicated(names(x)) > 0) {
    stop("The names of `", option, "` must be \"left\" and \"right\".", call. = FALSE)
  }
  if (axes[side] %in% names(x)) x[[axes[side]]]
}

#' Compute Decimal Time from a ts Period Vector
#'
#' Standard ts object use a vector of length two to store a period. E.g. 2010,1 means first quarter of 2010,
#' if the series was quarterly and first month if the series was monthly etc.
#'
#' @param v integer vector denoting a point in time
#' @param f frequency
#' @noRd
compute_decimal_time <- function(v, f) {
  multi <- 1 / f
  (v[2] - 1) * multi + v[1]
}

#' Convert a ts/xts index to a numeric decimal-year time index
#'
#' Shared by \code{getGlobalXInfo_tsggplot} (for computing axis ticks/ranges)
#' and the tsggplot draw functions (for plotting data), so that plotted data
#' and axis ticks are always on the same numeric scale.
#'
#' When \code{use_date_scale} is TRUE (daily/weekly xts, plotted on a
#' \code{scale_x_date} x-axis), the raw index is returned unchanged instead --
#' \code{ggplot2}'s Date scale coerces it (e.g. truncating POSIXct to Date)
#' the same way it always has for this case.
#'
#' @param x object of class ts or xts
#' @param use_date_scale logical, is this plotted on a Date-based x-axis?
#' @noRd
getNumericTimeIndex <- function(x, use_date_scale = FALSE) {
  if (use_date_scale) {
    return(time(x))
  }
  if (inherits(x, "ts")) {
    return(as.numeric(time(x)))
  }
  if (!inherits(x, "xts")) stop("Input must be 'ts' or 'xts'.")

  idx <- zoo::index(x)
  tcl <- attr(attr(x, "index"), "tclass")
  if (is.null(tcl)) tcl <- class(idx)

  if ("yearqtr" %in% tcl) {
    return(as.numeric(zoo::as.yearqtr(idx)))
  }
  if ("yearmon" %in% tcl) {
    return(as.numeric(zoo::as.yearmon(idx)))
  }

  days_in_year <- function(y) {
    ifelse(((y %% 4 == 0) & (y %% 100 != 0)) | (y %% 400 == 0), 366, 365)
  }

  y <- as.numeric(format(idx, "%Y"))
  d <- as.numeric(format(idx, "%j"))
  # Intraday fraction: 0 for Date-classed indices (daily/weekly/yearly),
  # so this stays backward compatible; only POSIXct indices (e.g. hourly)
  # contribute a nonzero fraction, avoiding same-day observations
  # collapsing onto a single x position.
  frac_day <- (as.numeric(format(idx, "%H")) +
    as.numeric(format(idx, "%M")) / 60 +
    as.numeric(format(idx, "%S")) / 3600) / 24
  y + (d - 1 + frac_day) / days_in_year(y)
}

#' POSIXct index to Date in the index's own time zone
#'
#' Plain \code{as.Date()} converts POSIXct via UTC, which shifts midnight
#' timestamps to the previous day in time zones ahead of UTC.
#'
#' @param idx index vector (POSIXct, Date or other)
#' @noRd
indexAsDate <- function(idx) {
  if (!inherits(idx, "POSIXt")) {
    return(idx)
  }
  tz <- attr(idx, "tzone")[1]
  if (is.null(tz) || is.na(tz)) tz <- ""
  as.Date(format(idx, "%Y-%m-%d", tz = tz))
}

xtsIndexToDate <- function(x) {
  if (!xts::is.xts(x) || !inherits(zoo::index(x), "POSIXt")) {
    return(x)
  }
  xts::xts(zoo::coredata(x), order.by = indexAsDate(zoo::index(x)))
}

#' Half-period shift used to center a line/ci band within its period
#'
#' \code{frequency()} is unreliable for xts objects (e.g. it can return a
#' minuscule fraction based on second-level spacing), so for any xts input
#' the shift is instead derived from the median spacing of the same index
#' (\code{getNumericTimeIndex}) used to plot the data, keeping units
#' consistent whichever axis it ends up on: decimal-year numbers on the
#' numeric axis (\code{use_date_scale = FALSE}), or native Date/POSIXct
#' arithmetic (days/seconds respectively) on the Date-based axis
#' (\code{use_date_scale = TRUE}). \code{frequency()} remains the basis for
#' the shift only for genuine \code{ts} objects, where it's always exact.
#'
#' @param x object of class ts or xts
#' @param use_date_scale logical, is this plotted on a Date-based x-axis?
#' @noRd
getLineToMiddleShift <- function(x, use_date_scale = FALSE) {
  if (inherits(x, "ts")) {
    return((1 / frequency(x)) / 2)
  }
  xx <- getNumericTimeIndex(x, use_date_scale = use_date_scale)
  if (length(xx) < 2) {
    return(0)
  }
  stats::median(diff(as.numeric(xx))) / 2
}

getGlobalXInfo_tsggplot <- function(tsl, tsr, fill_up, fill_up_start, tick_dt, label_dt, manual_ticks, pad = NULL) {
  global_x <- list()
  x_pad <- 0

  # Combine left and right series
  if (!is.null(tsr)) {
    all_ts <- c(tsl, tsr)
  } else {
    all_ts <- tsl
  }

  if (identical(fill_up, "auto")) {
    # a few days of hourly data would hardly be visible on a whole year
    fill_up <- !any(vapply(all_ts, function(x) {
      inherits(x, "xts") && NROW(x) > 1 && xts::periodicity(x)$scale == "hourly"
    }, logical(1)))
  } else if (!isTRUE(fill_up) && !isFALSE(fill_up)) {
    stop("The theme option `fill_year_with_nas` must be TRUE, FALSE or \"auto\".", call. = FALSE)
  }

  if (is.null(manual_ticks)) {
    if (fill_up) {
      all_ts <- lapply(all_ts, function(x) {
        fill_year_with_nas(x, fill_up_start = fill_up_start)
      })
    }

    # Compute combined range
    all_time <- unlist(lapply(all_ts, getNumericTimeIndex))
    global_x$x_range <- range(all_time)

    # Align the start to the nearest quarter boundary at or before the data
    global_x$x_range[1] <- trunc(global_x$x_range[1] * 4) / 4

    # How far past the last data point to extend the visible axis, in
    # years. A user-supplied pad (theme's axis_x_pad) applies as-is.
    # fill_year_with_nas already extends the series to the end of its year
    # (like tsplot), so it needs no further margin by default. Otherwise the
    # margin scales to the series' own span, so a handful of days of data
    # isn't dwarfed by a fixed multi-month margin, capped at a quarter once
    # the series spans a quarter or more.
    span <- diff(range(all_time))
    x_pad <- if (!is.null(pad)) {
      pad
    } else if (fill_up) {
      0
    } else {
      min(0.25, max(span * 0.25, 1 / 365))
    }
    global_x$x_range[2] <- global_x$x_range[2] + x_pad

    # Tick positions and labels
    global_x$yearly_tick_pos <- seq(
      floor(global_x$x_range[1]),
      global_x$x_range[2],
      tick_dt
    )

    labels <- seq(
      floor(global_x$x_range[1]),
      global_x$x_range[2],
      label_dt
    )

    global_x$year_labels_start <- ifelse(
      global_x$yearly_tick_pos %in% labels,
      global_x$yearly_tick_pos, ""
    )
  } else {
    global_x$x_range <- range(manual_ticks)
    global_x$yearly_tick_pos <- manual_ticks
    global_x$year_labels_start <- manual_ticks
  }

  # Year bounds
  global_x$min_year <- trunc(global_x$x_range[1])
  global_x$max_year <- trunc(global_x$x_range[2])

  # Quarterly ticks
  if (tick_dt == 1) {
    global_x$quarterly_tick_pos <- seq(
      from = as.numeric(global_x$x_range[1]),
      to = as.numeric(global_x$x_range[2]),
      by = 0.25
    )
    global_x$year_labels_middle_q <- NULL
  } else {
    global_x$quarterly_tick_pos <- NULL
    global_x$year_labels_middle_q <- NULL
  }

  global_x$dominant_freq <- {
    scales <- sapply(all_ts, function(x) {
      if (inherits(x, "xts")) xts::periodicity(x)$scale else "ts"
    })
    if ("hourly" %in% scales) {
      "hourly"
    } else if ("daily" %in% scales) {
      "daily"
    } else if ("weekly" %in% scales) {
      "weekly"
    } else if ("monthly" %in% scales) {
      "monthly"
    } else if ("quarterly" %in% scales) {
      "quarterly"
    } else if ("yearly" %in% scales) {
      "annual"
    } else if ("ts" %in% scales) {
      "ts"
    } else {
      "annual"
    }
  }

  if (global_x$dominant_freq %in% c("daily", "weekly") && !is.null(global_x$quarterly_tick_pos)) {
    global_x$quarterly_tick_pos <- zoo::as.Date(zoo::as.yearqtr(global_x$quarterly_tick_pos))
    global_x$yearly_tick_pos <- zoo::as.Date(zoo::as.yearqtr(global_x$yearly_tick_pos))
    # Coerce to Date so the day-count padding below adds days, not seconds.
    date_range <- range(do.call(c, lapply(all_ts, function(x) indexAsDate(zoo::index(x)))))
    # Same trailing margin as above, translated from years to days -- this
    # branch otherwise recomputes x_range from the raw (possibly fill_up-
    # padded) index and would lose it entirely.
    global_x$x_range <- c(date_range[1], date_range[2] + round(x_pad * 365.25))
  } else if (global_x$dominant_freq == "hourly" && !is.null(global_x$quarterly_tick_pos)) {
    # Same idea as daily/weekly above, but keeping full POSIXct (not Date)
    # precision throughout, since hourly data needs sub-day resolution --
    # plotted on scale_x_datetime(), not scale_x_date().
    raw_index <- do.call(c, lapply(all_ts, zoo::index))
    tz <- attr(raw_index, "tzone")
    if (is.null(tz)) tz <- ""
    global_x$quarterly_tick_pos <- as.POSIXct(zoo::as.Date(zoo::as.yearqtr(global_x$quarterly_tick_pos)), tz = tz)
    global_x$yearly_tick_pos <- as.POSIXct(zoo::as.Date(zoo::as.yearqtr(global_x$yearly_tick_pos)), tz = tz)
    time_range <- range(as.POSIXct(raw_index, tz = tz))
    # Same trailing margin as above, translated from years to seconds
    global_x$x_range <- c(time_range[1], time_range[2] + x_pad * 365.25 * 86400)
  }

  global_x
}

# Make sure right axis object is of appropriate class.
sanitizeTsr <- function(tsr) {
  if (is.null(tsr)) {
    return(tsr)
  } else if (inherits(tsr, "mts")) {
    as.list(tsr)
  } else if (inherits(tsr, "ts")) {
    list(tsr)
  } else if (inherits(tsr, "list")) {
    tsr
  } else {
    stop("Time series object to be plotted on the right axis,
         has to be either of class ts, mts or list.")
  }
}

findGapSize <- function(r, tick_count) {
  d <- diff(r)
  raw_tick_size <- d / (tick_count - 1)
  m <- ceiling(log(raw_tick_size, 10) - 1)
  pow10m <- 10^m
  ceil_tick_size <- ceiling(raw_tick_size / pow10m) * pow10m
  ceil_tick_size
}

# Default for tsggplot()'s find_ticks_function argument, called by name via
# do.call(), so keep the name stable.
findTicks <- function(r, tick_count, preferred_gap_sizes, round_ticks = FALSE, preserve_sign = FALSE) {
  # potential tick count needs to sorted otherwise,
  # automatic selection of
  gap_count <- tick_count - 1
  gaps <- findGapSize(r = r, sort(tick_count))
  lb <- (r[1] %/% gaps) * gaps

  ub <- lb + (gap_count * gaps)

  # nudge the generated range around a bit to ensure the series are more or less "centered"
  # i.e. there are no empty ticks
  lb_too_low <- r[1] > lb + gaps & (!preserve_sign | (sign(ub) == sign(ub + gaps / 2) & sign(lb) == sign(lb + gaps / 2)))
  lb[lb_too_low] <- lb[lb_too_low] + gaps[lb_too_low] / 2
  ub[lb_too_low] <- ub[lb_too_low] + gaps[lb_too_low] / 2

  ub_too_high <- r[2] < ub - gaps & (!preserve_sign | (sign(ub) == sign(ub - gaps / 2) & sign(lb) == sign(lb - gaps / 2)))
  lb[ub_too_high] <- lb[ub_too_high] - gaps[ub_too_high] / 2
  ub[ub_too_high] <- ub[ub_too_high] - gaps[ub_too_high] / 2

  seqs <- list()
  for (i in seq_along(gaps)) {
    seqs[[i]] <- seq(lb[i], ub[i], gaps[i])
  }

  # First take any best fitting range
  w <- which.max((lb - r[1]) + (r[2] - ub))
  out <- seqs[[w]]

  # Try to select a reasonably pretty gap size
  preferred_gap_sizes <- sort(preferred_gap_sizes, decreasing = TRUE)
  for (gs in preferred_gap_sizes) {
    by_gs <- which(gaps %% gs == 0)

    # If one or more ranges with the desired gap size exist
    # return the one with the least number of ticks
    if (any(by_gs)) {
      out <- seqs[[min(by_gs)]]
      break
    }
  }

  if (round_ticks) {
    out <- floor(out)
  }

  out
}

alpha2Hex <- function(alpha) {
  if (is.character(alpha)) {
    return(alpha)
  }

  if (floor(alpha) == alpha) {
    alpha <- as.hexmode(alpha)
  } else {
    alpha <- as.hexmode(floor(256 * alpha))
  }
}

#' @importFrom grDevices colors col2rgb rgb
namedColor2Hex <- function(color, alpha = NULL) {
  if (is.numeric(alpha)) {
    alpha <- alpha2Hex(alpha)
  }

  known_colors <- color %in% colors()

  color[known_colors] <- rgb(t(col2rgb(color[known_colors])), maxColorValue = 255)

  no_alpha <- nchar(color) < 9

  color[no_alpha] <- paste0(color[no_alpha], alpha)

  color
}
