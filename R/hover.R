#' Label the periods of a time series
#'
#' @param x object of class ts or xts
#' @return character vector, e.g. "2023", "2023 Q2", "2023-04" or "2023-04-15"
#' @noRd
period_labels <- function(x) {
  if (!xts::is.xts(x)) x <- xts::as.xts(x)
  idx <- zoo::index(x)

  scale <- if (inherits(idx, "yearqtr")) {
    "quarterly"
  } else if (inherits(idx, "yearmon")) {
    "monthly"
  } else if (length(idx) < 2) {
    if (inherits(idx, "POSIXt")) "hourly" else "daily"
  } else {
    xts::periodicity(x)$scale
  }

  as_time <- function(format) {
    if (inherits(idx, "POSIXt")) {
      base::format(idx, format, tz = attr(idx, "tzone")[1] %||% "")
    } else {
      base::format(idx, format)
    }
  }
  formats <- list(
    yearly = function() as_time("%Y"),
    quarterly = function() format(zoo::as.yearqtr(indexAsDate(idx)), "%Y Q%q"),
    monthly = function() as_time("%Y-%m"),
    daily = function() as_time("%Y-%m-%d"),
    hourly = function() as_time("%Y-%m-%d %H:%M"),
    seconds = function() as_time("%Y-%m-%d %H:%M:%S")
  )
  if (scale == "weekly") scale <- "daily"
  if (scale == "minute") scale <- "hourly"

  # periodicity() goes by the typical spacing, so e.g. half-yearly data counts
  # as yearly. Go on to finer formats until the periods can be told apart.
  for (format_period in formats[match(scale, names(formats)):length(formats)]) {
    labels <- format_period()
    if (!anyDuplicated(labels)) break
  }
  labels
}

#' Describe a drawn series, for the hover text of tsggplotly()
#'
#' Attached to the data of the series' layer as attribute "tsggplot_hover", a
#' list with one entry per series. The trace that plotly makes of a layer only
#' knows where a point is drawn, which isn't its period or (for right-axis
#' series and stacked areas) its value.
#'
#' @param name name of the series
#' @param type "bar", "line", "area" or "points". The latter are those on a
#'   series' line, which has the hover text already.
#' @param x,y where the observations are drawn. For bars, x is their left edge,
#'   for areas, y is their top edge.
#' @param period,value what to show for them
#' @param side "left" or "right", the series' axis
#' @noRd
hover_entry <- function(name, type, x, y, period, value, side = "left") {
  list(
    name = name, type = type, x = as.numeric(x), y = as.numeric(y),
    period = period, value = as.numeric(value), side = side,
    is_date = inherits(x, "Date")
  )
}

#' Fill in the hover template
#'
#' @param format template with the placeholders of tsggplotly()'s hover_format
#' @param series name of the series, may be empty
#' @param period,value vectors, one element per point
#' @param digits number of decimals
#' @noRd
hover_text <- function(format, series, period, value, digits) {
  # + 0 turns -0 into 0
  number <- formatC(round(value, digits) + 0, format = "f", digits = digits)
  if (!nzchar(series)) format <- sub("%series%(<br>)?", "", format)

  placeholders <- gregexpr("%(series|period|value)%", format)
  parts <- as.list(regmatches(format, placeholders, invert = NA)[[1]])
  is_placeholder <- seq_along(parts) %% 2 == 0
  parts[is_placeholder] <- lapply(parts[is_placeholder], switch,
    "%series%" = series,
    "%period%" = period,
    "%value%" = number
  )
  text <- do.call(paste0, parts)
  text <- rep_len(text, length(value))
  text[is.na(value)] <- ""
  text
}

#' Check tsggplotly()'s hover_digits
#'
#' @return numeric vector with elements left and right
#' @noRd
check_hover_digits <- function(digits) {
  valid <- is.numeric(digits) && all(is.finite(digits)) && all(digits >= 0) &&
    all(digits == round(digits))
  if (valid && length(digits) == 1 && is.null(names(digits))) {
    return(c(left = digits, right = digits))
  }
  if (!valid || length(digits) != 2 || !setequal(names(digits), c("left", "right"))) {
    stop(
      "`hover_digits` must be a whole number of decimals, or one for each axis, ",
      "e.g. c(left = 1, right = 0).",
      call. = FALSE
    )
  }
  digits
}

#' ggplotly() names the traces of a grouped geom "(series,1)"
#' @noRd
clean_trace_name <- function(name) {
  # Remove leading/trailing parentheses
  name <- gsub("^\\(|\\)$", "", name)

  # Remove trailing ", 1" or ",\\s*\\d+"
  sub(",\\s*\\d+$", "", name)
}

#' Set the hover text of plotly traces
#'
#' @param traces list of plotly traces
#' @param entries list of hover_entry()s
#' @param format,digits see tsggplotly(), digits as from check_hover_digits()
#' @param as_datetime logical, is the x-axis POSIXct-based?
#' @return traces, those of the plot's series with the series' real name.
#'   Traces that aren't a series of the plot keep their hover, except for
#'   text, which only repeats its position. Areas are followed by an invisible
#'   line for their hover.
#' @noRd
set_hover_text <- function(traces, entries, format, digits, as_datetime = FALSE) {
  types <- vapply(entries, `[[`, character(1), "type")
  names <- vapply(entries, `[[`, character(1), "name")
  used <- logical(length(entries))
  area_lines <- vector("list", length(traces))

  # the observation of a series that each point of a trace belongs to
  find_observations <- function(x, entry) {
    start <- entry$x
    # Dates count days, but a datetime axis seconds
    if (as_datetime && entry$is_date) start <- start * 86400
    n <- length(start)
    if (entry$type == "bar") {
      k <- findInterval(x, start)
      k[k == 0] <- NA
      if (n > 1) k[!is.na(x) & x >= start[n] + max(diff(start))] <- NA
    } else {
      k <- findInterval(x, (start[-1] + start[-n]) / 2) + 1
      tolerance <- 1e-6 * max(1, start[n] - start[1])
      k[abs(x - start[k]) >= tolerance] <- NA
    }
    k
  }

  for (i in seq_along(traces)) {
    trace <- traces[[i]]
    mode <- trace$mode %||% ""
    if (grepl("text", mode)) {
      traces[[i]]$hoverinfo <- "skip"
      next
    }

    type <- if (identical(trace$type, "bar")) {
      "bar"
    } else if (identical(trace$fill, "toself")) {
      "area"
    } else if (grepl("lines", mode)) {
      "line"
    } else if (identical(mode, "markers")) {
      "points"
    } else {
      next
    }
    x <- as.numeric(trace$x)
    name <- trace$name %||% ""

    # Layers and thus traces are in the order of the entries. That tells apart
    # series of the same name (one per axis) and points without a name.
    k <- NULL
    for (j in which(!used & types == type & (names == name | names == clean_trace_name(name)))) {
      k <- find_observations(x, entries[[j]])
      if (!anyNA(k[!is.na(x)])) break
      k <- NULL
    }
    if (is.null(k)) next
    used[j] <- TRUE
    entry <- entries[[j]]

    if (type == "points") {
      traces[[i]]$hoverinfo <- "skip"
      next
    }
    if (nzchar(entry$name)) traces[[i]]$name <- entry$name
    text <- hover_text(format, entry$name, entry$period, entry$value, digits[[entry$side]])

    if (type == "area") {
      # The top edge of an area is the bottom edge of the next one, whose text
      # would be shown there. So only the top edges get one.
      traces[[i]]$hoverinfo <- "skip"
      traces[[i]]$text <- NULL
      point <- match(which(!is.na(entry$value)), k)
      line <- trace
      line$name <- line$fill <- line$fillcolor <- line$hoveron <- NULL
      line$x <- trace$x[point]
      line$y <- entry$y[k[point]]
      line$text <- text[k[point]]
      line$mode <- "lines"
      line$line <- list(color = trace$fillcolor)
      line$opacity <- 0
      line$hoverinfo <- "text"
      line$showlegend <- FALSE
      area_lines[[i]] <- line
    } else {
      traces[[i]]$text <- text[k]
      traces[[i]]$hoverinfo <- "text"
    }
  }

  # after all the areas, which would otherwise be drawn over them
  is_area_line <- !vapply(area_lines, is.null, logical(1))
  append(traces, area_lines[is_area_line], after = max(0, which(is_area_line)))
}
