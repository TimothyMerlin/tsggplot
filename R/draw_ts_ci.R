#' Draw the ci of bar series as whiskers
#'
#' @param p ggplot, whose last layer holds the bars
#' @param ci list of ci levels by series, as passed to tsggplot()
#' @param x list of the bar series
#' @param theme,use_date_scale as in the other draw functions
#' @param y_range range of the left axis, at whose ends infinite bounds stop
#' @param slot NULL, or the place of each series from get_bar_slots()
#' @param as_datetime logical, are the bars on a POSIXct-based x-axis?
#' @param guide_args list of further arguments for the whiskers' legend
#' @importFrom ggplot2 aes geom_errorbar scale_linewidth_manual scale_x_datetime ggplot ggplot_build .data
#' @importFrom stats median
#' @noRd
draw_tsggplot_bar_ci <- function(p, ci, x, theme, y_range, slot = NULL, use_date_scale = FALSE,
                                 as_datetime = FALSE, guide_args = NULL) {
  # Where ggplot2 puts the bars, which depends on their width and dodging
  bar_plot <- ggplot() + p$layers[[length(p$layers)]]
  if (as_datetime) bar_plot <- bar_plot + scale_x_datetime()
  bars <- ggplot_build(bar_plot)$data[[1]]

  # Dates count days, but a datetime axis (and the bars on it) seconds
  get_time <- function(x) {
    time <- getNumericTimeIndex(x, use_date_scale = use_date_scale)
    if (as_datetime && inherits(time, "Date")) as.POSIXct(time) else time
  }

  whiskers <- do.call(rbind, lapply(names(ci), function(s) {
    i <- match(s, names(x))
    # stacked bars without a value have no position
    bar <- bars[bars$group == i & !is.na(bars$xmin), ]
    bar <- bar[order(bar$xmin), ]
    bar_time <- as.numeric(get_time(x[[i]]))
    if (length(bar_time) != nrow(bar)) bar_time <- bar_time[!is.na(as.numeric(x[[i]]))]
    offset <- (bar$xmin + bar$xmax) / 2 - bar_time
    bar_width <- median(bar$xmax - bar$xmin)
    if (nrow(bar) == 0) {
      # stacked series without any values: its whiskers go where its bars would
      # be, which are as wide as the others and start at the period
      bar_width <- median(bars$xmax - bars$xmin, na.rm = TRUE)
      bar_time <- as.numeric(get_time(x[[i]]))
      center <- if (is.null(slot) || max(slot) == 1) {
        bar_width / 2
      } else {
        (slot[i] - 0.5) * bar_width / (1 - theme$bar_gap)
      }
      offset <- rep(center, length(bar_time))
    }

    level_names <- names(ci[[s]])
    if (is.null(level_names)) level_names <- rep("", length(ci[[s]]))
    # levels are told apart by name below, so it can't be empty or repeated
    level_ids <- make.unique(ifelse(level_names == "", "unnamed", level_names))

    do.call(rbind, lapply(seq_along(ci[[s]]), function(level_i) {
      bounds <- ci[[s]][[level_i]]
      xx <- get_time(bounds$lb)
      nearest <- vapply(as.numeric(xx), function(t) which.min(abs(bar_time - t)), integer(1))
      has_bar <- abs(bar_time[nearest] - as.numeric(xx)) < bar_width / 10
      d <- data.frame(
        x = xx + ifelse(has_bar, offset[nearest], median(offset)),
        lb = finite_bound(bounds$lb, y_range),
        ub = finite_bound(bounds$ub, y_range),
        width = theme$ci_bar_width * bar_width,
        level = level_ids[level_i],
        level_name = level_names[level_i],
        series = s
      )
      d[!is.na(d$lb) & !is.na(d$ub), ]
    }))
  }))
  if (is.null(whiskers) || nrow(whiskers) == 0) {
    return(p)
  }

  # Widest level first and thinnest, so that the narrower ones stay visible
  levels <- order_ci_levels(whiskers)
  linewidths <- theme$ci_bar_linewidth * seq_along(levels) / length(levels)

  # Whiskers of all series look the same, so they share a legend entry, which
  # only has to name the series if there are others without that level
  labels <- vapply(levels, function(level) {
    d <- whiskers[whiskers$level == level, ]
    s <- unique(d$series)
    label <- theme$ci_legend_label
    if (length(x) > 1 && length(s) == length(x)) {
      label <- sub(" for %series%", "", label, fixed = TRUE)
    }
    label <- gsub("%series%", paste(s, collapse = ", "), label, fixed = TRUE)
    gsub("%ci_value%", d$level_name[1], label, fixed = TRUE)
  }, character(1))

  for (level in levels) {
    d <- whiskers[whiskers$level == level, ]
    # lets tsggplotly() find the layer
    attr(d, "tsggplot_ci") <- "whisker"
    p <- p + geom_errorbar(
      data = d,
      aes(
        x = .data$x,
        ymin = .data$lb,
        ymax = .data$ub,
        linewidth = .data$level
      ),
      width = d$width[1],
      colour = theme$ci_bar_color,
      key_glyph = "vpath"
    )
  }

  p + scale_linewidth_manual(
    # narrowest level first in the legend, as in the bands' usual order
    breaks = rev(levels),
    labels = unname(rev(labels)),
    values = setNames(linewidths, levels),
    guide = if (isFALSE(theme$ci_legend)) {
      "none"
    } else {
      do.call(guide_legend, c(list(title = NULL), guide_args))
    }
  )
}

#' Do other series have bars in the periods of a ci?
#'
#' @param levels list of a series' ci levels
#' @param others list of the other bar series
#' @return logical
#' @noRd
has_other_bars <- function(levels, others) {
  ci_time <- unlist(lapply(levels, function(bounds) {
    has_ci <- !is.na(as.numeric(bounds$lb)) & !is.na(as.numeric(bounds$ub))
    getNumericTimeIndex(bounds$lb)[has_ci]
  }))
  bar_time <- unlist(lapply(others, function(x) {
    value <- as.numeric(x)
    getNumericTimeIndex(x)[!is.na(value) & value != 0]
  }))
  # The time of a period depends on the class of its index: April 1 isn't
  # exactly a quarter into the year. So they match if less than half a period
  # apart, or a minute if there is only a single period.
  gaps <- unlist(lapply(c(others, lapply(levels, `[[`, "lb")), function(x) {
    diff(getNumericTimeIndex(x))
  }))
  tolerance <- if (length(gaps) > 0) min(gaps) / 2 else 1e-6
  any(vapply(ci_time, function(t) any(abs(bar_time - t) < tolerance), logical(1)))
}

#' Replace infinite bounds, which can't be drawn everywhere
#'
#' They end just outside of the panel, which clips them, so that the end
#' doesn't look like a bound.
#'
#' @param y bounds
#' @param y_range range of the left axis
#' @return numeric vector
#' @noRd
finite_bound <- function(y, y_range) {
  y <- as.numeric(y)
  limits <- range(y_range) + c(-0.05, 0.05) * diff(range(y_range))
  ifelse(is.infinite(y), limits[(y > 0) + 1], y)
}

#' Order the levels of whiskers from the widest to the narrowest
#'
#' Levels are compared within the series that have both: their average width
#' over all series would depend on how wide those series' intervals are.
#'
#' @param whiskers data.frame with columns lb, ub, level and series
#' @return character vector of levels
#' @noRd
order_ci_levels <- function(whiskers) {
  size <- tapply(whiskers$ub - whiskers$lb, whiskers[c("series", "level")], mean)
  left <- colnames(size)
  ordered <- character()
  while (length(left) > 0) {
    has_wider <- vapply(left, function(level) {
      any(colMeans(size[, left, drop = FALSE] - size[, level], na.rm = TRUE) > 0, na.rm = TRUE)
    }, logical(1))
    widest <- if (all(has_wider)) left else left[!has_wider]
    widest <- widest[which.max(colMeans(size[, widest, drop = FALSE], na.rm = TRUE))]
    ordered <- c(ordered, widest)
    left <- setdiff(left, widest)
  }
  ordered
}

#' Check that all levels of a ci have a lower and an upper bound
#'
#' @param ci as passed to tsggplot()
#' @noRd
check_ci_bounds <- function(ci) {
  for (i in seq_along(ci)) {
    for (j in seq_along(ci[[i]])) {
      missing <- setdiff(c("lb", "ub"), names(ci[[i]][[j]]))
      if (length(missing) > 0) {
        label <- function(x, k) {
          name <- names(x)[k]
          if (is.null(name) || is.na(name) || !nzchar(name)) k else paste0("\"", name, "\"")
        }
        stop(
          "Level ", label(ci[[i]], j), " of the `ci` for series ", label(ci, i), " has no ",
          paste0("`", missing, "`", collapse = " and no "),
          ". Each level must be a list with the bounds `lb` and `ub`.",
          call. = FALSE
        )
      }
    }
  }
}

#' Restrict the bounds of a ci level to the periods that both of them cover
#'
#' @param bounds list of xts lb and ub
#' @noRd
align_ci_bounds <- function(bounds) {
  lb_time <- as.numeric(xts::.index(bounds$lb))
  ub_time <- as.numeric(xts::.index(bounds$ub))
  if (!identical(lb_time, ub_time)) {
    if (!any(lb_time %in% ub_time)) {
      stop("`lb` and `ub` of a confidence interval have no periods in common.", call. = FALSE)
    }
    bounds$lb <- bounds$lb[lb_time %in% ub_time]
    bounds$ub <- bounds$ub[ub_time %in% lb_time]
  }
  bounds
}

#' Draw the ci of lines as bands
#'
#' @param p ggplot
#' @param ci list of ci levels by series, as passed to tsggplot()
#' @param theme,use_date_scale as in the other draw functions
#' @param side "left" or "right", the axis of the series
#' @param x list of the series the ci belong to
#' @param x_range limits of the x-axis
#' @importFrom ggplot2 aes geom_polygon scale_fill_manual .data
#' @noRd
draw_tsggplot_ci <- function(p, ci, theme, use_date_scale = FALSE, side = "left", x = NULL, x_range = NULL,
                             y_range = NULL) {
  if (!is.null(ci)) {
    ci_names <- lapply(names(ci), function(x) {
      y <- gsub("%series%", x, theme$ci_legend_label)
      if (grepl("%ci_value%", y)) {
        parts <- strsplit(y, "%ci_value%")[[1]]
        # in case %ci_value% is at the very end (see ?split)
        if (length(parts) == 1) {
          parts <- c(parts, "")
        }
        y <- paste0(parts[1], names(ci[[x]]), parts[2])
      } else {
        y <- rep(y, length(ci[[x]]))
      }
      y
    })

    ci_colors <- namedColor2Hex(theme$ci_colors, theme$ci_alpha)
    # the theme may have fewer colours than there are levels
    ci_colors <- rep_len(ci_colors, max(length(ci_colors), sum(lengths(ci))))

    group_ids <- character()

    for (ci_series_i in seq_along(ci)) {
      ci_series <- ci[[ci_series_i]]

      for (ci_level_i in seq_along(ci_series)) {
        ci_level <- ci_series[[ci_level_i]]
        xx <- getNumericTimeIndex(ci_level$lb, use_date_scale = use_date_scale)
        # from the series if possible, bounds may only cover a single period
        spacing_of <- x[[names(ci)[ci_series_i]]]
        if (NROW(spacing_of) < 2) spacing_of <- ci_level$lb
        half_period <- getLineToMiddleShift(spacing_of, use_date_scale = use_date_scale)
        if (theme$line_to_middle) xx <- xx + half_period

        yy_low <- finite_bound(ci_level$lb, y_range)
        yy_high <- finite_bound(ci_level$ub, y_range)

        group_id <- interaction(ci_series_i, ci_level_i, drop = TRUE)
        group_ids <- c(group_ids, as.character(group_id))

        # One outline per run of non-missing bounds, so that the band isn't
        # drawn across periods that have none
        has_ci <- !is.na(yy_low) & !is.na(yy_high)
        if (!any(has_ci)) next
        run <- cumsum(c(TRUE, diff(has_ci) != 0))
        ci_df <- do.call(rbind, lapply(unname(split(which(has_ci), run[has_ci])), function(i) {
          x_run <- xx[i]
          if (length(i) == 1) {
            # a single point has no width, so cover the period around it
            x_run <- c(x_run - half_period, x_run + half_period)
            if (inherits(x_range, class(x_run)[1])) {
              x_run <- pmin(pmax(x_run, x_range[1]), x_range[2])
            }
            i <- c(i, i)
          }
          data.frame(
            x = c(x_run, rev(x_run)),
            y = c(yy_low[i], rev(yy_high[i])),
            group = group_id,
            run = run[i[1]]
          )
        }))
        # lets tsggplot() and tsggplotly() find the band's layer
        attr(ci_df, "tsggplot_ci") <- side

        p <- p +
          geom_polygon(
            data = ci_df,
            aes(
              x = .data$x,
              y = .data$y,
              group = .data$run,
              fill = .data$group
            ),
            # only in the band's own legend: TRUE would also draw its (dark,
            # unmapped) key over those of the bars and lines
            show.legend = NA
          )
      }
    }

    group_labels <- unlist(ci_names)

    p <- p +
      scale_fill_manual(
        breaks = group_ids,
        labels = group_labels,
        values = setNames(ci_colors, group_ids),
        guide = if (isFALSE(theme$ci_legend)) "none" else "legend"
      )

    p
  }
}
