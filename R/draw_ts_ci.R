#' Restrict the bounds of a ci level to the periods that both of them cover
#'
#' @param bounds list of xts lb and ub
#' @noRd
align_ci_bounds <- function(bounds) {
  if (is.null(bounds$lb) || is.null(bounds$ub)) {
    return(bounds)
  }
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
draw_tsggplot_ci <- function(p, ci, theme, use_date_scale = FALSE, side = "left", x = NULL, x_range = NULL) {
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

        yy_low <- as.numeric(ci_level$lb)
        yy_high <- as.numeric(ci_level$ub)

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
        values = setNames(ci_colors, group_ids)
      )

    p
  }
}
