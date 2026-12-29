#' Find the middle of periods on the x-axis
#'
#' @param period character, in the format of period_labels()
#' @param dominant_freq as in getGlobalXInfo_tsggplot(), tells the x-axis' unit
#' @param tz time zone of a datetime axis
#' @return numeric x positions: decimal years, or days or seconds since 1970 on
#'   a date or datetime axis. NA for what isn't a period.
#' @noRd
period_middle <- function(period, dominant_freq, tz = "") {
  # start and length of the period in days, or parts of a year
  parse_one <- function(p) {
    year <- suppressWarnings(as.numeric(substr(p, 1, 4)))
    if (grepl("^\\d{4}$", p)) {
      list(start = 0, end = 1, year = year, unit = 1)
    } else if (grepl("^\\d{4}[ -]?[Qq][1-4]$", p)) {
      k <- as.numeric(substr(p, nchar(p), nchar(p)))
      list(start = k - 1, end = k, year = year, unit = 4)
    } else if (grepl("^\\d{4}-(0[1-9]|1[0-2])$", p)) {
      k <- as.numeric(substr(p, 6, 7))
      list(start = k - 1, end = k, year = year, unit = 12)
    } else if (grepl("^\\d{4}-\\d{2}-\\d{2}( ([01]\\d|2[0-3]):[0-5]\\d)?$", p)) {
      day <- as.Date(substr(p, 1, 10), format = "%Y-%m-%d")
      if (is.na(day)) {
        return(NULL)
      }
      # noon of a day, or the middle of an hour
      hours <- if (nchar(p) > 10) {
        as.numeric(substr(p, 12, 13)) + as.numeric(substr(p, 15, 16)) / 60 + 0.5
      } else {
        12
      }
      list(day = day, hours = hours, year = year)
    }
  }
  first_of <- function(year, month) {
    as.Date(sprintf("%04d-%02d-01", as.integer(year + month %/% 12), as.integer(month %% 12 + 1)))
  }

  vapply(period, function(p) {
    x <- parse_one(p)
    if (is.null(x)) {
      return(NA_real_)
    }
    on_dates <- dominant_freq %in% c("daily", "weekly", "hourly")
    if (is.null(x$day) && !on_dates) {
      return(x$year + (x$start + x$end) / 2 / x$unit)
    }
    days <- if (is.null(x$day)) {
      months <- 12 / x$unit
      mean(as.numeric(c(first_of(x$year, x$start * months), first_of(x$year, x$end * months))))
    } else {
      as.numeric(x$day) + x$hours / 24
    }
    if (dominant_freq == "hourly") {
      # the same clock time in the axis' time zone
      clock <- format(as.POSIXct(days * 86400, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d %H:%M:%S")
      as.numeric(as.POSIXct(clock, tz = tz))
    } else if (on_dates) {
      days
    } else {
      jan_1 <- as.numeric(first_of(x$year, c(0, 12)))
      x$year + (days - jan_1[1]) / diff(jan_1)
    }
  }, numeric(1), USE.NAMES = FALSE)
}

#' Check and complete tsggplot()'s x_tick_text
#'
#' @param x_tick_text as passed to tsggplot()
#' @param global_x as from getGlobalXInfo_tsggplot()
#' @param colour default colour
#' @return data.frame with columns x (as passed), label, colour and position,
#'   ordered by position, without what is outside of the axis
#' @noRd
prepare_x_tick_text <- function(x_tick_text, global_x, colour) {
  if (is.data.frame(x_tick_text)) {
    if (!all(c("x", "label") %in% names(x_tick_text))) {
      stop("`x_tick_text` must have the columns `x` and `label`, and optionally `colour`.", call. = FALSE)
    }
    x <- x_tick_text[["x"]]
    label <- x_tick_text[["label"]]
    colours <- x_tick_text[["colour"]] %||% x_tick_text[["color"]] %||% rep(NA, length(x))
  } else {
    if (!is.atomic(x_tick_text) || is.null(names(x_tick_text))) {
      stop(
        "`x_tick_text` must be a vector named by period, e.g. c(\"2024\" = \"1.2%\"), ",
        "or a data frame with the columns `x` and `label`.",
        call. = FALSE
      )
    }
    x <- names(x_tick_text)
    label <- unname(x_tick_text)
    colours <- rep(NA, length(x))
  }

  tz <- attr(global_x$x_range, "tzone")[1] %||% ""
  x <- if (inherits(x, "POSIXt")) {
    # hourly periods are read in the axis' time zone below
    if (global_x$dominant_freq == "hourly") {
      format(x, "%Y-%m-%d %H:%M", tz = tz)
    } else {
      format(x, "%Y-%m-%d %H:%M")
    }
  } else if (inherits(x, "yearmon")) {
    format(x, "%Y-%m")
  } else {
    trimws(as.character(x))
  }
  colours <- as.character(colours)
  colours[is.na(colours)] <- colour
  is_colour <- vapply(colours, function(k) {
    !inherits(try(grDevices::col2rgb(k), silent = TRUE), "try-error")
  }, logical(1))
  if (!all(is_colour)) {
    stop("Invalid colour in `x_tick_text`: ", paste(unique(colours[!is_colour]), collapse = ", "), ".", call. = FALSE)
  }

  position <- period_middle(x, global_x$dominant_freq, tz = tz)
  if (anyNA(position)) {
    stop(
      "`x_tick_text` has periods that can't be read: ",
      paste0("\"", x[is.na(position)], "\"", collapse = ", "),
      ". Use e.g. \"2024\", \"2024 Q2\", \"2024-04\" or \"2024-04-15\".",
      call. = FALSE
    )
  }

  out <- data.frame(x = x, label = as.character(label), colour = colours, position = position)
  out <- out[!is.na(out$label) & nzchar(out$label), ]
  range <- as.numeric(global_x$x_range)
  on_axis <- out$position >= range[1] & out$position <= range[2]
  if (!all(on_axis)) {
    warning(
      "`x_tick_text` is not drawn for periods outside of the x-axis: ",
      paste(out$x[!on_axis], collapse = ", "), ".",
      call. = FALSE
    )
  }
  out <- out[on_axis, ]
  out <- out[order(out$position), ]
  out$middle <- out$position
  rownames(out) <- NULL
  out
}

#' Put the text of years below their labels
#'
#' With a tick only every few years, a label is centred between two ticks and
#' not below its year. There is no place for the years in between.
#'
#' @param text data.frame from prepare_x_tick_text()
#' @param year_labels data.frame with the x, year and label of the year labels,
#'   or NULL if they aren't centred below the years
#' @return text, with the position of the year labels
#' @noRd
align_with_years <- function(text, year_labels) {
  is_year <- grepl("^\\d{4}$", text$x)
  if (is.null(year_labels) || nrow(year_labels) < 2 || diff(year_labels$year[1:2]) <= 1) {
    return(text)
  }
  row <- match(as.numeric(ifelse(is_year, text$x, NA)), year_labels$year)
  text$position[!is.na(row)] <- year_labels$x[row[!is.na(row)]]
  no_tick <- is_year & is.na(row)
  if (any(no_tick)) {
    warning(
      "`x_tick_text` is not drawn for years without a tick on the x-axis: ",
      paste(text$x[no_tick], collapse = ", "), ".",
      call. = FALSE
    )
  }
  text <- text[!no_tick, ]
  text[order(text$position), ]
}

#' Which labels to keep so that none overlaps an earlier one
#'
#' @param position,width numeric, centres and widths in the same unit
#' @param pad numeric, minimum gap
#' @return logical vector
#' @noRd
keep_apart <- function(position, width, pad) {
  keep <- logical(length(position))
  last_right <- -Inf
  for (i in seq_along(position)) {
    if (position[i] - width[i] / 2 >= last_right + pad) {
      keep[i] <- TRUE
      last_right <- position[i] + width[i] / 2
    }
  }
  keep
}

#' Which year labels ggplot2 shows if there isn't room for all of them
#'
#' The first and last one go first, then those in the middle, like in
#' ggplot2::guide_axis(check.overlap = TRUE).
#'
#' @param position numeric, positions of the labels
#' @param width,height numeric, size of the unrotated labels in the same unit.
#'   Blank labels have a width of 0 and hide no others.
#' @param angle rotation in degrees
#' @param hjust justification along the text
#' @return logical vector
#' @noRd
shown_axis_labels <- function(position, width, height = 1, angle = 0, hjust = 0.5) {
  height <- rep_len(height, length(position))
  # distance along the text and across it
  along <- position * cos(angle / 180 * pi)
  across <- position * sin(angle / 180 * pi)
  left <- along - hjust * width
  right <- left + width
  between <- function(from, to) {
    if (to - from < 2) {
      return(NULL)
    }
    mid <- from - 1 + (to - from + 2) %/% 2
    c(mid, between(from, mid), between(mid, to))
  }
  n <- length(position)
  shown <- logical(n)
  for (i in unique(c(if (n > 0) c(1, n), between(1, n)))) {
    others <- shown & width > 0
    shown[i] <- width[i] == 0 || !any(
      left[others] < right[i] & right[others] > left[i] &
        abs(across[others] - across[i]) < (height[others] + height[i]) / 2
    )
  }
  shown
}

#' Size of text in points on the current graphics device
#'
#' @param label character vector
#' @param gp grid::gpar()
#' @return list with the labels' width and height, without descenders
#' @noRd
text_size <- function(label, gp) {
  grobs <- lapply(seq_along(label), function(i) grid::textGrob(label[i], gp = gp))
  list(
    width = vapply(grobs, function(g) {
      grid::convertWidth(grid::grobWidth(g), "pt", valueOnly = TRUE)
    }, numeric(1)),
    height = vapply(grobs, function(g) {
      grid::convertHeight(grid::grobHeight(g), "pt", valueOnly = TRUE)
    }, numeric(1))
  )
}

#' Evaluate code that needs a graphics device, without opening a visible one
#'
#' @param code evaluated lazily, when the device is open
#' @noRd
on_null_device <- function(code) {
  cur_dev <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    if (cur_dev > 1) grDevices::dev.set(cur_dev)
  })
  force(code)
}

#' Estimate the size of text before it is drawn
#'
#' @inheritParams text_size
#' @return list with the labels' width and height in points, the latter with
#'   descenders
#' @noRd
measure_text <- function(label, gp) {
  # this device only knows a few fonts, and warns about others
  gp$fontfamily <- NULL
  on_null_device({
    size <- text_size(label, gp)
    descent <- grid::grobDescent(grid::textGrob("gjpqyQ", gp = gp))
    size$height <- size$height + grid::convertHeight(descent, "pt", valueOnly = TRUE)
    size
  })
}

# Text below the panel. It turns clipping off for itself only, since the
# panel has to clip e.g. whiskers with an open end.
#' @importFrom ggplot2 ggproto ggproto_parent Geom aes calc_element
GeomXTickText <- ggproto("GeomXTickText", Geom,
  required_aes = c("x", "label"),
  default_aes = aes(text_colour = "black"),
  # The final theme is only known here, as more can be added to the plot
  use_defaults = function(self, data, params = list(), modifiers = aes(), default_aes = NULL,
                          theme = NULL, ...) {
    data <- ggproto_parent(Geom, self)$use_defaults(
      data, params, modifiers,
      default_aes = default_aes, theme = theme, ...
    )
    if (!is.null(theme)) {
      data$tick_theme <- rep(list(list(
        text = calc_element("axis.text.x.bottom", theme),
        length = calc_element("axis.ticks.length.x.bottom", theme)
      )), nrow(data))
    }
    data
  },
  draw_panel = function(data, panel_params, coord, gap = 0, gp = grid::gpar(), has_labels = TRUE) {
    x <- coord$transform(data[c("x", "label")], panel_params)$x
    breaks <- panel_params$x$get_breaks()
    labels <- panel_params$x$get_labels(breaks)
    on_axis <- !is.na(breaks)
    # zooming in can leave periods outside of the panel
    in_panel <- x >= 0 & x <= 1
    grid::gTree(
      label = data$label[in_panel], colour = data$text_colour[in_panel], x = x[in_panel],
      gap = gap, text_gp = gp, has_labels = has_labels,
      tick_theme = data$tick_theme[[1]],
      ticks = list(x = panel_params$x$rescale(breaks)[on_axis], label = labels[on_axis]),
      vp = grid::viewport(clip = "off"),
      cl = "tsggplot_x_tick_text"
    )
  }
)

#' Draw the text below the ticks, when the size and fonts of the plot are known
#'
#' @param x gTree from GeomXTickText
#' @importFrom grid makeContent
#' @importFrom ggplot2 element_grob
#' @export
#' @noRd
makeContent.tsggplot_x_tick_text <- function(x) {
  if (length(x$x) == 0) {
    return(x)
  }
  to_pt <- function(u) grid::convertHeight(u, "pt", valueOnly = TRUE)
  panel_width <- grid::convertWidth(grid::unit(1, "npc"), "pt", valueOnly = TRUE)
  offset <- max(0, to_pt(x$tick_theme$length)) + x$gap
  keep <- rep(TRUE, length(x$x))

  ticks <- x$ticks
  tick_text <- x$tick_theme$text
  if (x$has_labels && length(ticks$x) > 0 && !inherits(tick_text, "element_blank")) {
    # with the margins, the lower of which holds the text
    labels <- element_grob(tick_text, label = ticks$label, x = grid::unit(ticks$x, "npc"), margin_y = TRUE)
    offset <- offset + to_pt(grid::grobHeight(labels)) - to_pt(tick_text$margin[3])

    # Text of a year whose label is left out would seem to belong to the next one
    size <- text_size(ticks$label, grid::gpar(
      fontsize = tick_text$size, fontface = tick_text$face,
      fontfamily = tick_text$family, lineheight = tick_text$lineheight
    ))
    hidden <- !shown_axis_labels(
      ticks$x * panel_width, size$width, size$height,
      angle = tick_text$angle, hjust = tick_text$hjust
    )
    keep <- !vapply(x$x, function(v) any(abs(ticks$x[hidden] - v) < 1e-6), logical(1))
  }

  # move text that would be cut off at the edge of the figure inwards
  width <- text_size(x$label, x$text_gp)$width
  position <- x$x * panel_width
  panel_left <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)$x * 72.27
  figure_width <- grDevices::dev.size("in")[1] * 72.27
  position <- pmin(position, figure_width - panel_left - width / 2 - 1)
  position <- pmax(position, width / 2 + 1 - panel_left)

  keep[keep] <- keep_apart(position[keep], width[keep], pad = 3)
  if (!any(keep)) {
    return(x)
  }
  gp <- x$text_gp
  gp$col <- x$colour[keep]
  grid::setChildren(x, grid::gList(grid::textGrob(
    x$label[keep],
    x = grid::unit(position[keep], "pt"),
    y = grid::unit(-offset, "pt"),
    vjust = 1,
    gp = gp
  )))
}

#' Draw text below the x tick labels and make room for it
#'
#' @param p ggplot, otherwise finished
#' @param text data.frame from prepare_x_tick_text()
#' @param theme tsggplot theme
#' @param dominant_freq as in getGlobalXInfo_tsggplot()
#' @param ticks year labels, as in align_with_years()
#' @importFrom ggplot2 calc_element complete_theme layer theme element_text margin .data
#' @noRd
draw_x_tick_text <- function(p, text, theme, dominant_freq, ticks = NULL) {
  if (nrow(text) == 0) {
    return(p)
  }
  full_theme <- complete_theme(p$theme)
  axis_text <- calc_element("axis.text.x.bottom", full_theme)
  base_text <- calc_element("text", full_theme)
  has_labels <- !is.null(axis_text) && !inherits(axis_text, "element_blank")
  gap <- theme$x_tick_text_margin
  if (!is.numeric(gap) || length(gap) != 1 || !is.finite(gap)) {
    stop("The theme option `x_tick_text_margin` must be a single number, in points.", call. = FALSE)
  }

  gp <- grid::gpar(
    fontsize = theme$x_tick_text_size,
    fontface = theme$x_tick_text_fontface,
    fontfamily = base_text$family,
    lineheight = base_text$lineheight
  )
  text_height <- max(measure_text(text$label, gp)$height)

  if (has_labels) {
    margins <- on_null_device(grid::convertUnit(axis_text$margin, "pt", valueOnly = TRUE))
    room <- element_text(margin = margin(margins[1], margins[2], margins[3] + max(0, gap + text_height), margins[4]))
  } else {
    ticks <- NULL
    # Room below an axis only comes from its labels, so keep invisible ones
    room <- element_text(
      family = base_text$family, face = "plain", colour = "transparent", size = 0.1,
      hjust = 0.5, vjust = 1, angle = 0, lineheight = 1,
      margin = margin(t = 0, b = max(0, gap + text_height))
    )
  }

  data <- data.frame(label = text$label, colour = text$colour)
  data$x <- if (dominant_freq %in% c("daily", "weekly")) {
    as.Date(text$position, origin = "1970-01-01")
  } else if (dominant_freq == "hourly") {
    as.POSIXct(text$position, origin = "1970-01-01")
  } else {
    text$position
  }
  # for tsggplotly(), which can't convert the layer
  attr(data, "tsggplot_x_tick_text") <- list(
    text = text, size = theme$x_tick_text_size,
    fontface = theme$x_tick_text_fontface, gap = gap,
    has_labels = has_labels, ticks = ticks
  )

  p +
    layer(
      geom = GeomXTickText, stat = "identity", position = "identity",
      data = data,
      mapping = aes(x = .data$x, label = .data$label, text_colour = .data$colour),
      params = list(gap = gap, gp = gp, has_labels = has_labels),
      inherit.aes = FALSE, show.legend = FALSE
    ) +
    theme(axis.text.x.bottom = room)
}

#' How far the x tick labels of a plotly figure reach below the axis
#'
#' @param p plotly figure
#' @param dominant_freq as in getGlobalXInfo_tsggplot()
#' @param auto_ticks logical, does plotly draw its own ticks?
#' @return estimate in pixels
#' @noRd
plotly_tick_label_bottom <- function(p, dominant_freq, auto_ticks) {
  xaxis <- p$x$layout$xaxis
  tick_size <- xaxis$tickfont$size %||% 16
  # Plotly adds a second line, e.g. the year, to labels of days and hours
  labels <- if (auto_ticks) {
    if (dominant_freq %in% c("daily", "weekly", "hourly")) "Mar 31\n2024" else "Jul 2024"
  } else {
    gsub("<br\\s*/?>", "\n", as.character(xaxis$ticktext))
  }
  labels <- c(labels[nzchar(labels)], "2024")
  lines <- 1 + lengths(regmatches(labels, gregexpr("\n", labels)))
  px <- 96 / 72.27
  label_width <- measure_text(labels, grid::gpar(fontsize = tick_size / px))$width * px
  angle <- suppressWarnings(as.numeric(xaxis$tickangle %||% 0))
  if (is.na(angle)) angle <- 0
  angle <- angle / 180 * pi
  height <- max(abs(sin(angle)) * label_width + abs(cos(angle)) * 1.2 * tick_size * lines)
  # Plotly leaves more space above turned labels
  1 + 8 * abs(sin(angle)) + height + if (auto_ticks) 5 else 0
}

#' Keep the legend of a plotly figure clear of what is below the x-axis
#'
#' Plotly places a legend at a fraction of the panel's height, but the title of
#' the axis at a distance in pixels, so that they overlap in small figures. The
#' legend is placed for the assumed height here, and a script in the figure
#' keeps the distance at any other. It leaves a legend alone that was moved by
#' someone else.
#'
#' @param p plotly figure
#' @param bottom how far tick labels and text reach below the axis, in pixels
#' @param height assumed height of the figure in pixels
#' @noRd
place_plotly_legend <- function(p, bottom, height) {
  title <- p$x$layout$xaxis$title
  if (nzchar(title$text %||% "")) {
    if (is.null(title$standoff)) p$x$layout$xaxis$title$standoff <- 8
    lines <- 1 + lengths(regmatches(title$text, gregexpr("<br\\s*/?>|\n", title$text)))
    bottom <- bottom + 8 + 1.3 * (title$font$size %||% 14) * lines
  }
  distance <- bottom + 8

  is_below <- vapply(c("legend", "legend2"), function(l) {
    y <- p$x$layout[[l]]$y
    is.numeric(y) && y < 0
  }, logical(1))
  legends <- names(is_below)[is_below]
  if (length(legends) == 0) {
    return(p)
  }
  y <- min(p$x$layout[[legends[1]]]$y, -distance / max(100, height - 120))
  for (legend in legends) p$x$layout[[legend]]$y <- y

  htmlwidgets::onRender(p, "
    function(el, x, data) {
      var last = data.y, moves = 0, size = '';
      function place() {
        var full = el._fullLayout;
        if (!full || !full._size || !full.showlegend) return;
        // moving the legend changes the panel's height, so this takes a few
        // rounds for each size of the figure
        var now = full.width + 'x' + full.height;
        if (now !== size) { size = now; moves = 0; }
        if (moves >= 8) return;
        var y = -data.distance / full._size.h, update = {};
        data.legends.forEach(function(name) {
          var legend = el.layout[name];
          if (!legend || Math.abs(legend.y - last) > 1e-6) return;
          if (Math.abs(legend.y - y) * full._size.h > 1) update[name + '.y'] = y;
        });
        if (Object.keys(update).length === 0) return;
        last = y;
        moves += 1;
        Plotly.relayout(el, update);
      }
      el.on('plotly_afterplot', place);
      place();
    }", data = list(legends = as.list(legends), distance = distance, y = y))
}

#' Add the text below the x tick labels to a plotly figure
#'
#' @param p plotly figure
#' @param info attribute "tsggplot_x_tick_text" of the layer
#' @param x_range numeric range of the x-axis
#' @param dominant_freq as in getGlobalXInfo_tsggplot()
#' @param family CSS font family
#' @param width assumed width of the figure in pixels, to leave out overlapping
#'   text
#' @param label_bottom from plotly_tick_label_bottom()
#' @param auto_ticks logical, does plotly draw its own ticks?
#' @param to_plotly_color function to convert a colour
#' @return list with the figure (p), and how far the text reaches below the
#'   axis in pixels (bottom)
#' @noRd
add_plotly_x_tick_text <- function(p, info, x_range, dominant_freq, family, width, label_bottom,
                                   auto_ticks, to_plotly_color) {
  text <- info$text
  if (!auto_ticks && !is.null(info$ticks)) {
    # not below years whose label was left out, as in the static plot
    xaxis <- p$x$layout$xaxis
    shown <- as.numeric(xaxis$tickvals)[nzchar(xaxis$ticktext)]
    is_near <- function(v, x) any(abs(x - v) < 1e-6)
    hidden <- info$ticks$x[nzchar(info$ticks$label) & !vapply(info$ticks$x, is_near, logical(1), x = shown)]
    text <- text[!vapply(text$position, is_near, logical(1), x = hidden), ]
  }
  if (nrow(text) == 0) {
    return(list(p = p, bottom = label_bottom))
  }
  px <- 96 / 72.27
  size <- info$size * px
  if (auto_ticks) text$position <- text$middle

  # The panel is what the y-axes leave of the figure
  margins <- p$x$layout$margin
  beside <- function(axis, margin) {
    labels <- as.character(axis$ticktext %||% axis$tickvals)
    if (length(labels) == 0) {
      return(margin %||% 0)
    }
    font_size <- (axis$tickfont$size %||% 16) / px
    label_width <- max(measure_text(labels, grid::gpar(fontsize = font_size))$width) * px
    title <- axis$title
    if (is.list(title)) title <- title$text
    max(margin %||% 0, label_width + 5 + if (nzchar(title %||% "")) 25 else 0)
  }
  panel_width <- max(50, width - beside(p$x$layout$yaxis, margins$l) - beside(p$x$layout$yaxis2, margins$r))
  measured <- measure_text(text$label, grid::gpar(fontsize = info$size, fontface = info$fontface))
  position <- (text$position - x_range[1]) / diff(x_range) * panel_width
  keep <- keep_apart(position, measured$width * px, pad = 4)
  text <- text[keep, ]
  text_height <- max(measured$height[keep]) * px
  overhang <- max(0, (position + measured$width * px / 2)[keep] - panel_width)

  x <- text$position
  if (identical(p$x$layout$xaxis$type, "date")) {
    x <- if (dominant_freq %in% c("daily", "weekly")) {
      as.POSIXct(x * 86400, origin = "1970-01-01", tz = "UTC")
    } else {
      tsggplotly_numeric_x_to_date(x, dominant_freq)
    }
    x <- format(x, if (inherits(x, "POSIXct")) "%Y-%m-%d %H:%M:%S" else "%Y-%m-%d")
  }

  # as given, not to be read as HTML
  label <- gsub("&", "&amp;", text$label, fixed = TRUE)
  label <- gsub(">", "&gt;", gsub("<", "&lt;", label, fixed = TRUE), fixed = TRUE)
  label <- gsub("\n", "<br>", label, fixed = TRUE)
  if (grepl("bold", info$fontface)) label <- paste0("<b>", label, "</b>")
  if (grepl("italic", info$fontface)) label <- paste0("<i>", label, "</i>")

  gap <- info$gap * px
  offset <- gap + if (info$has_labels) label_bottom else if (auto_ticks) 5 else 0
  annotations <- lapply(seq_along(x), function(i) {
    list(
      text = label[i], showarrow = FALSE, borderpad = 0,
      x = x[i], xref = "x", xanchor = "center",
      y = 0, yref = "paper", yanchor = "top", yshift = -offset,
      font = list(family = family, size = size, color = to_plotly_color(text$colour[i]))
    )
  })
  p$x$layout$annotations <- c(p$x$layout$annotations, annotations)

  # make room
  room <- max(0, text_height + gap)
  p$x$layout$margin$b <- max((margins$b %||% 0) + room, offset + text_height + 4)
  p$x$layout$margin$r <- max(margins$r %||% 0, if (overhang > 0) overhang + 4)
  if (nzchar(p$x$layout$xaxis$title$text %||% "")) p$x$layout$xaxis$title$standoff <- room + 8
  list(p = p, bottom = offset + text_height)
}
