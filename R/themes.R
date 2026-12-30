# Default series colors: base R's colorblind-safe Okabe-Ito palette,
# reordered (blue, vermillion, bluish green, orange, sky blue, reddish
# purple, black); its yellow and grey are left out as they read poorly on a
# white background.
palette_series <- grDevices::palette.colors(palette = "Okabe-Ito")[c(6, 7, 4, 2, 3, 8, 1)]
# Neutral greys for axes, grids, highlight windows and the sum line.
palette_grey <- c(
  dark = "#333333",
  medium = "#C5C5C5",
  light = "#E2E2E2"
)

#' Initiate Default Theme
#'
#' The \code{\link{tsggplot}} methods provide a theme argument which is used to
#' pass on a plethora of useful defaults. These defaults are essentially
#' stored in a list. Sometimes the user may want to tweak some of these
#' defaults while keeping most of them. Hence the init_tsggplot_theme function
#' creates a fresh list object containing default values for a lot of
#' different layout parameters etc. By replacing single elements of the list
#' and passing the entire list to the plot function, single aspects can be
#' tweaked while keeping most defaults. Init defaultTheme does not need any
#' parameters.
#'
#' @details
#' Themes are lists that combine 'ggplot2' theme elements with
#' 'tsggplot'-specific layout parameters. The default series colors are the
#' colorblind-safe Okabe-Ito palette. The per-line parameters
#' (\code{line_colors, linewidth, linetype, show_points, point_symbol}) are
#' recycled if more time series than elements on the corresponding theme
#' vectors are supplied. e.g. if four time series are plotted but only two
#' line_colors are supplied, the first and third series have the first color,
#' while the second and fourth series have the second color. The list contains
#' the following elements:
#' @param axis.line.x Appearance of bottom x-axis line, defined using
#' [ggplot2::element_line()]. Use to control line color, width, etc.
#' Set to [ggplot2::element_blank()] to hide the x-axis.
#' @param axis.line.y Appearance of left y-axis line, defined using
#' [ggplot2::element_line()]. Use to control line color, width, etc.
#' Overrides axis.line.y.left and axis.line.y.right if set other than
#' [ggplot2::element_line()].
#' Set to [ggplot2::element_blank()] to hide the y-axis.
#' @param axis.line.y.left Appearance of left y-axis line, defined using
#' [ggplot2::element_line()]. Use to control line color, width, etc.
#' @param axis.line.y.right Appearance of right y-axis line, defined using
#' [ggplot2::element_line()]. Use to control line color, width, etc.
#' @param axis.minor.ticks.length Length of minor axis ticks, set relative to
#' `axis.ticks.length` using [ggplot2::rel()].
#' @param axis.minor.ticks.x.bottom Appearance of bottom x-axis minor ticks,
#' defined using [ggplot2::element_line()]. Use to style or enable minor
#' ticks.
#' @param axis.text An `element_text` object applied to all axis text
#' elements (x and y), unless overridden. Set to `element_blank()` to
#' remove all axis text.
#' @param axis.text.x An `element_text` object specifying styling for
#' x-axis text labels (e.g., `hjust`, `size`, `angle`).
#' @param axis.text.x.pos A string indicating the position of x-axis labels
#' relative to the tick marks. Use `"mid"` (the default) to center labels
#' between tick marks, or `"start"` to place them at the tick marks.
#' @param axis.text.y.left An `element_text` object specifying styling
#' for left y-axis text labels.
#' @param axis.text.y.right An `element_text` object specifying styling
#' for right y-axis text labels.
#' @param axis.ticks.length Length of major axis ticks. Set using
#' [ggplot2::unit()], e.g., `unit(10, "pt")`.
#' @param axis.ticks.x.bottom Appearance of bottom x-axis major ticks, defined
#' using [ggplot2::element_line()]. Use to control line color, width, etc.
#' @param axis.ticks.y Appearance of y-axis ticks, defined using
#' [ggplot2::element_line()]. Use to control line color, width, etc.
#' @param panel.grid.major.x ggplot2 element_blank for major x-axis grid lines.
#' @param panel.grid.major.y ggplot2 element_line for major y-axis grid lines.
#' @param panel.grid.minor ggplot2 element_blank for minor grid lines.
#' @param plot.title ggplot2 element_text for bold plot titles of size 20.
#' @param axis_x_tick_dt numeric The distance between ticks on the x axis in
#' years. The first tick will always be at the start of the plotted time
#' series. If neq 1 then quarterly ticks will not be shown. Defaults to 1.
#' @param axis_x_label_dt numeric The distance between labels on the x axis in
#' years. Defaults to 1.
#' @param axis_x_pad numeric how far past the last data point (and before the
#' first, symmetrically) the x-axis extends, in years. Defaults to NULL,
#' which adds no margin when fill_year_with_nas fills the year (the axis already
#' ends with the filled-up year, as in tsplot) and otherwise scales the
#' margin to the series' own span -- proportionally small for short series
#' (so e.g. a few days of daily data isn't dwarfed by a fixed multi-month
#' margin), capped at one quarter once the series spans a quarter or more.
#' Set to a specific value (0 for none) to override.
#' @param axis_x_date_ticks character, only relevant for daily/weekly xts
#' series (which plot on a real Date x-axis). \code{"auto"} (the default)
#' lets ggplot2 pick sensible day/week/month/year tick spacing from the
#' series' own span -- necessary for short series, since the alternative is
#' always year-spaced regardless of span (broken for anything shorter than
#' a year, e.g. producing an \code{NA} tick). \code{"years"} keeps that
#' fixed year-based spacing (using axis_x_label_dt), matching the numeric
#' (ts/monthly/quarterly/annual) x-axis' own always-year-based convention.
#' @param band_fill_color character vector of hex colors for the bands if
#' left_as_band == TRUE.
#' @param bar_border_color character hex colors for the border around bars in
#' bar charts.
#' @param bar_border_linewidth numeric The line width of the borders of bars in
#' barplots. Defaults to 0.1.
#' @param bar_fill_color character vector of hex colors for the bars if
#' left_as_bar == TRUE
#' @param bar_gap numeric The padding between bars of grouped bar charts
#' (\code{group_bar_chart = TRUE}), as a fraction of the space allotted to a
#' bar. Has no effect on stacked bar charts. Defaults to 0.1.
#' @param ci_alpha Numeric 0-255, numeric 0-1 or hex 00-FF, transparency of
#' the confidence interval bands
#' @param ci_bar_color character color of the whiskers that show the
#' confidence intervals of bars. Defaults to "#333333".
#' @param ci_bar_linewidth numeric line width of the whiskers. With several
#' confidence levels, the narrowest interval has this width and wider ones are
#' thinner. Defaults to 0.8.
#' @param ci_bar_width numeric width of the whiskers' caps, as a fraction of
#' the bar width. Defaults to 0.3.
#' @param ci_colors Named colors or hex values Colors of the confidence
#' interval bands. Defaults to \code{line_colors}.
#' @param ci_legend logical, should the confidence intervals be listed in the
#' legend? Defaults to TRUE. If FALSE, say elsewhere what they show, e.g. in the
#' caption.
#' @param ci_legend_label character A formatting template for how the ci bands
#' should be labeled. May contain the placeholders `%ci_value%`, which is
#' replaced with the ci label, and `%series%`, which is replaced with the
#' series name, each exactly once. Defaults to `"%ci_value%% ci for %series%"`.
#' @param fill_up_start logical should the start of the year also be filled?
#' Has no effect if fill_year_with_nas == FALSE. Default FALSE
#' @param fill_year_with_nas logical should year be filled up with missing in
#' order to plot the entire year on the axis. Defaults to "auto", which does so
#' unless there are hourly series, as a few days would hardly be visible.
#' @param grids_x_count integer vector preferred x grid counts c(5,6,8,10).
#' @param grids_x_count_strict logical should we strictly stick to preferred x
#' grid count? Defaults to FALSE.
#' @param highlight_window logical should a particular time span be
#' highlighted by different background color. Defaults to FALSE.
#' @param highlight_window_alpha numeric opacity of the highlight window
#' between 0 (transparent) and 1 (opaque), defaults to 0.55.
#' @param highlight_window_color character hex color code of highlight
#' background, defaults to "#E2E2E2".
#' @param highlight_window_end for a \code{ts}/monthly/quarterly/annual xts
#' series, an integer \code{c(year, period)} vector (or list of them, paired
#' with \code{highlight_window_start}), interpreted using
#' \code{highlight_window_freq}. For a daily/weekly/hourly xts series (which
#' plot on a Date/datetime x-axis instead), a \code{Date}/\code{POSIXct}
#' value (or anything \code{as.Date()}/\code{as.POSIXct()} accepts, e.g. a
#' \code{"YYYY-MM-DD"} string) instead -- \code{highlight_window_freq} is
#' not used in this case. Defaults to NA, which highlights up to the end of
#' the plotted range.
#' @param highlight_window_freq integer frequency of the highlight window
#' definition, defaults to 4. Only used for \code{ts}/monthly/quarterly/
#' annual series -- see \code{highlight_window_start}/
#' \code{highlight_window_end}.
#' @param highlight_window_start same format as \code{highlight_window_end}
#' (see there), for the start of the window instead. Defaults to NA, which
#' highlights starting 2 years before the end of the plotted range.
#' @param legend_all_left logical When a \code{tsr} (right-axis) series is
#' plotted, should all legend entries be merged into a single legend instead
#' of two separately grouped ones (one for the left-axis series, one for the
#' right-axis series) below the plot? Defaults to FALSE. Ignored when there
#' is no \code{tsr}. Note this only
#' affects static (print/save) output; \code{tsggplotly()} always renders a
#' single merged legend regardless of this setting.
#' @param line_colors character vector of hex colors for lines, recycled if
#' there are more series than colors. Defaults to the seven Okabe-Ito colors.
#' @param line_to_middle logical should line points be placed in the middle
#' of their period (e.g. mid-quarter) rather than at its start? Defaults to
#' TRUE.
#' @param linetype integer vector line type, defaults to 1.
#' @param linewidth numeric vector line width, defaults to
#' c(1, 1.25, 0.75, 1.5, 1, 1.5).
#' @param NA_continue_line boolean If true, NA values in time series are
#' ignored and a continuous line is drawn. Multiple values to turn this
#' behavior on/off for individual series are supported. Default FALSE
#' @param point_symbol integer or character The symbol to use for marking data
#' points. Multiple values can be supplied to set the symbol for each
#' individual series See \code{pch} in \code{?par}. Default 1:18
#' @param preferred_y_gap_sizes numeric vector of preferred distances between
#' y-axis ticks, scaled to the order of magnitude of the data. Defaults to
#' c(25, 20, 15, 10, 5, 2.5, 1, 0.5).
#' @param quarterly_ticks logical, should quarterly ticks be shown. Defaults
#' to TRUE.
#' @param range_must_not_cross_zero logical automatic range finders are forced
#' to do not find ranges below zero. Defaults to TRUE.
#' @param show_points boolean Whether to draw the symbol specified by
#' point_symbol at the data points. Multiple values can be supplied to
#' enable/disable showing points for each individual series Default FALSE
#' @param sum_as_line logical should the sum of stacked time series be
#' displayed as a line on top of stacked bar charts. Defaults to FALSE,
#' @param sum_legend character Label for the sum line, defaults to "sum". Set
#' to NULL to not label the line at all.
#' @param sum_line_color character hex color of sum_as_line, defaults to
#' "#333333".
#' @param sum_line_linetype integer line type of sum_as_line, defaults to 1.
#' @param sum_line_linewidth numeric line width of sum_as_line, defaults to 3.
#' @param x_tick_text_color character color of the text below the x tick labels
#' (\code{x_tick_text} in \code{\link{tsggplot}}), where it doesn't set one
#' itself. Defaults to "#333333".
#' @param x_tick_text_fontface character font face of that text, "bold" (the
#' default), "plain", "italic" or "bold.italic".
#' @param x_tick_text_margin numeric gap between the x tick labels and that text
#' in points. Larger values move the text down, negative ones up. Defaults to 4.
#' @param x_tick_text_size numeric font size of that text in points, defaults
#' to 11.
#' @param yearly_ticks logical, should yearly ticks be shown. Defaults to TRUE.
#' @param y_range_min_size numeric minimum size of the right y-axis range.
#' If the range of the right-axis series is smaller, it is widened
#' symmetrically to this size. Defaults to NULL (no minimum).
#' @param y_tick_digits number of decimals of the y tick labels, one for both
#' axes or two for the left and right one, e.g. \code{c(left = 1, right = 0)}.
#' Use \code{NA} for the default on one axis. Only labels are rounded, ticks stay
#' at their exact positions. Defaults to NULL, which only shortens labels with
#' more than 6 significant digits, to as many decimals as needed to tell them
#' apart.
#' @param y_tick_format function that turns the y ticks into labels, e.g.
#' \code{function(x) paste0(round(x / 1000, 1), "k")}, or a list of functions if
#' the axes differ, e.g. \code{list(right = function(x) paste0(x, "\%"))}. It is
#' called with the exact ticks of an axis, so round them if needed, and has to
#' return a label for each. \code{y_tick_digits} has no effect on that axis.
#' Defaults to NULL.
#' @param y_tick_force_integers logical Should y ticks be forced (rounded
#' down) to whole numbers? Default FALSE
#' @param y_tick_margin numeric, minimal percentage of horizontal grid that
#' needs to be clean, i.e., without lines or bars. Defaults to 0.15 (15
#' percent).
#' @param ... additional ggplot2 theme arguments
#'
#' @inheritParams ggplot2::theme
#'
#' @return A list of class \code{tsggplot_theme} holding all theme
#' parameters, to be passed to the \code{theme} argument of
#' \code{\link{tsggplot}}.
#'
#' @examples
#' # create a list
#' tt <- init_tsggplot_theme()
#' # adjust a single element
#' tt$highlight_window <- TRUE
#' tt$highlight_window_start <- c(1955, 1)
#' tt$highlight_window_end <- c(1957, 12)
#' # pass the list to tsggplot
#' tsggplot(AirPassengers, theme = tt)
#'
#' @importFrom ggplot2 element_blank element_line element_text rel unit
#'
#' @seealso \href{https://ggplot2.tidyverse.org/reference/theme.html}{ggplot2 theme vignette}
#'
#' @author Merlin Scherer
#' @export
init_tsggplot_theme <- function(
  axis.line.x = element_line(
    color = palette_grey[["medium"]],
    linewidth = 0.5
  ),
  axis.line.y = element_line(),
  axis.line.y.left = element_line(
    color = palette_grey[["medium"]],
    linewidth = 0.5
  ),
  axis.line.y.right = element_line(
    color = palette_grey[["medium"]],
    linewidth = 0.5
  ),
  axis.minor.ticks.length = rel(0.3),
  axis.minor.ticks.x.bottom = aes(),
  axis.text = element_text(),
  axis.text.x = element_text(size = 13),
  axis.text.x.pos = "mid",
  axis.text.y.left = element_text(size = 13),
  axis.text.y.right = element_text(size = 13),
  axis.ticks.length = unit(10, "pt"),
  axis.ticks.x.bottom = element_line(),
  axis.ticks.y = element_blank(),
  text = element_text(family = "sans"),
  linetype = 1,
  linewidth = c(1, 1.25, 0.75, 1.5, 1, 1.5),
  legend.justification = "center",
  legend.position = "bottom",
  legend.title = element_text(size = 13),
  panel.background = element_blank(),
  panel.grid.major.x = element_blank(),
  panel.grid.major.y = element_line(
    color = palette_grey[["light"]],
    linewidth = 0.5
  ),
  panel.grid.minor = element_blank(),
  plot.title = element_text(
    size = 20,
    face = "bold"
  ),
  plot.subtitle = element_text(size = 13),
  plot.caption = element_text(),
  plot.tag = element_text(size = 13),
  sum_as_line = FALSE,
  sum_legend = "sum",
  sum_line_color = palette_grey[["dark"]],
  sum_line_linetype = 1,
  sum_line_linewidth = 3,
  axis_x_label_dt = 1,
  axis_x_tick_dt = 1,
  axis_x_pad = NULL,
  axis_x_date_ticks = "auto",
  band_fill_color = palette_series,
  bar_border_color = "#000000",
  bar_border_linewidth = 0.1,
  bar_fill_color = palette_series,
  bar_gap = 0.1,
  ci_alpha = "44",
  ci_bar_color = palette_grey[["dark"]],
  ci_bar_linewidth = 0.8,
  ci_bar_width = 0.3,
  ci_colors = line_colors,
  ci_legend = TRUE,
  ci_legend_label = "%ci_value%% ci for %series%",
  fill_up_start = FALSE,
  fill_year_with_nas = "auto",
  grids_x_count = c(5, 6, 8, 10),
  grids_x_count_strict = FALSE,
  highlight_window = FALSE,
  highlight_window_alpha = 0.55,
  highlight_window_color = palette_grey[["light"]],
  highlight_window_end = NA,
  highlight_window_freq = 4,
  highlight_window_start = NA,
  legend_all_left = FALSE,
  line_colors = palette_series,
  line_to_middle = TRUE,
  NA_continue_line = FALSE,
  point_symbol = 1:18,
  preferred_y_gap_sizes = c(25, 20, 15, 10, 5, 2.5, 1, 0.5),
  quarterly_ticks = TRUE,
  range_must_not_cross_zero = TRUE,
  show_points = FALSE,
  x_tick_text_color = palette_grey[["dark"]],
  x_tick_text_fontface = "bold",
  x_tick_text_margin = 4,
  x_tick_text_size = 11,
  y_range_min_size = NULL,
  y_tick_digits = NULL,
  y_tick_format = NULL,
  y_tick_force_integers = FALSE,
  y_tick_margin = 0.15,
  yearly_ticks = TRUE,
  ...
) {
  args <- as.list(environment())[setdiff(names(formals()), "...")]
  dots <- list(...)
  theme <- c(args, dots)
  structure(theme, class = "tsggplot_theme")
}
