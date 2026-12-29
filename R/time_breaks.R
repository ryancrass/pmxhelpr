#' Time-axis breaks on natural time steps
#'
#' @description
#' `breaks_time()` returns a breaks function for a continuous time axis that
#' places ticks on steps natural to the time unit, e.g., every 4, 12, or 24
#' hours, or every 7 or 28 days, instead of ggplot2's default multiples of 1,
#' 2, 2.5, or 5 (0, 50, 100, 150 hours).
#'
#' The time-axis plots ([plot_dvtime()], [plot_gof()], [plot_vpc_cont()],
#' [plot_vpc_cens()]) use it by default through their `time_unit` argument.
#' Pass it to a style's `xbreaks` (e.g., `style_dvtime(xbreaks =
#' breaks_time("days"))`, or `restyle_plot(p, xbreaks = breaks_time("days"))`)
#' or to [ggplot2::scale_x_continuous()] for other plots.
#'
#' @param unit Time unit of the axis: `"hours"` (default), `"days"`,
#'    `"weeks"`, or `"months"`. Short forms are accepted: `"h"`, `"hr"`,
#'    `"d"`, `"w"`, `"wk"`, `"m"`, and `"mo"`, among others.
#' @param n Maximum number of breaks. Default is 8.
#'
#' @details
#' The breaks use the smallest step for the unit that gives at most `n`
#' breaks within the axis limits:
#' * hours: 0.5, 1, 2, 4, 6, 8, 12, 24, 48, 72, 168 (1 week), 336, 672
#'   (4 weeks)
#' * days: 1, 2, 7, 14, 28, 56, 84, 168, 364
#' * weeks: 1, 2, 4, 8, 12, 26, 52
#' * months: 1, 2, 3, 6, 12, 24
#'
#' A span too long for the largest step uses a multiple of it. A span too
#' short to hold three breaks at the smallest step (e.g., 0 to 0.3 hours) uses
#' [pretty()] breaks instead. Breaks are multiples of the step, so negative
#' (pre-dose) times are handled.
#'
#' @return A function of the axis limits that returns a numeric vector of
#'    breaks, for the `breaks` argument of a continuous scale.
#' @export
#'
#' @examples
#' breaks_time()(c(0, 168))
#' breaks_time("days")(c(0, 28))
#' breaks_time("hours", n = 5)(c(-1, 24))
#'
#' ggplot2::ggplot(data_sad, ggplot2::aes(x = TIME, y = ODV)) +
#'   ggplot2::geom_point() +
#'   ggplot2::scale_x_continuous(breaks = breaks_time("hours"))
#'
#' plot_dvtime(dplyr::filter(data_sad, CMT == 2), dv_var = ODV,
#'             style = style_dvtime(xbreaks = breaks_time("days")))

breaks_time <- function(unit = "hours", n = 8) {
  unit <- normalize_time_unit(unit)
  check_positive_integer(n, "n")
  if (n < 2) pmx_abort("{.arg n} must be at least 2.", "bad_arg")
  steps <- .time_steps[[unit]]
  function(limits) time_breaks(limits, steps, n)
}


.time_steps <- list(
  hours  = c(0.5, 1, 2, 4, 6, 8, 12, 24, 48, 72, 168, 336, 672),
  days   = c(1, 2, 7, 14, 28, 56, 84, 168, 364),
  weeks  = c(1, 2, 4, 8, 12, 26, 52),
  months = c(1, 2, 3, 6, 12, 24)
)


## Breaks on multiples of the smallest step giving at most `n` breaks within
## `limits`; past the largest step, the smallest multiple of it that fits.
## A span holding fewer than three breaks at the smallest step falls back to
## pretty() breaks within the limits.
time_breaks <- function(limits, steps, n) {
  limits <- limits[is.finite(limits)]
  if (length(limits) == 0) return(numeric(0))
  lo <- min(limits)
  hi <- max(limits)
  if (lo == hi) return(lo)
  pretty_breaks <- function() {
    breaks <- pretty(c(lo, hi), n = min(n, 5))
    tol <- 1e-8 * (hi - lo)
    breaks[breaks >= lo - tol & breaks <= hi + tol]
  }
  n_breaks <- function(step) floor(hi / step) - ceiling(lo / step) + 1
  if (n_breaks(steps[1]) < 3) return(pretty_breaks())
  fits <- steps[n_breaks(steps) <= n]
  step <- if (length(fits) > 0) {
    fits[1]
  } else {
    largest <- steps[length(steps)]
    k <- ceiling((hi - lo) / ((n - 1) * largest))
    while (n_breaks(k * largest) > n) k <- k + 1
    k * largest
  }
  first <- ceiling(lo / step)
  last <- floor(hi / step)
  if (first > last) return(pretty_breaks())
  seq(first, last) * step
}


normalize_time_unit <- function(unit, arg = rlang::caller_arg(unit),
                                call = rlang::caller_env()) {
  aliases <- c(
    hours  = "hours",  hour  = "hours",  hrs = "hours", hr = "hours", h = "hours",
    days   = "days",   day   = "days",   d   = "days",
    weeks  = "weeks",  week  = "weeks",  wks = "weeks", wk = "weeks", w = "weeks",
    months = "months", month = "months", mos = "months", mo = "months", m = "months"
  )
  if (!is.character(unit) || length(unit) != 1L || is.na(aliases[unit])) {
    pmx_abort(c("{.arg {arg}} must be one of {.or {.val {c('hours', 'days', 'weeks', 'months')}}}.",
                "i" = "Short forms such as {.val h}, {.val d}, {.val wk}, and {.val mo} also work."),
              "bad_arg", call = call)
  }
  unname(aliases[unit])
}


## ggstylekit::style_plot() for a time-axis plot: the style's `xbreaks`
## defaults to the breaks_time() function for `time_unit`, unless the style
## sets `xbreaks` or `logx`. The function is stored in the plot's style, so
## the breaks follow each panel's range, `xlims`, any zoom, and later
## restyle_plot() calls. An x scale the user adds replaces it, with ggplot2's
## usual "Scale for x is already present" message. A later
## `restyle_plot(p, logx = TRUE)` keeps the time steps unless it also passes
## `xbreaks = NULL`.
style_plot_time <- function(plot, style, time_unit) {
  if (is.null(style$xbreaks) && !isTRUE(style$logx)) {
    style <- ggstylekit::set_style(style, xbreaks = breaks_time(time_unit))
  }
  ggstylekit::style_plot(plot, style)
}
