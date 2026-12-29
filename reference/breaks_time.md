# Time-axis breaks on natural time steps

`breaks_time()` returns a breaks function for a continuous time axis
that places ticks on steps natural to the time unit, e.g., every 4, 12,
or 24 hours, or every 7 or 28 days, instead of ggplot2's default
multiples of 1, 2, 2.5, or 5 (0, 50, 100, 150 hours).

The time-axis plots
([`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md),
[`plot_gof()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof.md),
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
[`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md))
use it by default through their `time_unit` argument. Pass it to a
style's `xbreaks` (e.g., `style_dvtime(xbreaks = breaks_time("days"))`,
or `restyle_plot(p, xbreaks = breaks_time("days"))`) or to
[`ggplot2::scale_x_continuous()`](https://ggplot2.tidyverse.org/reference/scale_continuous.html)
for other plots.

## Usage

``` r
breaks_time(unit = "hours", n = 8)
```

## Arguments

- unit:

  Time unit of the axis: `"hours"` (default), `"days"`, `"weeks"`, or
  `"months"`. Short forms are accepted: `"h"`, `"hr"`, `"d"`, `"w"`,
  `"wk"`, `"m"`, and `"mo"`, among others.

- n:

  Maximum number of breaks. Default is 8.

## Value

A function of the axis limits that returns a numeric vector of breaks,
for the `breaks` argument of a continuous scale.

## Details

The breaks use the smallest step for the unit that gives at most `n`
breaks within the axis limits:

- hours: 0.5, 1, 2, 4, 6, 8, 12, 24, 48, 72, 168 (1 week), 336, 672 (4
  weeks)

- days: 1, 2, 7, 14, 28, 56, 84, 168, 364

- weeks: 1, 2, 4, 8, 12, 26, 52

- months: 1, 2, 3, 6, 12, 24

A span too long for the largest step uses a multiple of it. A span too
short to hold three breaks at the smallest step (e.g., 0 to 0.3 hours)
uses [`pretty()`](https://rdrr.io/r/base/pretty.html) breaks instead.
Breaks are multiples of the step, so negative (pre-dose) times are
handled.

## Examples

``` r
breaks_time()(c(0, 168))
#> [1]   0  24  48  72  96 120 144 168
breaks_time("days")(c(0, 28))
#> [1]  0  7 14 21 28
breaks_time("hours", n = 5)(c(-1, 24))
#> [1]  0  6 12 18 24

ggplot2::ggplot(data_sad, ggplot2::aes(x = TIME, y = ODV)) +
  ggplot2::geom_point() +
  ggplot2::scale_x_continuous(breaks = breaks_time("hours"))
#> Warning: Removed 219 rows containing missing values or values outside the scale range
#> (`geom_point()`).


plot_dvtime(dplyr::filter(data_sad, CMT == 2), dv_var = ODV,
            style = style_dvtime(xbreaks = breaks_time("days")))
#> Warning: Removed 183 rows containing non-finite outside the scale range
#> (`stat_summary()`).
#> Warning: Removed 183 rows containing non-finite outside the scale range
#> (`stat_summary()`).
#> Warning: Removed 183 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```
