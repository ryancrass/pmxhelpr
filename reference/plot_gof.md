# Plot population overlay goodness-of-fit (GOF) plots

Creates a population overlay plot showing central tendency lines for
observed (DV), population predicted (PRED), and individual predicted
(IPRED) values. Colors and aesthetics for each variable are controlled
through the `style` argument via
[`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md).
Use the `shown` argument to selectively hide variables.

## Usage

``` r
plot_gof(
  data,
  dv_var = "DV",
  pred_var = "PRED",
  ipred_var = "IPRED",
  time_var = "TIME",
  ntime_var = "NTIME",
  shown = NULL,
  id_var = NULL,
  dose_var = "DOSE",
  loq = NULL,
  loq_method = 0,
  show_loq_value = TRUE,
  blq_mode = c("obs", "all"),
  cent = c("mean", "mean_sdl", "mean_sdl_upper", "median", "median_iqr", "none"),
  dosenorm = FALSE,
  ref = NULL,
  log_y = NULL,
  time_unit = "hours",
  show_caption = TRUE,
  style = NULL
)
```

## Arguments

- data:

  Input dataset.

- dv_var:

  Column containing the dependent variable (DV). Accepts bare names or
  strings. Default is `DV`.

- pred_var:

  Column containing population predictions (PRED). Accepts bare names or
  strings. Default is `PRED`.

- ipred_var:

  Column containing individual predictions (IPRED). Accepts bare names
  or strings. Default is `IPRED`.

- time_var:

  Column containing the actual time variable. Accepts bare names or
  strings. Default is `TIME`.

- ntime_var:

  Column containing the nominal time variable. Accepts bare names or
  strings. Default is `NTIME`.

- shown:

  Layer visibility settings created by
  [`plot_gof_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof_shown.md).
  Defaults can be viewed by running
  [`plot_gof_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof_shown.md)
  with no arguments.

- id_var:

  Column to group observations for spaghetti lines. Accepts bare names
  or strings. Default is `NULL` (no spaghetti lines).

- dose_var:

  Column to use in dose-normalization when `dosenorm = TRUE`. Accepts
  bare names or strings. Default is `DOSE`.

- loq:

  Numeric value of the lower limit of quantification (LLOQ), or `NULL`
  to impute each row at its own `LLOQ` column value (the LLOQ line is
  drawn at the highest). Has no effect with `loq_method = 0` (the
  default), which emits a message. BLQ imputation behavior on the DV /
  prediction layers is controlled by `blq_mode` and `loq_method`.
  Default is `NULL`.

- loq_method:

  Method for handling BLQ data. See
  [`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md)
  for option details. Default is `0` (no imputation).

- show_loq_value:

  Logical. If `TRUE` (default), the LLOQ line's legend entry is titled
  `"LLOQ"` and keyed by its value. If `FALSE`, the title is dropped and
  the entry is labeled `"LLOQ"` without the value. Applies only when the
  LLOQ line is drawn (`loq_method` of `1` or `2`, `dosenorm = FALSE`).

- blq_mode:

  One of `"obs"` (default) or `"all"`. Controls which layers receive BLQ
  imputation: `"obs"` imputes the observed `DV` layer only, leaving
  `PRED` / `IPRED` untouched (mirrors
  [`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md));
  `"all"` applies the same 1/2 LLOQ imputation to `PRED` / `IPRED`, so
  observed and predicted lines are summarized on the same imputed basis.
  Has no effect when `loq_method = 0`.

- cent:

  Character string specifying the central tendency measure. See
  [`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md)
  for option details. Default is `"mean"`.

- dosenorm:

  Logical indicating if observed data points should be dose normalized.
  Default is `FALSE`. Requires variable specified in `dose_var` to be
  present in `data`.

- ref:

  Numeric y-intercept for a horizontal reference line, or `NULL` for no
  reference line.

- log_y:

  Logical indicator for log10 transformation of the y-axis, or `NULL`
  (default) to use the style's `logy` field (`FALSE` when unset). A
  value passed here overrides the style's `logy`. Also controls whether
  the caption reports arithmetic or geometric mean when
  `show_caption = TRUE`.

- time_unit:

  Time unit of the x-axis, which places the axis breaks on natural steps
  of that unit (see
  [`breaks_time()`](https://ryancrass.github.io/pmxhelpr/reference/breaks_time.md)):
  `"hours"` (default), `"days"`, `"weeks"`, or `"months"`. A style that
  sets `xbreaks` or `logx` takes precedence. For a log x-axis added
  later with
  [`restyle_plot()`](https://rdrr.io/pkg/ggstylekit/man/restyle_plot.html),
  also pass `xbreaks = NULL` to drop the time-unit breaks:
  `restyle_plot(p, logx = TRUE, xbreaks = NULL)`.

- show_caption:

  Logical indicating if a caption should be shown describing the data
  plotted. A `caption` set in the style is drawn instead, whatever this
  value.

- style:

  A
  [`ggstylekit::style_spec()`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html)
  controlling plot aesthetics. Defaults to
  [`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md);
  view the defaults by running
  [`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md)
  with no arguments. Customize by passing `style = style_gof(...)`. The
  DV/PRED/IPRED (and OBS) overlays are colored by the `colors` map keyed
  by those labels. The error bar cap width is the style's
  `errorbar_width` field; when unset it defaults to 2.5% of the maximum
  nominal time (`ntime_var`).

## Value

A `ggplot2` plot object

## See also

Other goodness-of-fit:
[`plot_gof_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof_shown.md),
[`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md)

## Examples

``` r
plot_gof(data_sad_pkfit, dv_var = ODV, dosenorm = TRUE)
#> Warning: Removed 183 rows containing non-finite outside the scale range
#> (`stat_summary()`).
#> Warning: Removed 183 rows containing non-finite outside the scale range
#> (`stat_summary()`).
#> Warning: Removed 183 rows containing missing values or values outside the scale range
#> (`geom_point()`).

```
