# Plot a visual predictive check (VPC) for continuous data

`plot_vpc_cont()` generates a VPC plot, binned by nominal time or by
time interval (`bin_breaks`), and returns a `ggplot2` object. Thin
wrapper that delegates to
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
for computation and an internal builder for plot construction.

## Usage

``` r
plot_vpc_cont(
  data,
  time_var = "TIME",
  ntime_var = "NTIME",
  pred_var = "PRED",
  sim_dv_var = "SIMDV",
  obs_dv_var = "OBSDV",
  strat_var = NULL,
  pcvpc = FALSE,
  loq = NULL,
  rep_var = "SIM",
  min_bin_count = 0,
  show_rep = TRUE,
  lower_bound = 0,
  mode = c("auto", "rank", "drop"),
  shown = NULL,
  style = NULL,
  time_unit = "hours",
  bin_style = c("line", "rect"),
  pi = c(0.05, 0.95),
  ci = 0.9,
  bin_breaks = NULL,
  irep_name
)
```

## Arguments

- data:

  Simulated replicate data (e.g., from
  [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)),
  or a `vpc_stats` object from
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md).

- time_var:

  Column containing the actual time variable in `data`. Accepts bare
  names or strings. Default is `TIME`.

- ntime_var:

  Column containing the nominal time variable in `data`. Accepts bare
  names or strings. Default is `NTIME`.

- pred_var:

  Column containing population predictions in `data`. Accepts bare names
  or strings. Default is `PRED`.

- sim_dv_var:

  Column containing simulated DV in `data`. Accepts bare names or
  strings. Default is `SIMDV`.

- obs_dv_var:

  Column containing observed DV in `data`. Accepts bare names or
  strings. Default is `OBSDV`.

- strat_var:

  One or two stratification variables, as bare names or strings
  (`c(FOOD, DOSE)`). One variable wraps the panels. Two give a grid with
  the first as rows and the second as columns when every combination has
  data; otherwise (a nested design, such as food tested at one dose
  only) the panels wrap over the observed combinations. Strata are
  ordered as in
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md).
  The style's `facet_scales` applies to every layout; `facet_nrow` and
  `facet_ncol` to the wraps.

- pcvpc:

  logical for prediction correction. Default is `FALSE`. Not available
  when `PRED` differs by replicate (simulations with parameter
  uncertainty, see the `params` argument of
  [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)).
  Assumes the observed values, simulated values, and `PRED` are on their
  natural scale; back-transform a log-transformed dependent variable
  first (see
  [`var_predcorr()`](https://ryancrass.github.io/pmxhelpr/reference/var_predcorr.md)).

- loq:

  Numeric LLOQ, or `NULL` (default) to use a per-row `LLOQ` column when
  `data` has one. Observations with `MDV == 1`, missing, or below the
  LOQ are treated as BLQ; they are not dropped, even with no LOQ
  source. + Standard VPC (`pcvpc = FALSE`): BLQ observations rank below
  all quantifiable values in the observed quantiles; simulated values
  are not censored. + pcVPC (`pcvpc = TRUE`): observed and simulated BLQ
  values are set to missing before prediction correction, so both are
  censored alike.

  The LLOQ line (`loq_line` role) is drawn once per panel, at that
  panel's highest LLOQ when there are several, on standard VPCs only,
  since the LLOQ has no meaning on the prediction-corrected scale; hide
  it with `shown = plot_vpc_shown(loq_line = FALSE)`. The observed
  points show `MDV == 0` rows only.

- rep_var:

  Name of replicate variable in `data`. Accepts bare names or strings.
  Default is `SIM`.

- min_bin_count:

  Minimum number of quantifiable observations (`obs_n - obs_n_blq` in
  the summary statistics frame) per bin required for inclusion in binned
  plot layers. BLQ-encoded records (`obs_n_blq`) do not count toward
  this threshold. This argument drops small bins from summary statistic
  plotting but retains the underlying observations as data points.

- show_rep:

  Display number of replicates as a plot caption. Default is `TRUE`. A
  `caption` set in the style is drawn instead, whatever this value.

- lower_bound:

  Lower bound for prediction correction formula.

- mode:

  One of `"auto"` (default), `"rank"`, or `"drop"`. Controls how
  BLQ-encoded values are carried through quantile aggregation. In
  `"rank"` mode, BLQ rows ranks low at
  [`stats::quantile`](https://rdrr.io/r/stats/quantile.html);
  fully-censored quantiles return `-Inf` and are masked to `NA` before
  plotting. In `"drop"` mode, BLQ rows are excluded from quantile
  computation. `"auto"` resolves to `"rank"` for std VPC and `"drop"`
  for pcVPC, matching the package's historical behavior.

- shown:

  Layer visibility settings created by
  [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md).
  Defaults can be viewed by running
  [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md)
  with no arguments.

- style:

  A
  [`ggstylekit::style_spec()`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html)
  controlling plot aesthetics. Defaults to
  [`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md);
  view the defaults by running
  [`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md)
  with no arguments. Customize by passing `style = style_vpc(...)`. Pass
  the same style to
  [`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md)
  so the legend matches.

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

- bin_style:

  How the simulated intervals are drawn: `"line"` (default) as shaded
  ribbons through the bin positions (`BIN_MID`); `"rect"` as shaded
  rectangles spanning each bin (`BIN_LOW` to `BIN_HI`). The observed and
  simulated lines are drawn through the bin positions either way; with
  `"rect"`, each line also gets a point at every bin position, in the
  line's color. `"rect"` needs interval bins: compute the stats with
  `bin_breaks`.

- pi:

  Numeric vector of length 2 specifying prediction interval quantiles.
  Default is `c(0.05, 0.95)`.

- ci:

  Numeric scalar in `(0, 1)` for simulation interval (e.g., `0.90` for
  90% CI). Default is `0.90`.

- bin_breaks:

  Time-interval bins: a numeric vector of breaks, a function that
  returns breaks, or `NULL` (default) to bin by nominal time
  (`ntime_var`). With interval bins, the actual time (`time_var`) is cut
  into intervals `[a, b)` (the last one closed), and each bin is plotted
  at the median time of its records (`BIN_MID`), within each stratum.

  - A numeric vector applies to every stratum. Records outside it are
    dropped with a warning.

  - A function, such as
    [`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
    [`bins_quantile()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
    or
    [`bins_equal()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
    takes the observation times of one replicate and returns breaks.
    With `strat_var`, it runs on each stratum's times, so the bins can
    differ by stratum. Its outer breaks are widened to the data's time
    range, so no record is dropped.

  For data without nominal time, pass `ntime_var = time_var`.

- irep_name:

  **\[deprecated\]** Use `rep_var`.

## Value

A `pmx_vpc_plot` object (a `ggplot2` subclass). To access the underlying
VPC summary statistics data.frame directly, use
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md).
Adding
[`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
or
[`facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html)
to the result directly will warn, as stratification must be specified
via `strat_var` at call time.

## See also

Other vpc:
[`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md),
[`is_pmx_vpc_plot()`](https://ryancrass.github.io/pmxhelpr/reference/is_pmx_vpc_plot.md),
[`is_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_vpc_stats.md),
[`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md),
[`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md),
[`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md),
[`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md),
[`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md)

## Examples

``` r
model <- model_mread_load(model = "pkmodel")
#> Loading model from cache.
data_sad_pk <- dplyr::filter(data_sad, CMT %in% c(1,2))
# 20 replicates keeps the example fast; use >= 100 for a real VPC
simout <- df_mrgsim_replicate(data = data_sad_pk, model = model, replicates = 20,
dv_var = ODV,
carry_out = c("LLOQ", "WTBL", "FOOD"),
recover  = c("USUBJID", "PART"),
rep_var = SIM)

vpc_plot <- plot_vpc_cont(
data = simout,
pcvpc = TRUE,
loq = 1,
pi = c(0.05, 0.95),
ci = 0.90)
```
