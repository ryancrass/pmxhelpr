# Build a VPC ggplot from a `vpc_stats` object

Constructs a ggplot2 VPC plot from a
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
result (or any object satisfying the `vpc_stats` contract). Applies the
`min_bin_count` filter, draws the simulated and observed quantile
layers, overlays the observation scatter, draws the LOQ reference line,
applies stratification facets, and adds the replicates caption and panel
theme. The `type` argument selects the continuous (concentration
quantile) or censored (BLQ proportion) layer set; the `pcvpc` argument
selects the standard or prediction-corrected column set within the
continuous type.

Most users will reach this function indirectly via
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
or
[`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md).
Call `plot_build_vpc()` directly when working from a
manually-constructed or cached `vpc_stats` object — for example,
plotting a precomputed result from disk or a custom pipeline that
produces compatible columns.

Stratification and binning are read from the container: facets come from
`stats$config$strat_var` and the x-axis from the `BIN_MID` column. To
stratify, pass `strat_var` to
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md).

## Usage

``` r
plot_build_vpc(
  stats,
  type = c("cont", "cens"),
  min_bin_count = 0,
  show_rep = TRUE,
  shown = NULL,
  style = NULL,
  pcvpc = FALSE,
  loq = NULL,
  time_unit = "hours",
  bin_style = c("line", "rect")
)
```

## Arguments

- stats:

  A `vpc_stats` object (typically the output of
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)).
  Must contain `stats` and `obs` data.frames with the columns documented
  in
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md).
  Validated by
  [`validate_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/validate_vpc_stats.md)
  at entry.

- type:

  One of `"cont"` (default) or `"cens"`. `"cont"` plots the continuous
  concentration VPC (quantile ribbons and obs scatter). `"cens"` plots
  the BLQ-proportion VPC (proportion CI ribbon plus observed per-bin
  proportion line/points); requires `sim_prop_blq_*` columns in
  `stats$stats` (i.e.,
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
  was called with a LOQ source). `type = "cens"` is incompatible with
  `pcvpc = TRUE`.

- min_bin_count:

  Minimum number of observations per bin required for inclusion in
  binned plot layers. For `type = "cont"`, the threshold is applied to
  *quantifiable* obs only (`obs_n - obs_n_blq`); BLQ-encoded records do
  not count toward it. For `type = "cens"`, the threshold is applied to
  total obs (`obs_n`) — BLQ-heavy bins are the most informative on a
  cens VPC and are retained.

- show_rep:

  Logical. Display replicate count as a plot caption. A `caption` set in
  the style is drawn instead, whatever this value.

- shown:

  Layer visibility settings created by
  [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md).
  For `type = "cens"`, only the `obs_point`, `obs_median_line`,
  `sim_median_line`, and `sim_median_ci` keys are read. Defaults follow
  [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md):
  observed proportion line/points and simulated CI ribbon are shown; the
  simulated median line is off by default (pass
  `plot_vpc_shown(sim_median_line = TRUE)` to enable it).

- style:

  A
  [`ggstylekit::style_spec()`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html)
  controlling plot aesthetics. Defaults to
  [`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md);
  view the defaults by running
  [`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md)
  with no arguments. Customize by passing `style = style_vpc(...)`.
  Series names are the VPC roles. For `type = "cens"`, only the keys
  corresponding to the four cens layers above are read; other keys are
  ignored. The cens `obs_point` color is inherited from
  `obs_median_line` (so points match the obs line); the `obs_point`
  style key still controls shape/alpha/size.

- pcvpc:

  Logical. When `TRUE`, plot the prediction-corrected columns (`pc_*`
  for stats, `PC_OBSDV` for the obs scatter) and suppress the LOQ
  reference line. Default is `FALSE` (standard VPC). Only meaningful
  when `type = "cont"`. Not available when `PRED` differs by replicate
  (simulations with parameter uncertainty, see the `params` argument of
  [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)).

- loq:

  Numeric scalar or vector of LOQ values for the reference line, or
  `NULL` to suppress. One line is drawn per panel, at the highest LLOQ
  when there are several (the most censoring). When omitted (inherited
  from `stats$config$loq`), the container is stratified
  (`stats$config$strat_var`), and `stats$obs` carries a row-aligned
  `LOQ` column, each facet draws the highest LLOQ of its own strat-level
  rows. When `loq` is supplied explicitly, the value always wins and one
  global reference line is drawn at `max(loq)` (the per-facet
  column-based dispatch is reserved for the inherited case). In the
  no-stratification or no-`obs$LOQ` cases, one global line is drawn at
  the highest `loq` regardless of inheritance. The legend entry for LLOQ
  is *not* attached here — pass the same value to
  [`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md)
  when composing the legend panel, or pass the container as
  `plot_vpc_legend(stats = )`, which reads `stats$config$loq`.
  `stats$config$loq` is already a vector of unique non-NA LOQ values
  when
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
  populated the container. Forced to `NULL` when `pcvpc = TRUE` (LOQ has
  no meaning on the prediction-corrected scale).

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

## Value

A `ggplot2` object.

## See also

[autoplot()](https://ryancrass.github.io/pmxhelpr/reference/autoplot.pmx_stats.md),
which draws a container with its builder.

Other vpc:
[`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md),
[`is_pmx_vpc_plot()`](https://ryancrass.github.io/pmxhelpr/reference/is_pmx_vpc_plot.md),
[`is_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_vpc_stats.md),
[`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md),
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
[`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md),
[`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md),
[`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md)

## Examples

``` r
model <- model_mread_load(model = "pkmodel")
#> Loading model from cache.
simout <- df_mrgsim_replicate(data = dplyr::filter(data_sad, CMT %in% c(1, 2)),
                              model = model, replicates = 5,
                              dv_var = ODV, carry_out = "FOOD")
out <- df_vpcstats(simout, strat_var = FOOD)
p <- plot_build_vpc(out, pcvpc = FALSE)
```
