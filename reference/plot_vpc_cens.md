# Plot a censoring (BLQ-proportion) VPC

`plot_vpc_cens()` generates a VPC plot of the proportion of
below-limit-of-quantification (BLQ) observations over time and returns a
`ggplot2` object. Mirrors
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
structurally but plots the BLQ proportion rather than concentration
quantiles: the simulated non-parametric confidence band is the empirical
distribution of per-replicate BLQ proportions across `ci` bounds, and
the observed proportion is a single point/line per bin.

Thin wrapper that delegates to
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
for computation and to
[`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md)
(`type = "cens"`) for plot construction. The `sim_prop_blq_*` columns
produced by
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
when a LOQ source is available are the sole source of plot data.

## Usage

``` r
plot_vpc_cens(
  data,
  time_var = "TIME",
  ntime_var = "NTIME",
  pred_var = "PRED",
  sim_dv_var = "SIMDV",
  obs_dv_var = "OBSDV",
  strat_var = NULL,
  loq = NULL,
  rep_var = "SIM",
  min_bin_count = 0,
  show_rep = TRUE,
  shown = NULL,
  style = NULL,
  time_unit = "hours",
  bin_style = c("line", "rect"),
  ci = 0.9,
  bin_breaks = NULL,
  irep_name
)
```

## Arguments

- data:

  Input dataset. Simulated replicate data (typically from
  [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md))
  **or** a precomputed `vpc_stats` container (output of
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)).
  When a precomputed container is passed, the pipeline does not re-run
  and pipeline arguments are rejected; pass raw data when you need
  pipeline control.

- time_var:

  Column containing the actual time variable in `data`. Accepts bare
  names or strings. Default is `TIME`.

- ntime_var:

  Column containing the nominal time variable in `data`. Accepts bare
  names or strings. Default is `NTIME`.

- pred_var:

  Column containing population predictions in `data`. Accepts bare names
  or strings. Default is `PRED`. Required by
  [`df_vpcpreprocess()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcpreprocess.md)
  even though `PRED` does not appear in cens output.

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

- loq:

  Numeric scalar, or `NULL`. Lower limit of quantification (LLOQ).
  Either `loq` or an `LLOQ` column in `data` is **required** — without a
  LOQ source,
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
  does not emit the `sim_prop_blq_*` columns a cens VPC needs. When
  `NULL` and column `LLOQ` is present in `data`, per-row `LLOQ` values
  are used as the censoring threshold; a scalar `loq` broadcasts to a
  constant threshold across rows.

- rep_var:

  Name of replicate variable in `data`. Accepts bare names or strings.
  Default is `SIM`.

- min_bin_count:

  Minimum number of observations per bin required for inclusion in
  binned plot layers. Applied to total obs (`obs_n` in the summary
  statistics frame); BLQ-encoded records *do* count toward this
  threshold, in contrast to
  [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
  which requires quantifiable obs. Rationale: BLQ-heavy bins are the
  most informative on a cens VPC and should be retained.

- show_rep:

  Display number of replicates as a plot caption. Default is `TRUE`. A
  `caption` set in the style is drawn instead, whatever this value.

- shown:

  Layer visibility settings created by
  [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md).
  The cens builder reads four of the keys: `obs_point`,
  `obs_median_line`, `sim_median_line`, `sim_median_ci`. Defaults follow
  [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md):
  the observed proportion line/points and simulated CI ribbon are shown;
  the simulated median line is off by default. Pass
  `plot_vpc_shown(sim_median_line = TRUE)` to enable it.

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
  so the legend matches. The cens builder reads the same four keys
  listed above (`obs_point`, `obs_median_line`, `sim_median_line`,
  `sim_median_ci`); other keys are ignored. The style's `logy` is
  ignored, with a warning.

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

- ci:

  Numeric scalar in `(0, 1)` for the simulated CI bound on the BLQ
  proportion across replicates (e.g., `0.90` for 90% CI). Default is
  `0.90`. Honored only on the raw-data path; passing `ci` explicitly
  when `data` is a precomputed `vpc_stats` container raises an error.
  The container's stored `ci` (set when
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
  was called) is the source of truth on that path.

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
VPC summary statistics directly, use
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
and inspect the `obs_prop_blq` and `sim_prop_blq_*` columns of the
`stats` data.frame.

## See also

Other vpc:
[`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md),
[`is_pmx_vpc_plot()`](https://ryancrass.github.io/pmxhelpr/reference/is_pmx_vpc_plot.md),
[`is_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_vpc_stats.md),
[`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md),
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
[`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md),
[`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md),
[`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md)

## Examples

``` r
model <- model_mread_load(model = "pkmodel")
#> Loading model from cache.
data_sad_pk <- dplyr::filter(data_sad, CMT %in% c(1, 2))
# 20 replicates keeps the example fast; use >= 100 for a real VPC
simout <- df_mrgsim_replicate(data = data_sad_pk, model = model,
                              replicates = 20, dv_var = ODV,
                              carry_out = c("LLOQ", "WTBL", "FOOD"),
                              recover = c("USUBJID", "PART"),
                              rep_var = SIM)

cens_plot <- plot_vpc_cens(data = simout, loq = 1, ci = 0.90)
```
