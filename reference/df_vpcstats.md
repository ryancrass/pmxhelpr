# Compute VPC summary statistics from raw simulation data

Returns the VPC summary statistics and observation overlay underlying a
continuous-data VPC plot. Takes raw simulation output (e.g., from
[`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md))
and always emits **both** standard and prediction-corrected statistics
in a single call. Preprocessing — column renames, dose-row filtering,
BLQ encoding, prediction-correction — is applied internally.

For a plotted VPC, use
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
which is a thin wrapper that calls `df_vpcstats()` and forwards the
result to the internal plot builder. The standard vs.
prediction-corrected view is selected at plot time via
`plot_vpc_cont(pcvpc = TRUE/FALSE)`.

## Usage

``` r
df_vpcstats(
  data,
  time_var = "TIME",
  ntime_var = "NTIME",
  pred_var = "PRED",
  sim_dv_var = "SIMDV",
  obs_dv_var = "OBSDV",
  strat_var = NULL,
  loq = NULL,
  rep_var = "SIM",
  lower_bound = 0,
  mode = c("auto", "rank", "drop"),
  pi = c(0.05, 0.95),
  ci = 0.9,
  bin_breaks = NULL,
  irep_name
)
```

## Arguments

- data:

  Raw simulation output. Must contain `EVID`, `MDV`, `PRED`, and columns
  named by `time_var`, `ntime_var`, `sim_dv_var`, `obs_dv_var`, and
  `rep_var`.

- time_var:

  Column containing the actual time variable in `data`. Accepts bare
  names or strings. Default is `TIME`.

- ntime_var:

  Column containing the nominal time variable in `data`. Accepts bare
  names or strings. Default is `NTIME`.

- pred_var:

  Column containing population predictions in `data`. Accepts bare names
  or strings. Default is `PRED`. Required for the prediction-corrected
  statistics.

- sim_dv_var:

  Column containing simulated DV in `data`. Accepts bare names or
  strings. Default is `SIMDV`.

- obs_dv_var:

  Column containing observed DV in `data`. Accepts bare names or
  strings. Default is `OBSDV`.

- strat_var:

  One or two stratification variables, as bare names or strings
  (`c(FOOD, DOSE)`). Default is `NULL`. Statistics are computed per
  stratum (per combination of the two variables), and the plots lay two
  variables out as a grid, the first as rows and the second as columns
  (see
  [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
  for nested designs). Each variable's strata are ordered for the
  facets, the stats rows and
  [`summary()`](https://rdrr.io/r/base/summary.html): a factor keeps its
  levels, a numeric sorts by value, and a character is converted to a
  factor whose labels sort by the number they carry (`"5 mg"` before
  `"20 mg"`) when every label has a distinct one, and otherwise keep
  their order of first appearance. Pass a factor to set the order
  yourself.

- loq:

  Numeric scalar, or `NULL`. When `NULL` and column `LLOQ` is present in
  `data`, per-row `LLOQ` values are used as the censoring threshold; the
  unique non-NA values are exposed via `config$loq` for plotting. A
  scalar `loq` broadcasts to a constant threshold across rows.

- rep_var:

  Replicate identifier column. Accepts bare names or strings. Default is
  `SIM`.

- lower_bound:

  Lower bound for prediction correction formula.

- mode:

  One of `"auto"` (default), `"rank"`, or `"drop"`. See
  [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
  for semantics. `"auto"` resolves to `"rank"` for the standard VPC and
  `"drop"` for the prediction-corrected VPC.

- pi:

  Numeric vector of length 2 specifying prediction interval quantiles.
  Default is `c(0.05, 0.95)`.

- ci:

  Numeric scalar in `(0, 1)` specifying the simulation interval (e.g.,
  `0.90` for a 90% CI). Default is `0.90`.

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

A `vpc_stats` container (subclass of `pmx_stats`) with three slots:

- `stats`:

  Wide summary statistics, one row per bin (and stratum). `BIN_MID` is
  the bin's x position: the nominal time, or the median time of the
  bin's records with `bin_breaks`, in which case `BIN_LOW` and `BIN_HI`
  follow it with the interval edges. Standard-VPC columns are unprefixed
  (`obs_low/med/hi`, `sim_low_low/med/hi`, etc.); prediction-corrected
  counterparts carry a `pc_` prefix (`pc_obs_low`, `pc_sim_low_med`,
  etc.). `obs_n`, `obs_n_blq`, `obs_prop_blq`, `sim_prop_blq_*`, `ci`,
  `pi_low`, `pi_hi` are single (not duplicated). `sim_prop_blq_*` is
  std-only — LOQ has no meaning on the prediction-corrected scale.
  `-Inf` quantile values from rank-mode fully-censored bins are masked
  to `NA`. `pc_sim_*` quantiles are `NA` in bins with no quantifiable
  observations (`obs_n == obs_n_blq`). All `pc_*` columns are `NA` when
  `PRED` differs by replicate (simulations with parameter uncertainty):
  prediction correction is not appropriate there.

- `obs`:

  First-replicate observation rows with `MDV == 0`, used as the scatter
  overlay in
  [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md).
  `OBSDV` carries the std-scale value; `PC_OBSDV` carries the
  prediction-corrected counterpart.

- `config`:

  Named list of the run configuration: `n_replicates`, `ci`, `pi`,
  `mode` (as passed, before `"auto"` is resolved for each VPC), `loq`
  (unique non-NA LOQ values, or `NULL`), `strat_var`, `bin_breaks` (the
  breaks used: a numeric vector, a list of them named by stratum when a
  function binned each stratum, or `NULL` for nominal-time bins),
  `pred_corrected` (`FALSE` when `PRED` differs by replicate and the
  `pc_*` columns are `NA`), and the source column names `rep_var`,
  `time_var`, `ntime_var`, `pred_var`, `sim_dv_var`, and `obs_dv_var`.
  [`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md)
  reads `ci`, `pi`, and `loq` from it via its `stats` argument.

Pass directly to
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
[`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md),
or
[`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md)
to replot without recomputing.

## See also

Other vpc:
[`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
[`is_pmx_vpc_plot()`](https://ryancrass.github.io/pmxhelpr/reference/is_pmx_vpc_plot.md),
[`is_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_vpc_stats.md),
[`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md),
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
                              model = model, replicates = 10,
                              dv_var = ODV)
result <- df_vpcstats(simout, loq = 1)
head(result$stats)
#> # A tibble: 6 × 34
#>   BIN_MID obs_n obs_n_blq obs_prop_blq sim_prop_blq_low sim_prop_blq_med
#>     <dbl> <int>     <int>        <dbl>            <dbl>            <dbl>
#> 1     0      36        36       1                1                1     
#> 2     0.5    36         4       0.111            0.0681           0.111 
#> 3     1      36         1       0.0278           0                0.0278
#> 4     1.5    36         0       0                0                0     
#> 5     2      36         0       0                0                0     
#> 6     3      36         0       0                0                0     
#> # ℹ 28 more variables: sim_prop_blq_hi <dbl>, obs_low <dbl>, obs_med <dbl>,
#> #   obs_hi <dbl>, sim_low_low <dbl>, sim_low_med <dbl>, sim_low_hi <dbl>,
#> #   sim_med_low <dbl>, sim_med_med <dbl>, sim_med_hi <dbl>, sim_hi_low <dbl>,
#> #   sim_hi_med <dbl>, sim_hi_hi <dbl>, pc_obs_low <dbl>, pc_obs_med <dbl>,
#> #   pc_obs_hi <dbl>, pc_sim_low_low <dbl>, pc_sim_low_med <dbl>,
#> #   pc_sim_low_hi <dbl>, pc_sim_med_low <dbl>, pc_sim_med_med <dbl>,
#> #   pc_sim_med_hi <dbl>, pc_sim_hi_low <dbl>, pc_sim_hi_med <dbl>, …
head(result$obs)
#>   ID TIME BIN_MID      PRED    IPRED    SIMDV OBSDV EVID CMT MDV      GUT
#> 4  1 1.49     1.5  5.590033 1.388003 1.078597  1.81    0   2   0 3.724851
#> 5  1 2.11     2.0  8.176810 2.140781 2.211211  1.56    0   2   0 3.388126
#> 6  1 3.05     3.0 10.974942 3.142933 3.303614  3.20    0   2   0 2.934755
#> 7  1 4.14     4.0 12.666037 4.050319 4.921335  4.15    0   2   0 2.484441
#> 8  1 5.14     5.0 13.168275 4.661782 5.158893  5.57    0   2   0 2.132351
#> 9  1 7.81     8.0 12.063072 5.503293 5.732431  6.12    0   2   0 1.417918
#>         CENT     PERIPH   TRANS1        Y SIM LOQ  PC_OBSDV
#> 4 0.05661856 0.01938267 0.848168 1.078597   1   1  31.57269
#> 5 0.08732541 0.04361783 1.092518 2.211211   1   1  27.83609
#> 6 0.12820460 0.09540244 1.367913 3.303614   1   1  62.11096
#> 7 0.16521811 0.17007561 1.571867 4.921335   1   1  85.75452
#> 8 0.19016054 0.24484470 1.674976 5.158893   1   1 121.09671
#> 9 0.22448692 0.43680228 1.692345 5.732431   1   1 160.71951
```
