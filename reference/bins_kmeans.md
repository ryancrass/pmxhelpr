# Binning functions for interval-binned VPCs

These return a binning function for the `bin_breaks` argument of
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md),
[`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
and
[`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md).
Each gives at most `n` time-interval bins, placed from the observation
times:

- `bins_kmeans()` clusters the times (k-means) and breaks halfway
  between neighboring cluster centers, so sampling clusters stay
  together. With `log_time = TRUE` the clustering is on log time, which
  suits sampling that is dense early and sparse late.

- `bins_quantile()` gives bins with about equal numbers of observations.

- `bins_equal()` gives bins of equal width.

With `strat_var`, the binning function runs on each stratum's times, so
the bins can differ by stratum. The outer breaks are widened to the
data's time range, so no record is dropped. A stratum observed at a
single time is one bin.

## Usage

``` r
bins_kmeans(n, seed = 123456789, log_time = FALSE)

bins_quantile(n)

bins_equal(n)
```

## Arguments

- n:

  Maximum number of bins. Tied times can give fewer. When `n` is not
  below the number of distinct times, each time is its own bin, with a
  warning.

- seed:

  Random seed for the k-means starting centers, so the bins are
  reproducible. Default is `123456789`.

- log_time:

  Cluster on log time? Default is `FALSE`. Times at or below zero form
  their own bin, counted in `n`, and the positive times are clustered
  into the rest.

## Value

A function of a numeric vector of times that returns the bin breaks.

## See also

Other vpc:
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md),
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
times <- c(0.5, 1, 1, 2, 4, 4, 8, 24, 24, 48, 72, 168)
bins_kmeans(4)(times)
#> [1]   0.50000  13.46429  42.00000 114.00000 168.00000
bins_kmeans(4, log_time = TRUE)(times)
#> [1]   0.500000   2.244924  12.344655  57.668377 168.000000
bins_quantile(4)(times)
#> [1]   0.50   1.75   6.00  30.00 168.00
bins_equal(4)(times)
#> [1]   0.500  42.375  84.250 126.125 168.000

model <- model_mread_load(model = "pkmodel")
#> Loading model from cache.
simout <- df_mrgsim_replicate(data = dplyr::filter(data_sad, CMT %in% c(1, 2)),
                              model = model, replicates = 10,
                              dv_var = ODV, carry_out = "FOOD")
plot_vpc_cont(simout, strat_var = FOOD, bin_breaks = bins_kmeans(6),
              bin_style = "rect")
#> Warning: Removed 5 rows containing missing values or values outside the scale range
#> (`geom_line()`).
#> Warning: Removed 9 rows containing missing values or values outside the scale range
#> (`geom_line()`).
#> `geom_line()`: Each group consists of only one observation.
#> ℹ Do you need to adjust the group aesthetic?
#> Warning: Removed 2 rows containing missing values or values outside the scale range
#> (`geom_line()`).
```
