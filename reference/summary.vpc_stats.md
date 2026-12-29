# Summary method for `vpc_stats`

Summarizes a
[`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
result: the run configuration, the column groups present in `stats`, the
coverage of each observed quantile by its simulated confidence interval
(CI coverage), and the share of observations outside the simulated
prediction interval (PI coverage). Printing it shows the same content as
[`print.vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/print.vpc_stats.md)
without the head preview, followed by the two coverage tables, which
suits vignette output and test snapshots.

CI coverage flags, in each bin and stratum, whether the observed
quantile lies inside the simulated CI of the same quantile, e.g.,
`sim_med_low <= obs_med <= sim_med_hi`, and the `pc_` columns likewise
for the prediction-corrected VPC. The flag is `NA` where either side is
`NA` (fully censored bins in `"rank"` mode, or prediction-corrected bins
with no quantifiable observations), and those bins are not counted in
the shares. When `stats` has a LOQ (the `sim_prop_blq_*` columns), the
censored VPC's median line is flagged the same way: the observed
proportion BLQ against its simulated CI
(`sim_prop_blq_low <= obs_prop_blq <= sim_prop_blq_hi`). The censored
VPC has no lower or upper line. The shares are the proportion of flagged
bins inside the CI, per stratum and across all strata. When the model
describes the data, each observed value falls inside its interval with
probability of about `ci`. Neighboring bins are correlated, so coverage
is descriptive and is not a test.

PI coverage counts the observations below and above the simulated
prediction interval, the band drawn by
`plot_vpc_shown(sim_pi_area = TRUE)` (`sim_low_med` to `sim_hi_med`, and
the `pc_` columns with `PC_OBSDV` for the prediction-corrected VPC). An
observation on a bound is inside. When the model describes the data,
about `pi[1]` of the observations fall below and `1 - pi[2]` above. BLQ
observations are counted on the standard scale when `stats` has a LOQ:
below when the interval's lower bound is at or above the bin's highest
LLOQ, and inside otherwise. Without a LOQ, and on the
prediction-corrected scale, only quantifiable observations are counted.
Bins with no interval are not counted. Like CI coverage, it is
descriptive and is not a test.

## Usage

``` r
# S3 method for class 'vpc_stats'
summary(object, ...)

# S3 method for class 'summary.vpc_stats'
print(x, ...)
```

## Arguments

- object:

  A `vpc_stats` object.

- ...:

  Currently unused.

- x:

  A `summary.vpc_stats` object.

## Value

A `summary.vpc_stats` object (also `summary.pmx_stats`): a list with
`header` (the class tag, `dim` of `stats`, `obs_rows`, and the `config`
values `n_replicates`, `ci`, `pi`, `mode`, `loq`, `strat_var`),
`column_groups` (a named list of the `stats` columns in each group:
`identifiers`, `counts`, `sim_blq`, `std_observed`, `std_simulated`,
`pc_observed`, `pc_simulated`, `metadata`; empty groups are
`character(0)`), `pred_corrected` (the `config` value), `ci_coverage`,
and `pi_coverage`.

`ci_coverage` is a list of three data.frames. Each identifies the line
by `quantile` (`"low"`, `"med"`, `"hi"`) and `prob` (its probability,
from `pi`; `NA` for the censored VPC, whose median line is a proportion
BLQ, not a quantile), and the VPC by `type` (`"cont"` or `"cens"`) and
`pcvpc`, as in
[`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md):
standard (`"cont"`, `FALSE`), prediction-corrected (`"cont"`, `TRUE`),
or censored (`"cens"`, `FALSE`; only when `stats` has a LOQ):

- `bins`:

  One row per bin, stratum, quantile, and VPC: `BIN_MID`, the
  `strat_var` column, `quantile`, `prob`, `type`, `pcvpc`, and `inside`
  (`TRUE`, `FALSE`, or `NA` when the bin cannot be judged).

- `strata`:

  Per stratum (`NULL` when the VPC is not stratified): the `strat_var`
  column, `quantile`, `prob`, `type`, `pcvpc`, `n_bins` (bins with a
  non-`NA` flag), `n_inside`, and `coverage` (`n_inside / n_bins`, `NA`
  when `n_bins` is 0).

- `overall`:

  The same shares pooled across all bins and strata.

`pi_coverage` is a list of three data.frames, with one row per scale
(`pcvpc`):

- `bins`:

  Per bin and stratum: `BIN_MID`, the `strat_var` column, `pcvpc`,
  `n_obs` (observations counted), `n_below`, `n_above`, `prop_below`,
  and `prop_above` (`NA` when `n_obs` is 0).

- `strata`:

  The same counts summed per stratum (`NULL` when the VPC is not
  stratified).

- `overall`:

  The same counts summed across all bins and strata.

## Examples

``` r
model <- model_mread_load(model = "pkmodel")
#> Loading model from cache.
simout <- df_mrgsim_replicate(data = dplyr::filter(data_sad, CMT %in% c(1, 2)),
                              model = model, replicates = 10,
                              dv_var = ODV, carry_out = "FOOD")
s <- summary(df_vpcstats(simout, strat_var = FOOD, loq = 1))
s
#> <vpc_stats>
#>   stats: 38 rows x 35 columns
#>   obs:   501 rows
#>   config: n_replicates = 10, ci = 0.9, pi = c(0.05, 0.95), mode = auto, loq = 1, strat_var = FOOD
#>   column groups (stats):
#>     identifiers  : BIN_MID, FOOD
#>     counts       : obs_n, obs_n_blq, obs_prop_blq
#>     sim BLQ      : sim_prop_blq_low, sim_prop_blq_med, sim_prop_blq_hi  [std-only]
#>     std observed : obs_low, obs_med, obs_hi
#>     std simulated: sim_low_low, sim_low_med, sim_low_hi, sim_med_low, sim_med_med, sim_med_hi, sim_hi_low, sim_hi_med, sim_hi_hi
#>     pc observed  : pc_obs_low, pc_obs_med, pc_obs_hi
#>     pc simulated : pc_sim_low_low, pc_sim_low_med, pc_sim_low_hi, pc_sim_med_low, pc_sim_med_med, pc_sim_med_hi, pc_sim_hi_low, pc_sim_hi_med, pc_sim_hi_hi
#>     metadata     : ci, pi_low, pi_hi
#>   CI coverage (observed quantile inside its 90% simulated CI):
#>     FOOD     quantile  std        pc         cens
#>     0        5%         9/11 82%  10/16 62%
#>     0        50%        5/14 36%   8/16 50%  18/19 95%
#>     0        95%       13/16 81%  13/16 81%
#>     1        5%        13/14 93%  15/16 94%
#>     1        50%       10/14 71%  12/16 75%  18/19 95%
#>     1        95%       13/16 81%  13/16 81%
#>     Overall  5%        22/25 88%  25/32 78%
#>     Overall  50%       15/28 54%  20/32 62%  36/38 95%
#>     Overall  95%       26/32 81%  26/32 81%
#>   PI coverage (observations outside the 5%-95% simulated PI; expected 5% below, 5% above):
#>     FOOD     std below  std above   pc below   pc above
#>     0        29/570 5%  29/570  5%  26/412 6%  41/412 10%
#>     1         6/114 5%  10/114  9%    8/89 9%   10/89 11%
#>     Overall  35/684 5%  39/684  6%  34/501 7%  51/501 10%
#> 
#>   Use `x$stats` and `x$obs` for the underlying data.frames.
s$ci_coverage$strata
#>    FOOD quantile prob type pcvpc n_bins n_inside  coverage
#> 1     0      low 0.05 cont FALSE     11        9 0.8181818
#> 2     0      low 0.05 cont  TRUE     16       10 0.6250000
#> 3     0      med 0.50 cont FALSE     14        5 0.3571429
#> 4     0      med 0.50 cont  TRUE     16        8 0.5000000
#> 5     0      med   NA cens FALSE     19       18 0.9473684
#> 6     0       hi 0.95 cont FALSE     16       13 0.8125000
#> 7     0       hi 0.95 cont  TRUE     16       13 0.8125000
#> 8     1      low 0.05 cont FALSE     14       13 0.9285714
#> 9     1      low 0.05 cont  TRUE     16       15 0.9375000
#> 10    1      med 0.50 cont FALSE     14       10 0.7142857
#> 11    1      med 0.50 cont  TRUE     16       12 0.7500000
#> 12    1      med   NA cens FALSE     19       18 0.9473684
#> 13    1       hi 0.95 cont FALSE     16       13 0.8125000
#> 14    1       hi 0.95 cont  TRUE     16       13 0.8125000
s$pi_coverage$overall
#>   pcvpc n_obs n_below n_above prop_below prop_above
#> 1 FALSE   684      35      39 0.05116959 0.05701754
#> 2  TRUE   501      34      51 0.06786427 0.10179641
```
