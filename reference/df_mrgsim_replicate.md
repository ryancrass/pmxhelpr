# Execute a visual predictive check (VPC) simulation using `mrgsolve`

`df_mrgsim_replicate()` is a wrapper function for
[`mrgsolve::mrgsim_df()`](https://mrgsolve.org/docs/reference/mrgsim.html)
that returns a data.frame containing `replicates` iterations of `data`

## Usage

``` r
df_mrgsim_replicate(
  data,
  model,
  replicates,
  dv_var = "DV",
  time_var = "TIME",
  ntime_var = "NTIME",
  ipred_output = "IPRED",
  dv_output = "DV",
  rep_var = "SIM",
  seed = 123456789,
  params = NULL,
  ...,
  irep_name,
  pred_var,
  ipred_var,
  sim_dv_var
)
```

## Arguments

- data:

  Input dataset. Must contain required variables for
  [`mrgsim_df()`](https://mrgsolve.org/docs/reference/mrgsim.html) other
  than those handled by other arguments.

- model:

  `mrgsolve` model object.

- replicates:

  Number of replicates. Either an integer, or something coercible to an
  integer. May be omitted when `params` is given; it is then
  `nrow(params)`.

- dv_var:

  Column containing the DV variable in `data`. Accepts bare names or
  strings.

- time_var:

  Column containing the actual time variable. Accepts bare names or
  strings. Default is `TIME`.

- ntime_var:

  Column containing the nominal time variable. Accepts bare names or
  strings. Default is `NTIME`.

- ipred_output:

  Name of the individual prediction output captured by `model` (a model
  output, not a column of `data`). Returned as `IPRED`, and, simulated
  with random effects zeroed
  ([`mrgsolve::zero_re()`](https://mrgsolve.org/docs/reference/zero_re.html)),
  as the population prediction `PRED`. Accepts bare names or strings.
  Default is `IPRED`.

- dv_output:

  Name of the simulated DV output captured by `model` (a model output,
  not a column of `data`). Returned as `SIMDV`. Accepts bare names or
  strings. Default is `DV`.

- rep_var:

  Name of replicate variable in `data`. Accepts bare names or strings.
  Default is `SIM`.

- seed:

  Random seed. Default is `123456789`.

- params:

  A data.frame of parameter values, one row per replicate, or `NULL`
  (default) to run every replicate on `model`'s parameters. Row `i` sets
  the parameters of replicate `i` (e.g., one row per bootstrap run or
  posterior draw, for a VPC that includes parameter uncertainty), so
  `params` needs exactly `replicates` rows. Only model parameters vary:
  the `OMEGA` and `SIGMA` matrices stay at `model`'s values. Columns
  must be numeric, named for parameters of `model` (see
  [`mrgsolve::param()`](https://mrgsolve.org/docs/reference/param.html)),
  and not also columns of `data`, which mrgsolve would use instead. Each
  replicate's `PRED` is simulated with that replicate's parameters, so
  the output supports the standard VPC only: prediction correction is
  not appropriate with parameter uncertainty, and
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
  returns the `pc_*` statistics as `NA`.

- ...:

  Additional arguments passed to
  [`mrgsolve::mrgsim_df()`](https://mrgsolve.org/docs/reference/mrgsim.html),
  including `carry_out` and `recover` to control which input columns are
  propagated to the output. The always-carried set (`EVID`, `MDV`,
  `CMT`, `TIME`, `NTIME`, `OBSDV`, and the population prediction column)
  is added to whatever the user passes to `carry_out`.

- irep_name:

  **\[deprecated\]** Use `rep_var`.

- pred_var:

  **\[deprecated\]** Has no effect: `PRED` is always the `ipred_output`
  model output simulated with random effects zeroed.

- ipred_var:

  **\[deprecated\]** Use `ipred_output`.

- sim_dv_var:

  **\[deprecated\]** Use `dv_output`.

## Value

A data.frame with `data` x `replicates` rows (unless `obsonly=TRUE` is
passed to
[`mrgsolve::mrgsim_df()`](https://mrgsolve.org/docs/reference/mrgsim.html))
and the output variables `PRED`, `IPRED`, `SIMDV`, `OBSDV`, plus any
input columns listed in `carry_out` / `recover`. Existing columns with
these names are replaced (with a warning for data columns). With
`params`, `PRED` differs by replicate.

## See also

Other mrgsolve wrappers:
[`df_mrgsim_addpred()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_addpred.md),
[`model_mread_load()`](https://ryancrass.github.io/pmxhelpr/reference/model_mread_load.md)

## Examples

``` r
model <- model_mread_load(model = "pkmodel")
#> Loading model from cache.
data_sad_pk <- dplyr::filter(data_sad, CMT %in% c(1,2))
# 20 replicates keeps the example fast; use >= 100 for a real VPC
simout <- df_mrgsim_replicate(data = data_sad_pk, model = model, replicates = 20,
dv_var = ODV,
carry_out = c("LLOQ", "WTBL", "FOOD"),
recover = c("USUBJID", "PART"),
rep_var = SIM)

# Parameter uncertainty: one parameter set per replicate (here 20 draws
# around the model's typical values; in practice, bootstrap or posterior
# estimates)
draws <- withr::with_seed(1, data.frame(
  TVCL = rlnorm(20, log(20), 0.1),
  TVVC = rlnorm(20, log(35.7), 0.1)
))
simout_unc <- df_mrgsim_replicate(data = data_sad_pk, model = model,
                                  params = draws, dv_var = ODV)
```
