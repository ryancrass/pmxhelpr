# Load an mrgsolve model file from the internal model library

`model_mread_load()` returns an mrgsolve model object from the internal
model library in `pmxhelpr`

## Usage

``` r
model_mread_load(model, ...)
```

## Arguments

- model:

  Model file name. Must be a string.

- ...:

  Additional arguments passed to
  [`mrgsolve::mread_cache()`](https://mrgsolve.org/docs/reference/mread.html).

## Value

An `mrgsolve` model object.

## Details

The library holds the models used to simulate the example datasets
([data_sad](https://ryancrass.github.io/pmxhelpr/reference/data_sad.md)
and the datasets derived from it). Print one with
[`mrgsolve::see()`](https://mrgsolve.org/docs/reference/see.html) for
the full code.

- `"pkmodel"`: two-compartment PK model with transit (n=1) absorption
  and dose-dependent bioavailability. Dose in mg; `IPRED` and `DV` in
  ng/mL.

  - Covariate effects, all read from same-named columns of the
    simulation input:

    - `WT` (kg) scales `CL` and `Q` with exponent 0.75, and `VC` and
      `VP` with exponent 1 (allometric scaling). Centered on 70 kg.

    - `FOOD = 1` reduces `KA` and increases bioavailability.

    - `DOSE` (mg) scales bioavailability by `(DOSE / 100)^0.33`

    - When a column is absent, its parameter keeps its default
      (`WT = 70`, `FOOD = 0`, `DOSE = 100`). `data_sad` has `DOSE` and
      `FOOD`, but weight as `WTBL`, so its simulations use `WT = 70`.

  - Between-subject variability: exponential on `CL`, `VC`, and `KA`
    (variances 0.075, 0.1, 0.2).

  - Residual error: proportional (variance 0.09).

- `"pdmodel"`: the same PK driving an indirect-response model in which
  concentration inhibits the response input (sigmoid Imax,
  `IMAX = -0.95`, `IC50 = 15` ng/mL, Hill 1.25) from a baseline of 100%.
  `IPRED` and `DV` are the response; `IPREDPK` is the concentration.

## See also

Other mrgsolve wrappers:
[`df_mrgsim_addpred()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_addpred.md),
[`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)

## Examples

``` r
model <- model_mread_load("pkmodel")
#> Loading model from cache.
```
