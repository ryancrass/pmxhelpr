# Package index

## Plot Functions

Top-level functions returning a `ggplot` object.

- [`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md)
  : Plot a dependent variable versus time
- [`plot_dvconc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvconc.md)
  : Plot a dependent variable versus concentration
- [`plot_gof()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof.md)
  : Plot population overlay goodness-of-fit (GOF) plots
- [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
  : Plot a visual predictive check (VPC) for continuous data
- [`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md)
  : Plot a censoring (BLQ-proportion) VPC
- [`plot_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/plot_doseprop.md)
  : Plot a dose-proportionality assessment via power law (log-log)
  regression
- [`plot_forest()`](https://ryancrass.github.io/pmxhelpr/reference/plot_forest.md)
  : Plot a forest plot of test and reference comparisons
- [`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md)
  : Plot a legend for a visual predictive check (VPC)

## Plot Builders

Lower-level renderers that draw plots from precomputed stats objects.

- [`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md)
  :

  Build a VPC ggplot from a `vpc_stats` object

- [`plot_build_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_doseprop.md)
  :

  Build a dose-proportionality ggplot from a `doseprop_stats` object

- [`plot_build_forest()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_forest.md)
  :

  Build a forest plot ggplot from a `forest_stats` object

- [`autoplot(`*`<vpc_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/autoplot.pmx_stats.md)
  [`autoplot(`*`<doseprop_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/autoplot.pmx_stats.md)
  [`autoplot(`*`<forest_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/autoplot.pmx_stats.md)
  :

  Draw a `pmx_stats` container with
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)

## Styling

Per-plot-family presets returning a
[`ggstylekit::style_spec()`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html)
for the `style` argument (customize by passing fields,
e.g. `style_dvtime(shapes = ...)`), plus the `ggstylekit` helpers
re-exported for restyling, surfacing variables, labeling, and assembling
plots:
[`restyle_plot()`](https://rdrr.io/pkg/ggstylekit/man/restyle_plot.html),
[`reveal()`](https://rdrr.io/pkg/ggstylekit/man/reveal.html),
[`place_text()`](https://rdrr.io/pkg/ggstylekit/man/place_text.html),
[`show_layer_ids()`](https://rdrr.io/pkg/ggstylekit/man/show_layer_ids.html),
[`show_subplot_ids()`](https://rdrr.io/pkg/ggstylekit/man/show_subplot_ids.html),
[`combine_styled_plots()`](https://rdrr.io/pkg/ggstylekit/man/combine_styled_plots.html),
and
[`legend_spec()`](https://rdrr.io/pkg/ggstylekit/man/legend_spec.html).

- [`style_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/style_dvtime.md)
  :

  Concentration-time plot style (`plot_dvtime`)

- [`style_dvconc()`](https://ryancrass.github.io/pmxhelpr/reference/style_dvconc.md)
  :

  Response versus concentration plot style (`plot_dvconc`)

- [`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md)
  :

  Population overlay GOF plot style (`plot_gof`)

- [`style_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/style_doseprop.md)
  :

  Dose-proportionality plot style (`plot_doseprop`)

- [`style_forest()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest.md)
  :

  Forest plot style (`plot_forest`)

- [`style_forest_pmforest()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest_pmforest.md)
  :

  pmforest-style forest plot style (`plot_forest`)

- [`style_forest_coveffectsplot()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest_coveffectsplot.md)
  :

  coveffectsplot-style forest plot style (`plot_forest`)

- [`style_forest_pmxforest()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest_pmxforest.md)
  :

  PMXForest-style forest plot style (`plot_forest`)

- [`style_forest_pumas()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest_pumas.md)
  :

  Pumas-style forest plot style (`plot_forest`)

- [`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md)
  :

  VPC plot style (`plot_vpc_cont` / `plot_vpc_cens`)

- [`reexports`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`restyle_plot`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`reveal`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`combine_styled_plots`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`place_text`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`show_layer_ids`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`show_subplot_ids`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`legend_spec`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  [`autoplot`](https://ryancrass.github.io/pmxhelpr/reference/reexports.md)
  : Objects exported from other packages

## Axis Helpers

Breaks for continuous time axes on natural steps of the time unit.

- [`breaks_time()`](https://ryancrass.github.io/pmxhelpr/reference/breaks_time.md)
  : Time-axis breaks on natural time steps

## Layer Visibility

Constructors for the `shown` argument of plot functions.

- [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md)
  : VPC layer visibility settings
- [`plot_gof_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof_shown.md)
  : GOF layer visibility settings
- [`print(`*`<pmx_shown>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/print.pmx_shown.md)
  : Print a layer visibility object

## VPC Statistics

Compute observed and simulated quantile summaries for VPC plotting.

- [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
  : Compute VPC summary statistics from raw simulation data

## VPC Binning

Binning functions for the `bin_breaks` argument of interval-binned VPCs.

- [`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md)
  [`bins_quantile()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md)
  [`bins_equal()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md)
  : Binning functions for interval-binned VPCs

## Dose-Proportionality Statistics

Power law (log-log) regression helpers.

- [`df_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/df_doseprop.md)
  : Compute and tabulate estimates for log-log regression

## Forest Plot Statistics

Test/reference comparison summaries for forest plots.

- [`df_forest()`](https://ryancrass.github.io/pmxhelpr/reference/df_forest.md)
  : Compute Summary Statistics for Covariate Forest Plots
- [`df_forest_preprocess()`](https://ryancrass.github.io/pmxhelpr/reference/df_forest_preprocess.md)
  : Reshape Replicate Simulation Output for Covariate Forest Plots

## Vectorized Helpers

Vectorized utilities intended for use inside
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).

- [`var_addn()`](https://ryancrass.github.io/pmxhelpr/reference/var_addn.md)
  : Append counts of unique identifiers to group labels
- [`var_dosenorm()`](https://ryancrass.github.io/pmxhelpr/reference/var_dosenorm.md)
  : Internal Helper: Apply dose-normalization to a variable
- [`var_predcorr()`](https://ryancrass.github.io/pmxhelpr/reference/var_predcorr.md)
  : Apply prediction correction

## mrgsolve Wrappers

Convenience wrappers around `mrgsolve` model loading and simulation.

- [`model_mread_load()`](https://ryancrass.github.io/pmxhelpr/reference/model_mread_load.md)
  : Load an mrgsolve model file from the internal model library

- [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)
  :

  Execute a visual predictive check (VPC) simulation using `mrgsolve`

- [`df_mrgsim_addpred()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_addpred.md)
  :

  Add population predictions (`PRED`) to a data.frame

## S3 Class System

Predicates, constructors, operators, and methods for the shared
`pmx_stats` base class and its `vpc_stats`, `doseprop_stats`, and
`forest_stats` subclasses, plus the `pmx_vpc_plot` ggplot subclass.

- [`pmx_stats()`](https://ryancrass.github.io/pmxhelpr/reference/pmx_stats.md)
  :

  Construct a `pmx_stats` container

- [`is_pmx_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_pmx_stats.md)
  :

  Test whether an object is a `pmx_stats` container

- [`validate_pmx_stats()`](https://ryancrass.github.io/pmxhelpr/reference/validate_pmx_stats.md)
  :

  Validate a `pmx_stats` container

- [`is_pmx_vpc_plot()`](https://ryancrass.github.io/pmxhelpr/reference/is_pmx_vpc_plot.md)
  :

  Test whether an object is a `pmx_vpc_plot`

- [`is_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_vpc_stats.md)
  :

  Test whether an object is a `vpc_stats` container

- [`is_doseprop_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_doseprop_stats.md)
  :

  Test whether an object is a `doseprop_stats` container

- [`is_forest_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_forest_stats.md)
  :

  Test whether an object is a `forest_stats` container

- [`` `+`( ``*`<pmx_vpc_plot>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/plus-.pmx_vpc_plot.md)
  [`restyle_plot(`*`<pmx_vpc_plot>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/plus-.pmx_vpc_plot.md)
  [`reveal(`*`<pmx_vpc_plot>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/plus-.pmx_vpc_plot.md)
  :

  Add a layer to a `pmx_vpc_plot` with a facet warning

- [`print(`*`<pmx_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/print.pmx_stats.md)
  :

  Print method for `pmx_stats`

- [`summary(`*`<pmx_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.pmx_stats.md)
  [`print(`*`<summary.pmx_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.pmx_stats.md)
  :

  Summary method for `pmx_stats`

- [`as.data.frame(`*`<pmx_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/as.data.frame.pmx_stats.md)
  :

  Coerce a `pmx_stats` object to a data.frame

- [`print(`*`<vpc_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/print.vpc_stats.md)
  :

  Print method for `vpc_stats`

- [`summary(`*`<vpc_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.vpc_stats.md)
  [`print(`*`<summary.vpc_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.vpc_stats.md)
  :

  Summary method for `vpc_stats`

- [`print(`*`<doseprop_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/print.doseprop_stats.md)
  :

  Print method for `doseprop_stats`

- [`summary(`*`<doseprop_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.doseprop_stats.md)
  [`print(`*`<summary.doseprop_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.doseprop_stats.md)
  :

  Summary method for `doseprop_stats`

- [`print(`*`<forest_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/print.forest_stats.md)
  :

  Print method for `forest_stats`

- [`summary(`*`<forest_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.forest_stats.md)
  [`print(`*`<summary.forest_stats>`*`)`](https://ryancrass.github.io/pmxhelpr/reference/summary.forest_stats.md)
  :

  Summary method for `forest_stats`

## Datasets

Example datasets used in vignettes and worked examples.

- [`data_sad`](https://ryancrass.github.io/pmxhelpr/reference/data_sad.md)
  : Example NONMEM Analysis-Ready Dataset for PK/PD Modeling of a Single
  Ascending Dose Study
- [`data_sad_nca`](https://ryancrass.github.io/pmxhelpr/reference/data_sad_nca.md)
  : Example NCA Parameter Dataset Output from PKNCA
- [`data_sad_pkfit`](https://ryancrass.github.io/pmxhelpr/reference/data_sad_pkfit.md)
  : Example NONMEM Analysis-Ready Dataset for PK Modeling of a Single
  Ascending Dose Study
- [`data_sad_pkforest`](https://ryancrass.github.io/pmxhelpr/reference/data_sad_pkforest.md)
  : Example Replicate-Draws Dataset for Forest Plots of PK
  Test/Reference Comparisons
- [`data_sad_pkforest_sim`](https://ryancrass.github.io/pmxhelpr/reference/data_sad_pkforest_sim.md)
  : Example Replicate Simulation Output of PK Exposure Metrics Across
  Covariate Scenarios
