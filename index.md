# pmxhelpr

The goal of pmxhelpr is to make pharmacometrics workflows more
standardized, efficient, and reproducible. This package provides helper
and wrapper functions for common steps in the modeling analysis
workflow, outside of model parameter estimation. Currently, workflows
cover key steps in exploratory data analysis, model evaluation, and
forest plot model applications.

## Documentation

Full narrative documentation, including worked examples for every
plotting workflow, lives on the [pmxhelpr
website](https://ryancrass.github.io/pmxhelpr/).

Start with the articles:

- [Getting Started with
  pmxhelpr](https://ryancrass.github.io/pmxhelpr/articles/getting-started.html)
- [Exploratory Analyses of PK and PK/PD
  Data](https://ryancrass.github.io/pmxhelpr/articles/eda-pk-pkpd-workflow.html)
- [Dose-Proportionality
  Workflow](https://ryancrass.github.io/pmxhelpr/articles/doseprop-workflow.html)
- [Goodness-of-Fit
  Diagnostics](https://ryancrass.github.io/pmxhelpr/articles/gof-diagnostics.html)
- [Visual Predictive Check
  Workflow](https://ryancrass.github.io/pmxhelpr/articles/vpc-workflow.html)
- [Forest Plot
  Workflow](https://ryancrass.github.io/pmxhelpr/articles/forest-workflow.html)
- [Plot Styling and
  Aesthetics](https://ryancrass.github.io/pmxhelpr/articles/plot-styling.html)

## Installation

pmxhelpr and its styling dependency `ggstylekit` are distributed through
the PRISM package repository rather than CRAN. Each release of each
package has its own PRISM repository, so declare both alongside a CRAN
mirror for the remaining dependencies.

The recommended way to install pmxhelpr is with
[rv](https://github.com/A2-ai/rv). Add the two PRISM repositories and
pmxhelpr to your project’s `rproject.toml`, then run `rv sync`:

``` toml
repositories = [
    { alias = "CRAN", url = "https://packagemanager.posit.co/cran/latest" },
    { alias = "pmxhelpr", url = "https://prism.dev.a2-ai.cloud/rpkgs/pmxhelpr/0.9.0/" },
    { alias = "ggstylekit", url = "https://prism.dev.a2-ai.cloud/rpkgs/ggstylekit/0.5.0/" }
]

dependencies = [
    "pmxhelpr"
]
```

Alternatively, install from the same repositories with
[`install.packages()`](https://rdrr.io/r/utils/install.packages.html):

``` r

install.packages("pmxhelpr",
                 repos = c("https://prism.dev.a2-ai.cloud/rpkgs/pmxhelpr/0.9.0",
                           "https://prism.dev.a2-ai.cloud/rpkgs/ggstylekit/0.5.0",
                           getOption("repos")))
```

To install a development version or another [tagged
release](https://github.com/ryancrass/pmxhelpr/releases) from GitHub,
install `ggstylekit` from PRISM first, then use `devtools`:

``` r

# install.packages("devtools")
install.packages("ggstylekit",
                 repos = c("https://prism.dev.a2-ai.cloud/rpkgs/ggstylekit/0.5.0",
                           getOption("repos")))
devtools::install_github("ryancrass/pmxhelpr@v0.9.0")
```

The README examples use a package from `Suggests` that isn’t installed
automatically:

``` r

install.packages("patchwork")
```

## Function Naming Conventions

Exported functions follow a `ReturnType_Purpose` naming convention where
the prefix indicates what the function returns:

- `plot_*` — returns a `ggplot` object
- `df_*` — returns a `data.frame`, or a `pmx_stats` container (`$stats`,
  `$obs`, `$config`) for the stats functions
- `var_*` — returns a vector (vectorized helpers for use inside
  `mutate`)
- `style_*` — returns a
  [`ggstylekit::style_spec`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html)
  (plot-family style preset)

### Exploratory Data Analysis

- Longitudinal PK and PK/PD Analysis:
  - [`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md)
    — dependent variable versus time (e.g., concentration-time profiles)
  - [`plot_dvconc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvconc.md)
    — dependent variable versus a continuous independent variable (e.g.,
    response vs concentration)
- Dose Proportionality:
  - [`df_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/df_doseprop.md)
    — log-log regression parameters for multiple exposure metrics versus
    dose
  - [`plot_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/plot_doseprop.md)
    — log-log regression plots of exposure metric(s) versus dose

### Model Evaluation

- Overlay Goodness-of-Fit Diagnostics:
  - [`plot_gof()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof.md)
    — observed, population-, and individual-predicted values overlaid
    versus time
- Visual Predictive Check (VPC):
  - [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)
    — simulated replicates of an input dataset via `mrgsolve`
  - [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md)
    — VPC summary statistics
  - [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md)
    — VPC plot for continuous data, binned by nominal time or time
    interval (`bin_breaks`)
  - [`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md)
    — VPC plot for censored (BLQ-proportion) data, binned by nominal
    time or time interval (`bin_breaks`)
  - [`bins_kmeans()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
    [`bins_quantile()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md),
    [`bins_equal()`](https://ryancrass.github.io/pmxhelpr/reference/bins_kmeans.md)
    — interval-binning functions for `bin_breaks`
  - [`plot_vpc_legend()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_legend.md)
    — legend for a VPC plot

### Model Application

- Forest Plots:
  - [`df_forest_preprocess()`](https://ryancrass.github.io/pmxhelpr/reference/df_forest_preprocess.md)
    — reshape replicate simulation output for calculation of forest plot
    summary statistics
  - [`df_forest()`](https://ryancrass.github.io/pmxhelpr/reference/df_forest.md)
    — forest plot summary statistics
  - [`plot_forest()`](https://ryancrass.github.io/pmxhelpr/reference/plot_forest.md)
    — forest plot of covariate impact

### Styling

Plot aesthetics are controlled with `ggstylekit`. Each plot function has
a corresponding `style_*()` preset that returns a
[`ggstylekit::style_spec()`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html)
pre-filled with the plot family defaults:

- [`style_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/style_dvtime.md),
  [`style_dvconc()`](https://ryancrass.github.io/pmxhelpr/reference/style_dvconc.md),
  [`style_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/style_doseprop.md),
  [`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md),
  [`style_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/style_vpc.md),
  [`style_forest()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest.md)
  — pass one to the `style` argument of the matching plot function
- [`plot_vpc_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_shown.md)
  /
  [`plot_gof_shown()`](https://ryancrass.github.io/pmxhelpr/reference/plot_gof_shown.md)
  — control which VPC / GOF layers are visible via the `shown` argument
- [`breaks_time()`](https://ryancrass.github.io/pmxhelpr/reference/breaks_time.md)
  — natural time-unit axis breaks (used by default on time-axis plots
  via `time_unit`)

Styling is based on *maps* for plot aesthetics (`colors`, `shapes`,
`sizes`, `linetypes`, `linewidths`, `alphas`), which are keyed by
*roles* in the output plot (e.g., `obs_point`, `cent_line`,
`cent_errorbar`, `ref_line`, `loq_line`). Only the *roles* specified
override the defaults.

Finished plots can be adjusted after the fact with
[`restyle_plot()`](https://rdrr.io/pkg/ggstylekit/man/restyle_plot.html),
and additional variables can be surfaced with
[`reveal()`](https://rdrr.io/pkg/ggstylekit/man/reveal.html). Labels can
be placed with
[`place_text()`](https://rdrr.io/pkg/ggstylekit/man/place_text.html)
([`show_layer_ids()`](https://rdrr.io/pkg/ggstylekit/man/show_layer_ids.html)
/
[`show_subplot_ids()`](https://rdrr.io/pkg/ggstylekit/man/show_subplot_ids.html)),
and legends are described with
[`legend_spec()`](https://rdrr.io/pkg/ggstylekit/man/legend_spec.html).
Styled plots are combined with
[`combine_styled_plots()`](https://rdrr.io/pkg/ggstylekit/man/combine_styled_plots.html).

### S3 Class System

`pmxhelpr` returns class-tagged objects for stats outputs, with
predicates and
[`print()`](https://rdrr.io/r/base/print.html)/[`summary()`](https://rdrr.io/r/base/summary.html)
methods for interactive inspection and programmatic validation.

- Stats classes —
  [`df_vpcstats()`](https://ryancrass.github.io/pmxhelpr/reference/df_vpcstats.md),
  [`df_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/df_doseprop.md),
  and
  [`df_forest()`](https://ryancrass.github.io/pmxhelpr/reference/df_forest.md)
  return `pmx_stats` containers of class `vpc_stats`, `doseprop_stats`,
  and `forest_stats` (`stats`, `obs`, and `config` slots). Each carries
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html), and
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) methods
  plus a predicate
  ([`is_vpc_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_vpc_stats.md),
  [`is_doseprop_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_doseprop_stats.md),
  [`is_forest_stats()`](https://ryancrass.github.io/pmxhelpr/reference/is_forest_stats.md)).
- Dual-mode plotting —
  [`plot_vpc_cont()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cont.md),
  [`plot_vpc_cens()`](https://ryancrass.github.io/pmxhelpr/reference/plot_vpc_cens.md),
  [`plot_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/plot_doseprop.md),
  and
  [`plot_forest()`](https://ryancrass.github.io/pmxhelpr/reference/plot_forest.md)
  accept either raw input data or a precomputed stats object. The
  precomputed path skips the summarization / regression refit, enabling
  compute-once / replot-many workflows (e.g., flipping
  `pcvpc = TRUE/FALSE`, varying `style`, trying different
  `min_bin_count`, or switching the forest `metric` / `ref_layout`). The
  lower-level renderers
  [`plot_build_vpc()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_vpc.md)
  /
  [`plot_build_doseprop()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_doseprop.md)
  /
  [`plot_build_forest()`](https://ryancrass.github.io/pmxhelpr/reference/plot_build_forest.md)
  are exported for custom workflows that produce class-compatible
  objects outside `pmxhelpr`.

`pmxhelpr` returns a class-tagged object for VPC plot outputs to warn
users via the `+.pmx_vpc_plot` method when `facet_*()` layers are added
outside the returned object, directing users to the correct
stratification method using the `strat_var` argument.

See the [Plot Styling and
Aesthetics](https://ryancrass.github.io/pmxhelpr/articles/plot-styling.html)
and
[VPC](https://ryancrass.github.io/pmxhelpr/articles/vpc-workflow.html) /
[Dose-Proportionality](https://ryancrass.github.io/pmxhelpr/articles/doseprop-workflow.html)
/ [Forest
Plot](https://ryancrass.github.io/pmxhelpr/articles/forest-workflow.html)
workflow articles for worked examples.

### Vectorized Helpers

- [`var_addn()`](https://ryancrass.github.io/pmxhelpr/reference/var_addn.md)
  — factor labels with counts of unique identifiers per group
- [`var_predcorr()`](https://ryancrass.github.io/pmxhelpr/reference/var_predcorr.md)
  — prediction-corrected values
- [`var_dosenorm()`](https://ryancrass.github.io/pmxhelpr/reference/var_dosenorm.md)
  — dose-normalized values

### `mrgsolve` Wrappers

- [`model_mread_load()`](https://ryancrass.github.io/pmxhelpr/reference/model_mread_load.md)
  — reads internal package model files returning an `mrgmod` object
- [`df_mrgsim_replicate()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_replicate.md)
  — replicates input data via simulation returning a `data.frame`
- [`df_mrgsim_addpred()`](https://ryancrass.github.io/pmxhelpr/reference/df_mrgsim_addpred.md)
  — adds population model predictions (PRED) to the returned
  `data.frame`

### Internal Datasets

- `data_sad` — single ascending dose (SAD) study with parallel food
  effect cohort formatted for NLME modeling
- `data_sad_nca` — PK parameters derived using non-compartmental
  analysis (NCA)
- `data_sad_pkfit` — `data_sad` with individual (IPRED) and population
  (PRED) PK model predictions
- `data_sad_pkforest_sim` — `data_sad` PK model replicate simulation
  output: exposure metrics across covariate scenarios, one row per
  scenario per replicate
- `data_sad_pkforest` — long-format replicates of absolute and
  test/reference ratio exposure metrics for a forest plot

**Note on bundled data.** `data_sad` and `data_sad_pkfit` use `ODV`
(original DV), to note that it is provided in original units from the
source data. Functions like
[`plot_dvtime()`](https://ryancrass.github.io/pmxhelpr/reference/plot_dvtime.md)
default `dv_var = DV` to match the standard NONMEM convention. When
running examples on the bundled data, one may derive a variable `DV` or
pass the argument `dv_var = "ODV"` (as below).

## Example Exploratory Data Analysis Workflow

This is a basic example which illustrates a simple exploratory data
analysis workflow using pmxhelpr:

``` r

library(pmxhelpr)
library(dplyr)
library(ggplot2)

#Read internal analysis-ready dataset for an example Phase 1 study
glimpse(data_sad)

#Pre-process data for plotting
data <- data_sad %>%
  mutate(Food = ifelse(FOOD == 1, "Fed", "Fasted"),
         DoseFood = paste(DOSE,"mg x1", Food),
         Regimen = var_addn(DoseFood, ID))

#Plot drug concentration-time
plot_dvtime(data = filter(data, CMT == 2), dv_var = "ODV", cent = "mean_sdl",
            col_var = "Regimen", log_y = TRUE, show_obs = FALSE) +
  labs(y = "Concentration (ng/mL)")

#Plot response versus concentration
plot_dvconc(data = filter(data, CMT == 3), dv_var = "CFB", ref = 0,
            col_var = "Regimen", loess = TRUE, linear = TRUE) +
  labs(y = "Response (% Change)")

#Assess dose proportionality in the fasted state
glimpse(data_sad_nca)
data_sad_nca_part1 <- filter(data_sad_nca, PART == "Part 1-SAD")

#Tabulated dose-proportionality
table <- df_doseprop(data_sad_nca_part1, metrics = c("aucinf.obs", "cmax"))
table

#Visualize dose-proportionality
plot_doseprop(table)
plot_doseprop(data_sad_nca_part1, metrics = c("aucinf.obs", "cmax"))
```

## Example Population Overlay Goodness-of-Fit Plot Workflow

This is a basic example which illustrates a simple model diagnostic
workflow using pmxhelpr:

``` r

library(pmxhelpr)
library(dplyr)
library(ggplot2)
library(mrgsolve)
library(patchwork)
library(withr)

##Pre-process Data for Plotting
data <- data_sad_pkfit %>%
  mutate(Food = ifelse(FOOD == 1, "Fed", "Fasted"),
         DoseFood = paste(DOSE,"mg x1", Food),
         Regimen = var_addn(DoseFood, ID))

##Generate Population Overlay Goodness-of-fit Fit Plots by Food Status
plot_gof(data = data, dv_var = "ODV", dosenorm = TRUE) +
  facet_wrap(~Food) +
  labs(y = "Dose-normalized Conc. (ng/mL/mg)")

plot_gof(data = data, dv_var = "ODV", log_y = TRUE) +
  facet_wrap(~Regimen) +
  labs(y = "Concentration (ng/mL)")
```

## Example Visual Predictive Check Analysis Workflow

This is a basic example which illustrates a simple VPC workflow using
pmxhelpr:

``` r

library(pmxhelpr)
library(dplyr)
library(ggplot2)
library(mrgsolve)
library(patchwork)
library(withr)

#Read internal mrgsolve model file
model <- model_mread_load("pkmodel")

#Process Data
data <- data_sad %>% 
  filter(CMT %in% c(1, 2)) %>% 
  mutate(Food = ifelse(FOOD == 1, "Fed", "Fasted")) %>% 
  mutate(Food = var_addn(Food, ID))

#Simulated replicates of the dataset using mrgsim
  #The input `dv_var` is preserved in the output as `OBSDV` (observed) and the
  #simulated values are written to `SIMDV`. These are the default inputs to
  #`plot_vpc_cont()`.
  #Pass any input columns you want carried to the output via `carry_out`
  #(numeric) and `recover` (character / factor), which flow through to
  #`mrgsolve::mrgsim_df()`.
simout <- df_mrgsim_replicate(data = data, model = model, replicates = 100,
                              dv_var = "ODV",
                              carry_out = c("DOSE", "FOOD", "BLQ", "LLOQ"),
                              recover  = c("PART", "Food"))
glimpse(simout)

#Plot output in a Censored Visual Predictive Check (VPC)

plot_obj_cens <- plot_vpc_cens(
  data = simout,
  strat_var = "DOSE"
) +
labs(y = "Proportion BLQ", x = "Time (hours)")

plot_obj_cens

#Add Legend
shown_cens <- plot_vpc_shown(obs_pi_line = FALSE, sim_pi_ci = FALSE, obs_point = FALSE)
plot_obj_cens_leg <- plot_vpc_legend(shown = shown_cens, type = "cens")
plot_obj_cens_leg

plot_obj_cens_wleg <- plot_obj_cens + plot_obj_cens_leg + plot_layout(heights = c(2,1))
plot_obj_cens_wleg

#Plot output in a Prediction-corrected Visual Predictive Check (VPC)
  #Exact nominal time bins present in data_sad ("NTIME") are used to plot summary statistics
  #Actual time ("TIME") is used to plot observed data points (prediction-corrected if pcvpc=TRUE)


plot_obj_food <- plot_vpc_cont(
  data = simout, 
  strat_var = "Food",
  pcvpc = TRUE
) + 
 scale_y_log10(guide = "axis_logticks") +
 labs(y = "Pred-corrected Conc. (ng/mL)", x = "Time (hours)")

plot_obj_food

#Add Legend
plot_obj_leg <- plot_vpc_legend()
plot_obj_leg

plot_obj_food_wleg <- plot_obj_food + plot_obj_leg + plot_layout(heights = c(2,1))
plot_obj_food_wleg
```

## Example Forest Plot Workflow

This is a basic example which illustrates a forest plot workflow using
pmxhelpr:

``` r

library(pmxhelpr)
library(dplyr)
library(ggplot2)

#Read View Internal Datasets
glimpse(data_sad_pkforest)

#Generate the summary dataset using df_forest()
forest_obj <- df_forest(data_sad_pkforest, 
                        cov_level_ref = c(FOOD = "Fasted", WTBL = "70 kg"))

#Consume the summary dataset to generate the Forest Plot using plot_forest()
plot_forest(forest_obj, 
            metric = "AUCRATIO",
            ref_band = c(0.8, 1.25)) +
  scale_x_log10(limits = c(0.5, 5), 
            breaks = c(0.5, 0.8, 1, 1.25, 2, 3, 4, 5)) +
  labs(subtitle = "Ratio (90% CI)")
```
