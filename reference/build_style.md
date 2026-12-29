# Internal helper: build a style_spec from preset defaults plus user overrides

Each `style_*()` preset supplies a named list of default `style_spec`
fields. Per-series map fields (`colors`, `fill`, `linetypes`, `alphas`,
`shapes`, `sizes`, `linewidths`) are merged entry-wise onto the defaults
so that a partial override (e.g., `colors = c(obs_point = "red")`) keeps
the other roles' default values; all other fields replace their default
wholesale. A per-series map may also be given as a palette `function(n)`
(e.g., `function(n) grDevices::hcl.colors(n, "Viridis")`), which
`ggstylekit` calls with the number of mapped groups. When either side of
a map is a palette, the two merge through
[`ggstylekit::with_defaults()`](https://rdrr.io/pkg/ggstylekit/man/with_defaults.html):
the named entries (the preset's role colors, or the user's pins over a
palette default such as
[`style_forest_pmforest()`](https://ryancrass.github.io/pmxhelpr/reference/style_forest_pmforest.md)'s)
are pinned on the palette, and every other group draws from it. A map
named in `level_maps` is keyed by data levels rather than roles (e.g.,
[`style_gof()`](https://ryancrass.github.io/pmxhelpr/reference/style_gof.md)'s
`OBS`/`DV`/`PRED`/`IPRED` colors), so a palette override replaces it
instead of being pinned over. The merged fields are passed to
[`ggstylekit::style_spec()`](https://rdrr.io/pkg/ggstylekit/man/style_spec.html).

## Usage

``` r
build_style(
  defaults,
  overrides = list(),
  level_maps = character(),
  call = rlang::caller_env()
)
```

## Arguments

- defaults:

  Named list of default `style_spec` arguments.

- overrides:

  Named list of user overrides (typically `list(...)`).

- level_maps:

  Per-series map fields whose defaults are keyed by data levels; a
  palette override replaces them wholesale.

- call:

  The call reported in the error.

## Value

A `ggstylekit_style_spec` object.
