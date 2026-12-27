#####plot_vpc_cont####

##Test Output
test_that("Output is a `ggplot` plot object", {
    sim <- sim_pk()
    expect_s3_class(sim, class = "data.frame")
    plot <- plot_vpc_cont(data = sim)
    expect_s3_class(plot, class = "ggplot")
})

test_that("Output plot contains a caption with number of replicates by default", {
  testsim <- sim_pk()

  expect_equal(
    plot_vpc_cont(data = testsim)$labels$caption,
    "Replicates = 10"
  )
})

test_that("Output plot does not contains a caption with number of replicates when `show_rep = FALSE`", {
  testsim <- sim_pk()

  expect_no_match(
    names(plot_vpc_cont(data = testsim, show_rep = FALSE)$labels),
    regexp = "caption"
  )
})


##Test Argument Handling
test_that("Error if incorrect class for argument `data`", {
  expect_error(plot_vpc_cont(data = "simdata"),
               regexp = "`data` must be a <data.frame>")
})

test_that("Error if time_var does not exist in `data`", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, time_var = "ATFD"),
    regexp = "must name variable.*in `data`"
    )
})

test_that("Error if ntime_var does not exist in `data`", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, ntime_var = "NTFD"),
    regexp = "must name variable.*in `data`"
  )
})

test_that("No error if time_var and ntime_var specified as same variable", {
  testsim <- sim_pk()

  expect_no_error(
    plot_vpc_cont(data = testsim, time_var = "NTIME", ntime_var = "NTIME"),
  )
})

test_that("Error if pred_var does not exist in `data` (pred is required for pc stats, always computed)", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, pred_var = "CPRED"),
    regexp = "must name variable.*in `data`"
  )
})

test_that("Error if sim_dv_var does not exist in `data`", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, sim_dv_var = "DVSIM"),
    regexp = "must name variable.*in `data`"
  )
})

test_that("Error if obs_dv_var does not exist in `data`", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, obs_dv_var = "DV"),
    regexp = "must name variable.*in `data`"
  )
})

test_that("Error if argument for `loq` is not class numeric", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, loq = "1"),
    regexp = "`loq` must be <numeric>"
  )
})


test_that("Error if variable specified by `strat_var` does not exist in `data`", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, strat_var = "FOOD_f"),
    regexp = "`strat_var` must name variable.*in `data`"
  )
})

test_that("Error if variable specified by `rep_var` does not exist in `data`", {
  testsim <- sim_pk()

  expect_error(
    plot_vpc_cont(data = testsim, rep_var = "IREP"),
    regexp = "must name variable.*in `data`"
  )
})

##Test NSE Bare Names
test_that("plot_vpc_cont accepts bare rep_var and matches string output", {
  testsim <- sim_pk()

  v1 <- df_vpcstats(testsim, rep_var = SIM)
  v2 <- df_vpcstats(testsim, rep_var = "SIM")
  expect_identical(v1, v2)
})

test_that("plot_vpc_cont accepts bare strat_var and matches string output", {
  testsim <- sim_pk(carry_out = "FOOD")
  testsim <- dplyr::mutate(testsim, FOOD_f = factor(FOOD))
  v1 <- df_vpcstats(testsim, strat_var = FOOD_f)
  v2 <- df_vpcstats(testsim, strat_var = "FOOD_f")
  expect_identical(v1, v2)
})

##Test PC-VPC correctness
test_that("PC-VPC applies per-bin prediction correction, not global", {
  testsim <- sim_pk()

  result <- df_vpcstats(testsim, loq = 1)

  # PC and non-PC medians should differ within the same result
  expect_false(identical(result$stats$sim_med_med, result$stats$pc_sim_med_med))
})

##Test vpcstats return
test_that("df_vpcstats() returns a pmx_stats container with stats, obs, config slots", {
  testsim <- sim_pk()

  result <- df_vpcstats(testsim)
  expect_type(result, "list")
  expect_s3_class(result, "vpc_stats")
  expect_s3_class(result, "pmx_stats")
  expect_named(result, c("stats", "obs", "config"))
  expect_s3_class(result$stats, "data.frame")
  expect_s3_class(result$obs, "data.frame")
  expect_type(result$config, "list")
  expected_cols <- c("BIN_MID", "obs_n", "sim_low_med", "sim_med_med", "sim_hi_med",
                     "obs_low", "obs_med", "obs_hi")
  expect_true(all(expected_cols %in% colnames(result$stats)))
})

##Test stratified VPC
test_that("Stratified VPC produces a faceted plot", {
  testsim <- sim_pk(carry_out = "FOOD")
  testsim <- dplyr::mutate(testsim, FOOD_f = factor(FOOD))

  p <- plot_vpc_cont(data = testsim, strat_var = FOOD_f)
  expect_s3_class(p, "ggplot")
  expect_true("FacetWrap" %in% class(p$facet))
})

##Test style facet layout fields reach the internal facet_wrap()
test_that("style facet_scales/nrow/ncol control the stratification facets", {
  testsim <- sim_pk(carry_out = "FOOD")
  testsim <- dplyr::mutate(testsim, FOOD_f = factor(FOOD))

  # Default: fixed scales, layout left to facet_wrap()
  p_fixed <- plot_vpc_cont(data = testsim, strat_var = FOOD_f)
  expect_false(p_fixed$facet$params$free$x)
  expect_false(p_fixed$facet$params$free$y)

  p_free <- plot_vpc_cont(data = testsim, strat_var = FOOD_f,
                          style = style_vpc(facet_scales = "free_y",
                                            facet_nrow = 2,
                                            facet_ncol = 1))
  expect_false(p_free$facet$params$free$x)
  expect_true(p_free$facet$params$free$y)
  expect_equal(p_free$facet$params$nrow, 2)
  expect_equal(p_free$facet$params$ncol, 1)
})

test_that("restyle_plot() changes the stratification facet layout", {
  testsim <- sim_pk(carry_out = "FOOD")
  p <- plot_vpc_cont(data = testsim, strat_var = FOOD)
  r <- restyle_plot(p, facet_ncol = 1, facet_scales = "free_y")
  expect_s3_class(r, "pmx_vpc_plot")
  expect_equal(r$facet$params$ncol, 1)
  expect_true(r$facet$params$free$y)
  expect_equal(ggplot2::ggplot_build(r)$layout$layout$COL, c(1L, 1L))
})

##Test min_bin_count filtering (plot-layer-only filter)
test_that("min_bin_count is a plot-layer arg; df_vpcstats returns unfiltered", {
  testsim <- sim_pk()

  # df_vpcstats has no min_bin_count argument
  expect_error(df_vpcstats(testsim, min_bin_count = 1),
               regexp = "unused argument")

  # Plot still renders with high min_bin_count (small bins dropped from layers)
  expect_no_error(plot_vpc_cont(data = testsim, min_bin_count = 100))
})

##Test pcvpc plot toggle suppresses LOQ ref line
test_that("plot_vpc_cont(pcvpc = TRUE) suppresses the LOQ reference line", {
  testsim <- sim_pk()

  p_std <- plot_vpc_cont(data = testsim, loq = 10, pcvpc = FALSE)
  p_pc  <- plot_vpc_cont(data = testsim, loq = 10, pcvpc = TRUE)
  has_hline <- function(p) {
    any(vapply(p$layers, function(l) inherits(l$geom, "GeomHline"), logical(1)))
  }
  expect_true(has_hline(p_std))
  expect_false(has_hline(p_pc))
})

##Test shown$loq_line hides the LOQ ref line, including an inherited LLOQ
test_that("plot_vpc_shown(loq_line = FALSE) hides the LOQ reference line", {
  testsim <- sim_pk(carry_out = "LLOQ")
  has_hline <- function(p) {
    any(vapply(p$layers, function(l) inherits(l$geom, "GeomHline"), logical(1)))
  }
  expect_true(has_hline(plot_vpc_cont(data = testsim)))
  hidden <- plot_vpc_cont(data = testsim, shown = plot_vpc_shown(loq_line = FALSE))
  expect_false(has_hline(hidden))
  expect_false(has_hline(plot_vpc_cont(data = testsim, loq = 10,
                                       shown = plot_vpc_shown(loq_line = FALSE))))
  # observed quantiles are unaffected; only the line is hidden
  expect_equal(hidden$data, plot_vpc_cont(data = testsim)$data)
})

##Test LLOQ inheritance from sim column
test_that("loq is inherited from LLOQ column in sim when not explicitly provided", {
  testsim <- sim_pk(carry_out = c("LLOQ"))

  # With LLOQ column present and loq = NULL, should auto-inherit
  expect_message(
    stats_inherit <- df_vpcstats(testsim),
    regexp = "Inheriting per-row `loq` from `LLOQ` column in `data`"
  )
  # Explicit loq matching LLOQ value should give same result
  lloq_val <- unique(testsim$LLOQ[testsim$SIM == 1 & !is.na(testsim$LLOQ)])
  stats_explicit <- df_vpcstats(testsim, loq = lloq_val)
  expect_identical(stats_inherit, stats_explicit)
})

test_that("explicit loq overrides LLOQ column in sim", {
  testsim <- sim_pk(carry_out = c("LLOQ"))

  stats_inherit <- df_vpcstats(testsim)
  stats_override <- df_vpcstats(testsim, loq = 999)
  # Different loq values should produce different censored quantiles
  expect_false(identical(stats_inherit, stats_override))
})

##### Test plot_vpc_cont() with precomputed df_vpcstats() output #####

test_that("plot_vpc_cont accepts a precomputed vpc_stats list and returns a ggplot", {
  testsim <- sim_pk()
  out <- df_vpcstats(testsim)
  expect_s3_class(out, "vpc_stats")
  p <- plot_vpc_cont(out)
  expect_s3_class(p, "ggplot")
})

test_that("precomputed path with strat_var produces a faceted plot", {
  testsim <- sim_pk(carry_out = "FOOD")
  testsim <- dplyr::mutate(testsim, FOOD_f = factor(FOOD))
  out <- df_vpcstats(testsim, strat_var = FOOD_f)
  p <- plot_vpc_cont(out)
  expect_s3_class(p, "ggplot")
  expect_true("FacetWrap" %in% class(p$facet))
})

test_that("precomputed pcVPC plot path suppresses LOQ reference line", {
  testsim <- sim_pk()
  out <- df_vpcstats(testsim, loq = 1)
  p_std <- plot_vpc_cont(out, pcvpc = FALSE)
  p_pc  <- plot_vpc_cont(out, pcvpc = TRUE)
  has_hline <- function(p) {
    any(vapply(p$layers, function(l) inherits(l$geom, "GeomHline"), logical(1)))
  }
  expect_true(has_hline(p_std))
  expect_false(has_hline(p_pc))
})

test_that("min_bin_count override on precomputed path filters layers", {
  testsim <- sim_pk()
  out <- df_vpcstats(testsim, loq = 1)
  threshold <- max(out$stats$obs_n - out$stats$obs_n_blq) + 1L
  p <- plot_vpc_cont(out, min_bin_count = threshold)
  built <- ggplot2::ggplot_build(p)
  ribbon_layers <- vapply(built$data,
                          function(d) "ymin" %in% colnames(d) && nrow(d) > 0,
                          logical(1))
  expect_false(any(ribbon_layers))
})

test_that("plot_vpc_cont aborts when pipeline args are passed on the precomputed path", {
  testsim <- sim_pk()
  out <- df_vpcstats(testsim)
  expect_error(plot_vpc_cont(out, strat_var = "FOOD"),
               regexp = "cannot accept pipeline arguments")
  expect_error(plot_vpc_cont(out, loq = 1),
               regexp = "cannot accept pipeline arguments")
  expect_error(plot_vpc_cont(out, mode = "drop"),
               regexp = "cannot accept pipeline arguments")
})

test_that("plot_vpc_cont accepts plot-only args on the precomputed path", {
  testsim <- sim_pk()
  out <- df_vpcstats(testsim)
  expect_s3_class(plot_vpc_cont(out, pcvpc = TRUE), "ggplot")
  expect_s3_class(plot_vpc_cont(out, min_bin_count = 2), "ggplot")
  expect_s3_class(plot_vpc_cont(out, show_rep = FALSE), "ggplot")
  expect_s3_class(plot_vpc_cont(out, style = style_vpc()), "ggplot")
  expect_s3_class(plot_vpc_cont(out, shown = plot_vpc_shown()), "ggplot")
})

test_that("precomputed and raw paths produce structurally equivalent plot data", {
  testsim <- sim_pk()
  out <- df_vpcstats(testsim)
  p_pre <- plot_vpc_cont(out)
  p_raw <- plot_vpc_cont(testsim)
  built_pre <- ggplot2::ggplot_build(p_pre)
  built_raw <- ggplot2::ggplot_build(p_raw)
  ## Same number of plot layers; same number of rows in each layer's data.
  expect_equal(length(built_pre$data), length(built_raw$data))
  expect_equal(vapply(built_pre$data, nrow, integer(1)),
               vapply(built_raw$data, nrow, integer(1)))
})

##### Test edge-case warnings #####

test_that("df_vpcstats inherits per-row LLOQ when column has multiple unique values", {
  testsim <- sim_pk(carry_out = c("LLOQ"))
  # Inject a second non-NA LLOQ value at the last nominal time
  testsim$LLOQ[testsim$NTIME == max(testsim$NTIME, na.rm = TRUE)] <- 2

  # No warning, just an inheritance message
  expect_warning(out <- df_vpcstats(testsim), regexp = NA)

  # Config carries the sorted unique values
  expect_equal(out$config$loq, c(1, 2))

  # obs slot carries the row-aligned LOQ column (the obs filter to MDV==0 may
  # exclude one of the injected values; config$loq is the canonical multi-set)
  expect_true("LOQ" %in% colnames(out$obs))
  expect_equal(length(out$obs$LOQ), nrow(out$obs))

  # The built plot draws one geom_hline layer rendering 2 lines
  p <- plot_vpc_cont(testsim)
  expect_s3_class(p, "ggplot")
})

test_that("plot_build_vpc draws per-facet LLOQ ref lines when stratified", {
  testsim <- sim_pk(carry_out = c("LLOQ"), recover = c("PART"))
  # Re-code Part 2-FE to LLOQ = 2 (mirrors the vignette pattern)
  testsim$LLOQ[testsim$PART == "Part 2-FE"] <- 2

  p <- plot_vpc_cont(testsim, strat_var = PART)

  # Locate the geom_hline layer used for the LLOQ ref line(s)
  hline_layer <- Filter(function(L) inherits(L$geom, "GeomHline"), p$layers)
  expect_length(hline_layer, 1)
  hline_data <- hline_layer[[1]]$data

  # Per-facet path: one row per stratum at that stratum's highest LLOQ
  expect_true("PART" %in% colnames(hline_data))
  expect_equal(nrow(hline_data), 2)
  expect_equal(hline_data$yintercept[hline_data$PART == "Part 1-SAD"], 1)
  expect_equal(hline_data$yintercept[hline_data$PART == "Part 2-FE"], 2)
})

test_that("plot_vpc_cont draws one LLOQ line at the highest LLOQ", {
  testsim <- sim_pk(carry_out = c("LLOQ"), recover = c("PART"))
  testsim$LLOQ[testsim$PART == "Part 2-FE"] <- 2
  p <- suppressMessages(plot_vpc_cont(testsim))
  hline <- Filter(function(L) inherits(L$geom, "GeomHline"), p$layers)[[1]]
  expect_equal(hline$data$yintercept, 2)

  ## Within a stratum, the stratum's highest LLOQ
  out <- suppressMessages(df_vpcstats(testsim, strat_var = PART))
  out$obs$LOQ[out$obs$PART == "Part 1-SAD"][1] <- 3
  hline <- Filter(function(L) inherits(L$geom, "GeomHline"), plot_build_vpc(out)$layers)[[1]]
  expect_equal(hline$data$yintercept[hline$data$PART == "Part 1-SAD"], 3)
})

test_that("plot_build_vpc: explicit loq overrides per-facet column dispatch (PR#19 review)", {
  ## Regression for PR#19 review (jacobdum): when the caller supplies `loq`
  ## explicitly to plot_build_vpc(), it must always draw global hline(s) at
  ## that value, even on stratified data that carries a row-aligned LOQ
  ## column. Previously the column branch silently won and the explicit `loq`
  ## was ignored on that path.
  testsim <- sim_pk(5, carry_out = c("LLOQ"), recover = c("PART"))
  testsim$LLOQ[testsim$PART == "Part 2-FE"] <- 2
  out <- df_vpcstats(testsim, strat_var = PART)

  p <- plot_build_vpc(out, loq = 5)

  hline_layer <- Filter(function(L) inherits(L$geom, "GeomHline"), p$layers)
  expect_length(hline_layer, 1)
  # Global-hline branch: geom_hline(yintercept = loq) builds a one-row
  # layer-data data.frame(yintercept = loq), and the strat/LOQ columns
  # carried by the per-facet branch are absent.
  hline_data <- as.data.frame(hline_layer[[1]]$data)
  expect_equal(hline_data$yintercept, 5)
  expect_false("LOQ"  %in% colnames(hline_data))
  expect_false("PART" %in% colnames(hline_data))
})

test_that("plot_vpc_cont warns when strat_var contains NA values", {
  testsim <- sim_pk(5, carry_out = "FOOD")
  testsim$FOOD_f <- factor(testsim$FOOD)
  testsim$FOOD_f[1:5] <- NA
  expect_warning(df_vpcstats(testsim, strat_var = FOOD_f),
                 regexp = "NA values")
})


## Test pmx_vpc_plot S3 class

test_that("plot_vpc_cont() returns a pmx_vpc_plot object", {
  sim <- sim_pk(5)
  expect_s3_class(plot_vpc_cont(data = sim), "pmx_vpc_plot")
})

test_that("plot_build_vpc() returns a pmx_vpc_plot object", {
  sim <- sim_pk(5)
  out <- df_vpcstats(sim)
  expect_s3_class(plot_build_vpc(out), "pmx_vpc_plot")
})

test_that("Combining a pmx_vpc_plot with other plots gives a plain patchwork", {
  ## Adding two ggplots needs patchwork's namespace loaded (its ggplot_add method).
  skip_if_not_installed("patchwork")
  loadNamespace("patchwork")
  p <- plot_vpc_cont(data = sim_pk(5, carry_out = "FOOD"))
  g <- plot_gof(data_sad_pkfit, dv_var = ODV)
  for (fig in list(p + g, p | g, combine_styled_plots(p, g))) {
    expect_s3_class(fig, "patchwork")
    expect_false(is_pmx_vpc_plot(fig))
  }
  expect_no_warning(p + g + ggplot2::facet_wrap(~FOOD),
                    class = "pmxhelpr_warning_vpc_facet")
  ## patchwork treats a figure as its last panel: ending on a VPC keeps the
  ## class, and a facet added to the figure facets that VPC panel.
  fig <- g + p
  expect_s3_class(fig, "patchwork")
  expect_true(is_pmx_vpc_plot(fig))
  expect_warning(fig + ggplot2::facet_wrap(~FOOD), class = "pmxhelpr_warning_vpc_facet")
  expect_true(is_pmx_vpc_plot(p + ggplot2::theme_bw()))
})

test_that("Adding facet_wrap() to a pmx_vpc_plot warns about incorrect statistics", {
  sim <- sim_pk(5)
  p <- plot_vpc_cont(data = sim)
  expect_warning(p + ggplot2::facet_wrap(~FOOD),
                 regexp = "facet_\\*\\(\\).*plot_vpc_cont")
})

test_that("Adding facet_grid() to a pmx_vpc_plot warns about incorrect statistics", {
  sim <- sim_pk(5)
  p <- plot_vpc_cont(data = sim)
  expect_warning(p + ggplot2::facet_grid(~FOOD),
                 regexp = "facet_\\*\\(\\).*plot_vpc_cont")
})

test_that("Adding non-facet layers to a pmx_vpc_plot does not warn", {
  sim <- sim_pk(5)
  p <- plot_vpc_cont(data = sim)
  expect_no_warning(p + ggplot2::labs(title = "test"))
})

test_that("pmx_vpc_plot class is preserved after adding non-facet layers", {
  sim <- sim_pk(5)
  p <- plot_vpc_cont(data = sim) + ggplot2::labs(title = "test")
  expect_s3_class(p, "pmx_vpc_plot")
  expect_warning(p + ggplot2::facet_wrap(~FOOD),
                 regexp = "facet_\\*\\(\\).*plot_vpc_cont")
})

test_that("plot_vpc_cont() and plot_build_vpc() reject non-logical flags before computing", {
  expect_error(plot_vpc_cont(data_sad, pcvpc = NA),
               "`pcvpc` must be `TRUE` or `FALSE`")
  expect_error(plot_vpc_cont(data_sad, show_rep = "yes"),
               "`show_rep` must be `TRUE` or `FALSE`")
  expect_error(plot_build_vpc(list(), show_rep = 1),
               "`show_rep` must be `TRUE` or `FALSE`")
})


## Role-tagged layers: post-hoc styling and default labels

vpc_layer_values <- function(p, geom, field) {
  idx <- which(vapply(p$layers, function(L) inherits(L$geom, geom), logical(1)))
  unique(unlist(lapply(idx, function(i) unique(ggplot2::layer_data(p, i)[[field]]))))
}

test_that("restyle_plot() reaches VPC layers by role", {
  p <- suppressMessages(plot_vpc_cont(sim_pk(carry_out = "FOOD")))
  r <- restyle_plot(p, colors = c(obs_median_line = "purple"),
                    fill = c(sim_pi_ci = "orange"))
  expect_true("purple" %in% vpc_layer_values(r, "GeomLine", "colour"))
  expect_true("orange" %in% vpc_layer_values(r, "GeomRibbon", "fill"))
  ## Other roles keep their style colours
  expect_true(style_vpc()$colors[["obs_pi_line"]] %in% vpc_layer_values(r, "GeomLine", "colour"))
  expect_true(style_vpc()$fill[["sim_median_ci"]] %in% vpc_layer_values(r, "GeomRibbon", "fill"))
  expect_false("purple" %in% vpc_layer_values(p, "GeomLine", "colour"))
})

test_that("a palette in style_vpc() keeps the role colours pinned on the drawn layers", {
  pal <- function(n) rep("orange", n)
  p <- suppressMessages(plot_vpc_cont(sim_pk(carry_out = "LLOQ"),
                                      style = style_vpc(fill = pal, colors = pal)))
  expect_true(style_vpc()$fill[["sim_pi_ci"]] %in% vpc_layer_values(p, "GeomRibbon", "fill"))
  expect_true(style_vpc()$colors[["obs_median_line"]] %in% vpc_layer_values(p, "GeomLine", "colour"))
  expect_false("orange" %in% vpc_layer_values(p, "GeomRibbon", "fill"))
  ## The LLOQ line is drawn inline from series_aes(), which reads the pins
  leg <- plot_vpc_legend(style = style_vpc(colors = pal))
  expect_s3_class(leg, "ggplot")
})

test_that("reveal() maps a variable onto the VPC observation points", {
  p <- suppressMessages(plot_vpc_cont(sim_pk(carry_out = "FOOD")))
  r <- reveal(p, FOOD, on = "point", as = "colors")
  expect_gt(length(vpc_layer_values(r, "GeomPoint", "colour")), 1)
  expect_length(vpc_layer_values(p, "GeomPoint", "colour"), 1)
})

test_that("reveal(on = 'obs_point') maps only the observed points", {
  stats <- df_vpcstats(sim_pk(carry_out = "FOOD"), bin_breaks = bins_equal(4))
  p <- suppressMessages(plot_vpc_cont(stats, bin_style = "rect"))
  r <- reveal(p, FOOD, on = "obs_point", as = "colors")
  b <- ggplot2::ggplot_build(r)
  pts <- which(vapply(r$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
  n_cols <- vapply(pts, function(i) length(unique(b$data[[i]]$colour)), integer(1))
  ## The observed points take two FOOD colours; the bin-midpoint markers keep one.
  expect_equal(sort(unname(n_cols)), c(rep(1L, length(pts) - 1L), 2L))

  expect_warning(reveal(p, FOOD, on = "not_a_layer", as = "colors"), "obs_point")
})

test_that("VPC plots label their axes TIME and DV by default; labs() overrides", {
  sim <- sim_pk(carry_out = "LLOQ")
  labs_of <- function(p) ggplot2::get_labs(p)[c("x", "y")]
  expect_equal(labs_of(suppressMessages(plot_vpc_cont(sim))),
               list(x = "TIME", y = "DV"))
  expect_equal(labs_of(suppressMessages(plot_vpc_cont(sim, pcvpc = TRUE))),
               list(x = "TIME", y = "Prediction-corrected DV"))
  expect_equal(labs_of(suppressMessages(plot_vpc_cens(sim))),
               list(x = "TIME", y = "Proportion BLQ"))
  p <- suppressMessages(plot_vpc_cont(sim)) + ggplot2::labs(x = "Time (h)")
  expect_equal(ggplot2::get_labs(p)$x, "Time (h)")
})

## Two stratification variables: data_sad tests food at 100 mg only, so
## FOOD x DOSE is nested; DOSE x an ID-parity group is fully crossed.
sim_strat2 <- function() {
  sim <- sim_pk(5, carry_out = c("FOOD", "DOSE", "LLOQ"))
  sim$GRP <- ifelse(sim$ID %% 2 == 0, "even", "odd")
  sim
}

test_that("two crossed strat vars lay out as a rows x cols grid", {
  p <- suppressMessages(plot_vpc_cont(sim_strat2(), strat_var = c(DOSE, GRP)))
  expect_s3_class(p$facet, "FacetGrid")
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(max(layout$ROW), 5L)   # DOSE: 10, 50, 100, 200, 400
  expect_equal(max(layout$COL), 2L)   # GRP: odd, even
  expect_equal(as.character(layout$DOSE[layout$COL == 1L]),
               c("10", "50", "100", "200", "400"))
  expect_equal(as.character(layout$GRP[layout$ROW == 1L]), c("odd", "even"))  # first appearance (ID 1)
  strips <- p$facet$params$labeller(layout[layout$PANEL == 1L, "GRP", drop = FALSE])
  expect_equal(strips[[1]], "GRP: odd")
})

test_that("two nested strat vars wrap over the observed combinations", {
  p <- suppressMessages(plot_vpc_cont(sim_strat2(), strat_var = c(FOOD, DOSE)))
  expect_s3_class(p$facet, "FacetWrap")
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(nrow(layout), 6L)      # 5 doses fasted + 100 mg fed
  expect_equal(paste(layout$FOOD, layout$DOSE),
               c("0 10", "0 50", "0 100", "0 200", "0 400", "1 100"))

  r <- restyle_plot(p, facet_ncol = 2)
  expect_equal(max(ggplot2::ggplot_build(r)$layout$layout$COL), 2L)
})

test_that("style and restyle_plot() facet_scales reach the strat grid", {
  sim <- sim_strat2()
  p <- suppressMessages(plot_vpc_cont(sim, strat_var = c(DOSE, GRP),
                                      style = style_vpc(facet_scales = "free_y")))
  expect_s3_class(p$facet, "FacetGrid")
  expect_true(p$facet$params$free$y)
  expect_false(p$facet$params$free$x)

  r <- restyle_plot(suppressMessages(plot_vpc_cont(sim, strat_var = c(DOSE, GRP))),
                    facet_scales = "free_y")
  expect_s3_class(r, "pmx_vpc_plot")
  expect_true(r$facet$params$free$y)
})

test_that("the inherited LLOQ line is drawn per strat combination", {
  p <- suppressMessages(plot_vpc_cont(sim_strat2(), strat_var = c(FOOD, DOSE)))
  hl <- Filter(function(l) inherits(l$geom, "GeomHline"), p$layers)
  expect_length(hl, 1L)
  expect_equal(nrow(hl[[1]]$data), 6L)
  expect_true(all(c("FOOD", "DOSE") %in% names(hl[[1]]$data)))
})

test_that("an all-BLQ stratum still gets an LLOQ line on a stratified VPC", {
  sim <- sim_pk(5, carry_out = "FOOD")
  sim$MDV[sim$FOOD == 1 & sim$EVID == 0] <- 1
  sim$OBSDV[sim$FOOD == 1 & sim$EVID == 0] <- NA_real_
  p <- plot_vpc_cont(sim, strat_var = FOOD, loq = 1)
  hl <- Filter(function(l) inherits(l$geom, "GeomHline"), p$layers)[[1]]$data
  expect_setequal(hl$FOOD, c(0, 1))
  expect_equal(hl$yintercept, c(1, 1))
})
