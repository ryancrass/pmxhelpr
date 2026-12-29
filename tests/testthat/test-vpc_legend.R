##Test Output
test_that("Output is a `ggplot` object", {
  expect_s3_class(plot_vpc_legend(),
                  class = "ggplot")
})

test_that("Output with custom ci and pi is a `ggplot` object", {
  expect_s3_class(plot_vpc_legend(ci = 0.95, pi = c(0.025, 0.975)),
                  class = "ggplot")
})

##Test shown elements
test_that("plot_vpc_legend sim_median_line = TRUE adds a 'Sim Med' linetype label", {
  p <- plot_vpc_legend(shown = plot_vpc_shown(sim_median_line = TRUE,
                                                sim_median_ci   = FALSE))
  linetype_scale <- p$scales$scales[[which(vapply(p$scales$scales,
    function(s) "linetype" %in% s$aesthetics, logical(1)))]]
  expect_true("Sim Med" %in% linetype_scale$breaks)
})

test_that("plot_vpc_legend sim_pi_line = TRUE adds a line-geom layer when sim_pi_ci = FALSE", {
  count_lines <- function(p) sum(vapply(p$layers,
                                          function(l) inherits(l$geom, "GeomLine"),
                                          logical(1)))
  p_off <- plot_vpc_legend(shown = plot_vpc_shown(sim_pi_line = FALSE,
                                                    sim_pi_ci   = FALSE,
                                                    sim_median_ci = FALSE))
  p_on  <- plot_vpc_legend(shown = plot_vpc_shown(sim_pi_line = TRUE,
                                                    sim_pi_ci   = FALSE,
                                                    sim_median_ci = FALSE))
  expect_gt(count_lines(p_on), count_lines(p_off))
})

##Test style update
test_that("Custom style override via style argument is reflected in the obs point layer", {
  p <- plot_vpc_legend(style = style_vpc(colors = c(obs_point = "#000000")))
  obs_layer <- p$layers[vapply(p$layers,
                                 function(l) inherits(l$geom, "GeomPoint"),
                                 logical(1))][[1]]
  expect_equal(obs_layer$aes_params$colour, "#000000")
})

##Test Legend Content
test_that("Default legend contains 'Obs Med' linetype label", {
  p <- plot_vpc_legend()
  linetype_scale <- p$scales$scales[[which(vapply(p$scales$scales,
    function(s) "linetype" %in% s$aesthetics, logical(1)))]]
  expect_true("Obs Med" %in% linetype_scale$breaks)
})

test_that("Custom pi = c(0.025, 0.975) produces label text with '2.5th' and '97.5th'", {
  p <- plot_vpc_legend(pi = c(0.025, 0.975))
  linetype_scale <- p$scales$scales[[which(vapply(p$scales$scales,
    function(s) "linetype" %in% s$aesthetics, logical(1)))]]
  pi_break <- linetype_scale$breaks[grepl("2.5th", linetype_scale$breaks)]
  expect_length(pi_break, 1)
  expect_match(pi_break, "97.5th")
})

##Test layer composition
test_that("plot_vpc_legend with loq adds layers vs the no-loq default", {
  p_no  <- plot_vpc_legend()
  p_loq <- plot_vpc_legend(loq = c(0.1, 1.0))
  expect_gt(length(p_loq$layers), length(p_no$layers))
})

test_that("plot_vpc_legend rejects non-numeric loq", {
  expect_error(plot_vpc_legend(loq = "0.1"),
               regexp = "`loq` must be <numeric>")
  expect_error(plot_vpc_legend(loq = c(0.1, NA)),
               regexp = "`loq` must be <numeric>")
})

test_that("plot_vpc_legend obs_point = FALSE removes the obs point geom", {
  p_on  <- plot_vpc_legend(shown = plot_vpc_shown(obs_point = TRUE))
  p_off <- plot_vpc_legend(shown = plot_vpc_shown(obs_point = FALSE))
  has_point <- function(p) any(vapply(p$layers,
                                       function(l) inherits(l$geom, "GeomPoint"),
                                       logical(1)))
  expect_true(has_point(p_on))
  expect_false(has_point(p_off))
})

test_that("plot_vpc_legend sim_pi_area = TRUE adds a rect-geom layer for the area entry", {
  count_rects <- function(p) sum(vapply(p$layers,
                                          function(l) inherits(l$geom, "GeomRect"),
                                          logical(1)))
  p_off <- plot_vpc_legend(shown = plot_vpc_shown(sim_pi_area = FALSE,
                                                    sim_pi_ci   = FALSE,
                                                    sim_median_ci = FALSE))
  p_on  <- plot_vpc_legend(shown = plot_vpc_shown(sim_pi_area = TRUE,
                                                    sim_pi_ci   = FALSE,
                                                    sim_median_ci = FALSE))
  expect_gt(count_rects(p_on), count_rects(p_off))
})

##Test type dispatch (cont vs cens)

linetype_breaks <- function(p) {
  scale <- p$scales$scales[[which(vapply(p$scales$scales,
    function(s) "linetype" %in% s$aesthetics, logical(1)))]]
  scale$breaks
}
fill_breaks <- function(p) {
  scale <- p$scales$scales[[which(vapply(p$scales$scales,
    function(s) "fill" %in% s$aesthetics, logical(1)))]]
  scale$breaks
}

test_that("Default (type = 'cont') preserves existing 'Obs Med' / 'Sim Med' labels", {
  p <- plot_vpc_legend(shown = plot_vpc_shown(
    obs_point = TRUE, obs_pi_line = TRUE, obs_median_line = TRUE,
    sim_pi_line = TRUE, sim_pi_ci = TRUE, sim_pi_area = TRUE,
    sim_median_line = TRUE, sim_median_ci = TRUE))
  lt <- linetype_breaks(p)
  fl <- fill_breaks(p)
  expect_true("Obs Med" %in% lt)
  expect_true("Sim Med" %in% lt)
  expect_true("Obs 5th and 95th" %in% lt)
  expect_true("Sim 5th - 95th" %in% lt)
  expect_true("Sim 90% CI Med" %in% fl)
  expect_true("Sim 90% CI 5th and 95th" %in% fl)
  expect_true("Sim 5th - 95th" %in% fl)
})

test_that("type = 'cens' relabels all three 'Med' labels to 'Prop BLQ'", {
  p <- plot_vpc_legend(type = "cens",
                       shown = plot_vpc_shown(
                         obs_median_line = TRUE,
                         sim_median_line = TRUE,
                         sim_median_ci   = TRUE))
  lt <- linetype_breaks(p)
  fl <- fill_breaks(p)
  expect_true("Obs Prop BLQ" %in% lt)
  expect_true("Sim Prop BLQ" %in% lt)
  expect_true("Sim 90% CI Prop BLQ" %in% fl)
  ## Old labels should not appear
  expect_false("Obs Med" %in% lt)
  expect_false("Sim Med" %in% lt)
  expect_false("Sim 90% CI Med" %in% fl)
})

test_that("type = 'cens' suppresses pi labels even when shown enables them", {
  p <- plot_vpc_legend(type = "cens",
                       shown = plot_vpc_shown(
                         obs_pi_line = TRUE, sim_pi_line = TRUE,
                         sim_pi_ci = TRUE, sim_pi_area = TRUE))
  lt <- linetype_breaks(p)
  fl <- fill_breaks(p)
  ## No pi-related strings (defaults pi = c(0.05, 0.95), ci = 0.90)
  expect_false(any(grepl("5th and 95th", lt)))
  expect_false(any(grepl("5th - 95th",   lt)))
  expect_false(any(grepl("5th - 95th",   fl)))
  expect_false(any(grepl("90% CI 5th and 95th", fl)))
})

test_that("type = 'cens' still respects shown toggles for central-tendency layers", {
  p <- plot_vpc_legend(type = "cens",
                       shown = plot_vpc_shown(sim_median_line = FALSE))
  lt <- linetype_breaks(p)
  expect_false("Sim Prop BLQ" %in% lt)
  ## Obs proportion line should remain (default shown$obs_median_line = TRUE)
  expect_true("Obs Prop BLQ" %in% lt)
})

test_that("loq labeling shows one key at the highest LLOQ, also under type = 'cens'", {
  p <- plot_vpc_legend(type = "cens", loq = c(1, 2))
  lt <- linetype_breaks(p)
  expect_true("LLOQ = 2" %in% lt)
  expect_false("LLOQ = 1" %in% lt)
})

test_that("the legend LLOQ key uses the style's loq_line linewidth", {
  p <- plot_vpc_legend(loq = 1)
  loq_layer <- which(vapply(p$layers, function(L) {
    m <- L$mapping$linetype
    !is.null(m) && identical(rlang::as_label(m), "lloq_lab")
  }, logical(1)))
  expect_length(loq_layer, 1)
  expect_equal(unique(ggplot2::layer_data(p, loq_layer)$linewidth),
               unname(style_vpc()$linewidths[["loq_line"]]))
})

test_that("show_loq_value = FALSE collapses LLOQ entries to a single 'LLOQ' label", {
  p <- plot_vpc_legend(loq = c(0.1, 1), show_loq_value = FALSE)
  lt <- linetype_breaks(p)
  expect_equal(sum(grepl("^LLOQ", lt)), 1L)
  expect_true("LLOQ" %in% lt)
  expect_false(any(grepl("LLOQ = ", lt)))
  expect_false(any(grepl("LLOQ", linetype_breaks(plot_vpc_legend(show_loq_value = FALSE)))))
  expect_error(plot_vpc_legend(loq = 1, show_loq_value = NA),
               regexp = "`show_loq_value` must be `TRUE` or `FALSE`")
})

test_that("type = 'cens' suppresses pi-related geom layers regardless of shown", {
  p <- plot_vpc_legend(type = "cens",
                       shown = plot_vpc_shown(
                         obs_pi_line = TRUE, sim_pi_line = TRUE,
                         sim_pi_ci = TRUE, sim_pi_area = TRUE))
  ## Count rect layers: only sim_median_ci should produce one (default ON)
  n_rect <- sum(vapply(p$layers, function(l) inherits(l$geom, "GeomRect"),
                       logical(1)))
  expect_equal(n_rect, 1L)
})

##Test Arguments

##Test style validation
test_that("plot_vpc_legend aborts early on a non-style_spec `style`", {
  expect_error(plot_vpc_legend(style = list(colors = c(obs_point = "red"))),
               regexp = "`style` must be a `ggstylekit::style_spec\\(\\)` object")
})

##Test legend-title fields follow the style
test_that("plot_vpc_legend places legend titles per the style", {
  p_default <- plot_vpc_legend()
  expect_equal(p_default$theme$legend.title.position, "top")

  p_left <- plot_vpc_legend(style = style_vpc(legend.title.position = "left",
                                              legend.title.hjust = "right"))
  expect_equal(p_left$theme$legend.title.position, "left")
  expect_equal(p_left$theme$legend.title$hjust, 1)
  expect_equal(p_left$theme$legend.title$size, 10)   # base sizing retained

  ## `...` still overrides the style
  p_dots <- plot_vpc_legend(legend.title.position = "bottom")
  expect_equal(p_dots$theme$legend.title.position, "bottom")
})

test_that("plot_vpc_legend leaves legend titles alone when the style sets neither field", {
  p <- plot_vpc_legend(style = style_vpc(legend.title.position = NULL))
  expect_null(p$theme$legend.title.position)
  expect_equal(p$theme$legend.title$size, 10)
})

test_that("lloq is a deprecated alias of loq", {
  withr::local_options(lifecycle_verbosity = "warning")
  lifecycle::expect_deprecated(p_old <- plot_vpc_legend(lloq = c(0.1, 1)), "lloq")
  expect_equal(linetype_breaks(p_old), linetype_breaks(plot_vpc_legend(loq = c(0.1, 1))))
  expect_error(plot_vpc_legend(loq = 1, lloq = 1), "Pass `loq` only",
               class = "pmxhelpr_error_bad_arg")
  ## a container's loq no longer collides with an explicit lloq
  out <- df_vpcstats(sim_pk(), loq = 1)
  lifecycle::expect_deprecated(p_stats <- plot_vpc_legend(stats = out, lloq = 2))
  expect_true(any(grepl("LLOQ = 2", linetype_breaks(p_stats))))
})

test_that("plot_vpc_legend validates ci and pi", {
  expect_error(plot_vpc_legend(ci = 90), "`ci` must be a single numeric value in \\(0, 1\\)")
  expect_error(plot_vpc_legend(pi = c(0.95, 0.05)), "`pi` must be ordered")
  expect_error(plot_vpc_legend(pi = c(5, 95)), "`pi` values must be in \\[0, 1\\]")
})

test_that("shown$loq_line = FALSE drops the LLOQ legend entry", {
  hidden <- plot_vpc_legend(loq = 1, shown = plot_vpc_shown(loq_line = FALSE))
  expect_false(any(grepl("LLOQ", linetype_breaks(hidden))))
  expect_true(any(grepl("LLOQ", linetype_breaks(plot_vpc_legend(loq = 1)))))
})

#####stats = (container defaults)####

test_that("plot_vpc_legend(stats =) takes ci, pi, and loq from the container", {
  out <- df_vpcstats(sim_pk(5), loq = 1, pi = c(0.1, 0.9), ci = 0.8)
  from_stats <- plot_vpc_legend(stats = out)
  by_hand <- plot_vpc_legend(ci = 0.8, pi = c(0.1, 0.9), loq = 1)
  expect_equal(linetype_breaks(from_stats), linetype_breaks(by_hand))
  expect_equal(fill_breaks(from_stats), fill_breaks(by_hand))
  expect_equal(capture.output(layer_summary(from_stats)),
               capture.output(layer_summary(by_hand)))
  expect_true("LLOQ = 1" %in% linetype_breaks(from_stats))
  expect_true(any(grepl("80% CI", fill_breaks(from_stats))))
})

test_that("explicit ci, pi, and loq override the container", {
  out <- df_vpcstats(sim_pk(5), loq = 1, pi = c(0.1, 0.9), ci = 0.8)
  expect_equal(fill_breaks(plot_vpc_legend(stats = out, ci = 0.95, pi = c(0.05, 0.95))),
               fill_breaks(plot_vpc_legend(ci = 0.95, pi = c(0.05, 0.95))))
  expect_false(any(grepl("LLOQ", linetype_breaks(plot_vpc_legend(stats = out, loq = NULL)))))
  expect_true("LLOQ = 2" %in% linetype_breaks(plot_vpc_legend(stats = out, loq = 2)))
})

test_that("plot_vpc_legend(stats =) rejects a non-container", {
  expect_error(plot_vpc_legend(stats = data.frame(x = 1)),
               "`stats` must be a <vpc_stats> object",
               class = "pmxhelpr_error_bad_stats")
  cnd <- rlang::catch_cnd(plot_vpc_legend(stats = list()), classes = "error")
  expect_equal(as.character(cnd$call[[1]]), "plot_vpc_legend")
})
