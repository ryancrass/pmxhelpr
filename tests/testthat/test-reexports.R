#####ggstylekit re-exports#####
# Smoke tests: the verbs re-exported from ggstylekit work on
# pmxhelpr-styled plots under `library(pmxhelpr)` alone.

base_plot <- function() {
  plot_dvtime(dplyr::filter(data_sad, CMT != 3), dv_var = "ODV", cent = "median")
}

# Built data for the first layer matching `geom` (and `stat`); benign
# "Removed rows" warnings from BLQ/NA data are unrelated and suppressed.
test_that("restyle_plot() recolors a role-tagged layer on a pmxhelpr plot", {
  p   <- restyle_plot(base_plot(), colors = c(obs_point = "#FF0000"))
  obs <- styled_layer(p, "GeomPoint", "StatIdentity")
  expect_equal(unique(obs$colour), "#FF0000")
})

test_that("reveal(as = \"facet\") facets a pmxhelpr plot by an unmapped column", {
  p <- reveal(base_plot(), FOOD, as = "facet")
  expect_s3_class(p$facet, "FacetWrap")
})

test_that("reveal(as = \"colors\") maps an unmapped column onto colour", {
  p  <- reveal(base_plot(), FOOD, as = "colors")
  sc <- suppressWarnings(ggplot2::ggplot_build(p))$plot$scales$get_scales("colour")
  expect_false(is.null(sc))
  expect_gt(length(sc$get_breaks()), 1)
})

test_that("combine_styled_plots() arranges pmxhelpr plots into a patchwork", {
  skip_if_not_installed("patchwork")
  p <- combine_styled_plots(base_plot(), base_plot(), ncol = 2)
  expect_s3_class(p, "patchwork")
})

test_that("legend_spec() is accepted by the `legends` field of a preset", {
  s <- style_dvtime(legends = legend_spec(channel = "color", hide = TRUE))
  expect_s3_class(s, "ggstylekit_style_spec")
  expect_no_error(ggstylekit::validate_style_spec(s))
  d <- dplyr::mutate(dplyr::filter(data_sad, CMT != 3),
                     Dose = var_addn(DOSE, ID, sep = "mg"))
  expect_s3_class(plot_dvtime(d, dv_var = "ODV", cent = "median",
                              col_var = "Dose", style = s), "ggplot")
})

# place_text() labels are computed at draw time, so read them off the drawn
# grob tree rather than the plot object.
drawn_labels <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  g <- suppressWarnings(grid::grid.force(ggplot2::ggplotGrob(p)))
  labels <- character()
  walk <- function(x) {
    if (inherits(x, "text")) labels <<- c(labels, as.character(x$label))
    if (inherits(x, "gTree")) for (child in x$children) walk(child)
    if (inherits(x, "gtable")) for (child in x$grobs) walk(child)
  }
  walk(g)
  labels
}

test_that("place_text() draws a calculated panel label on a pmxhelpr plot", {
  n_id <- dplyr::n_distinct(dplyr::filter(data_sad, CMT != 3)$ID)
  label <- paste("N =", n_id)
  expect_false(label %in% drawn_labels(base_plot()))
  p <- place_text(base_plot(), paste("N =", dplyr::n_distinct(ID)), on = "panel")
  expect_true(label %in% drawn_labels(p))
})

test_that("place_text() labels survive restyle_plot()", {
  p <- place_text(base_plot(), "Median profile", on = "panel")
  expect_true("Median profile" %in% drawn_labels(restyle_plot(p, logy = TRUE)))
})

test_that("show_layer_ids() keys a pmxhelpr plot's layers by role", {
  key <- suppressWarnings(show_layer_ids(base_plot()))$key
  expect_true(all(c("obs_point", "cent_line") %in% key$name))
})

test_that("show_subplot_ids() previews the subplots of a combined plot", {
  skip_if_not_installed("patchwork")
  p <- combine_styled_plots(base_plot(), base_plot(), ncol = 2)
  expect_no_error(show_subplot_ids(p))
})
