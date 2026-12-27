#####style presets + internals#####

##Presets return valid style_spec objects
test_that("style_* presets return a ggstylekit_style_spec", {
  for (f in list(style_dvtime, style_gof, style_dvconc, style_doseprop, style_vpc)) {
    s <- f()
    expect_s3_class(s, "ggstylekit_style_spec")
    expect_no_error(ggstylekit::validate_style_spec(s))
  }
})

##build_style: per-series maps merge entry-wise; other fields replace
test_that("style preset overrides merge per-series maps entry-wise", {
  s <- style_vpc(colors = c(obs_point = "#111111"))
  # overridden entry wins
  expect_equal(s$colors[["obs_point"]], "#111111")
  # other roles keep their defaults (not wiped)
  expect_equal(s$colors[["obs_median_line"]], "#FF0000")
})

test_that("style preset non-map fields replace wholesale", {
  s <- style_dvtime(title = "My Title")
  expect_equal(s$title, "My Title")
})

test_that("errorbar_width is an unset-by-default wholesale field on the errorbar presets", {
  expect_null(style_dvtime()$errorbar_width)
  expect_null(style_gof()$errorbar_width)
  expect_equal(style_dvtime(errorbar_width = 10)$errorbar_width, 10)
  expect_equal(style_gof(errorbar_width = 10)$errorbar_width, 10)
})

test_that("a palette function keeps a preset's role entries pinned", {
  # `style_vpc()` ships role-keyed `colors`; a palette override keeps them as
  # pins (read back by series_aes()) and colours every other group.
  pal <- function(n) grDevices::hcl.colors(n, "Viridis")
  s <- style_vpc(colors = pal)
  expect_true(is.function(s$colors))
  expect_equal(s$colors(3), pal(3))
  expect_equal(map_pins(s$colors), style_vpc()$colors)
  expect_equal(ggstylekit::series_aes(s, "obs_point")$colour, style_vpc()$colors[["obs_point"]])

  # A named override still wins by name over a palette default.
  s_pin <- style_forest_pumas(colors = c(point = "red"))
  expect_equal(ggstylekit::series_aes(s_pin, "point")$colour, "red")

  # `style_gof()`'s colors are keyed by series level, so a palette replaces them.
  g <- style_gof(colors = pal)
  expect_null(map_pins(g$colors))

  # A preset whose default for that map is unset behaves the same way.
  expect_true(is.function(style_dvtime(colors = pal)$colors))

  # Other maps still merge entry-wise alongside the palette.
  s2 <- style_vpc(fill = pal, alphas = c(obs_point = 0.2))
  expect_true(is.function(s2$fill))
  expect_equal(map_pins(s2$fill), style_vpc()$fill)
  expect_equal(s2$alphas[["obs_point"]], 0.2)
  expect_equal(s2$alphas[["sim_pi_ci"]], 0.15)
})

test_that("build_style rejects unnamed overrides", {
  expect_error(pmxhelpr:::build_style(list(colors = c(a = "red")), list("red")),
               regexp = "must be named")
})

## ggstylekit::series_aes() contract: reads set fields, guards missing keys
test_that("series_aes returns set aesthetics and drops unset ones", {
  s <- style_vpc()
  a <- ggstylekit::series_aes(s, "obs_median_line")
  expect_equal(a$colour, "#FF0000")
  expect_equal(a$linetype, "solid")
  expect_null(a$shape)   # obs_median_line has no shape
})

test_that("series_aes does not error on a role absent from every map", {
  expect_type(ggstylekit::series_aes(style_vpc(), "not_a_role"), "list")
  expect_length(ggstylekit::series_aes(style_vpc(), "not_a_role"), 0)
})

##pmx_house_theme
test_that("pmx_house_theme blanks minor + vertical-major gridlines", {
  th <- pmxhelpr:::pmx_house_theme()
  expect_s3_class(th, "theme")
  expect_s3_class(th$panel.grid.minor, "element_blank")
  expect_s3_class(th$panel.grid.major.x, "element_blank")
})

test_that("pmx_house_theme(white_panel = TRUE) sets a white panel background", {
  th <- pmxhelpr:::pmx_house_theme(white_panel = TRUE)
  expect_s3_class(th$panel.background, "element_rect")
})

##resolve_style: default on NULL, pass-through on a spec, abort otherwise
test_that("resolve_style returns the preset default when style is NULL", {
  s <- pmxhelpr:::resolve_style(NULL, style_dvtime)
  expect_s3_class(s, "ggstylekit_style_spec")
  expect_equal(s$shapes, style_dvtime()$shapes)
})

test_that("resolve_style passes a style_spec through unchanged", {
  s <- style_vpc(colors = c(obs_point = "#000000"))
  expect_identical(pmxhelpr:::resolve_style(s, style_dvtime), s)
})

test_that("resolve_style aborts on a non-style_spec `style`", {
  expect_error(pmxhelpr:::resolve_style(list(colors = "red"), style_dvtime),
               regexp = "`style` must be a `ggstylekit::style_spec\\(\\)` object(.|\n)*Got <list>")
  expect_error(pmxhelpr:::resolve_style("blue", style_dvtime),
               regexp = "Got <character>")
})

test_that("style presets reject unnamed or partially unnamed map overrides", {
  expect_error(style_dvconc(colors = c("red", "blue")),
               class = "pmxhelpr_error_bad_style")
  expect_error(style_dvconc(colors = c(loess = "red", "blue")),
               class = "pmxhelpr_error_bad_style")
  expect_error(style_vpc(shapes = 16),
               class = "pmxhelpr_error_bad_style")
})
