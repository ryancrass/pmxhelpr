##### Tests for the bins_*() helpers, function bin_breaks, and bin_style #####

times <- c(0.5, 1, 1, 2, 4, 4, 8, 24, 24, 48, 72, 168)

test_that("bins_equal() and bins_quantile() split the time range", {
  expect_equal(bins_equal(4)(c(0, 100)), c(0, 25, 50, 75, 100))
  b <- bins_quantile(4)(times)
  expect_equal(b, unname(stats::quantile(times, seq(0, 1, by = 0.25))))
  expect_equal(range(b), range(times))
})

test_that("bins_kmeans() breaks between sorted cluster centres and is reproducible", {
  b <- bins_kmeans(3)(times)
  expect_length(b, 4)
  expect_equal(range(b), range(times))
  expect_false(is.unsorted(b, strictly = TRUE))
  expect_identical(bins_kmeans(3)(times), b)
  ## More bins than distinct times: one bin per time, with a warning.
  expect_warning(b_ties <- bins_kmeans(10)(c(1, 1, 2, 2, 5)),
                 "nothing is clustered", class = "pmxhelpr_warning_ignored_arg")
  expect_length(b_ties, 4)
  expect_warning(b_all <- bins_kmeans(10)(c(1, 2, 5)), class = "pmxhelpr_warning_ignored_arg")
  expect_equal(b_all, c(1, 1.5, 3.5, 5))
  expect_warning(b_log <- bins_kmeans(10, log_time = TRUE)(c(1, 10, 100)),
                 class = "pmxhelpr_warning_ignored_arg")
  expect_equal(b_log, c(1, sqrt(10), sqrt(1000), 100))
  expect_no_warning(bins_kmeans(2)(c(1, 2, 5)))
  expect_error(bins_kmeans(0), class = "pmxhelpr_error_bad_arg")
  expect_error(bins_kmeans(4, seed = numeric(0)), class = "pmxhelpr_error_bad_arg")
  expect_error(bins_kmeans(4, seed = c(1, 2)), class = "pmxhelpr_error_bad_arg")
  expect_error(bins_quantile(2.5), class = "pmxhelpr_error_bad_arg")
  expect_error(bins_equal("a"), class = "pmxhelpr_error_bad_arg")
})

test_that("bins_*() filter non-finite times when called directly", {
  x <- c(0, 1, NA, Inf, 2, 4)
  expect_equal(bins_equal(4)(x), c(0, 1, 2, 3, 4))
  expect_equal(bins_quantile(4)(x), unname(stats::quantile(c(0, 1, 2, 4), seq(0, 1, 0.25))))
  expect_equal(bins_kmeans(2)(x), bins_kmeans(2)(c(0, 1, 2, 4)))
  expect_equal(bins_kmeans(2)(c(NA_real_, Inf)), numeric(0))
  expect_equal(bins_quantile(2)(c(NA_real_, Inf)), numeric(0))
  expect_equal(bins_equal(2)(c(NA_real_, Inf)), numeric(0))
})

test_that("bins_kmeans(log_time = TRUE) warning names positive times when <= 0 times exist", {
  expect_warning(
    b <- bins_kmeans(3, log_time = TRUE)(c(-2, -1, 0, 1, 2)),
    "positive times", class = "pmxhelpr_warning_ignored_arg"
  )
  expect_equal(b, c(-2, 1, sqrt(2), 2))
})

test_that("bins_kmeans(log_time = TRUE) clusters on log time", {
  b <- bins_kmeans(4, log_time = TRUE)(times)
  expect_length(b, 5)
  expect_equal(range(b), range(times))
  expect_false(is.unsorted(b, strictly = TRUE))
  expect_identical(bins_kmeans(4, log_time = TRUE)(times), b)
  expect_false(isTRUE(all.equal(b, bins_kmeans(4)(times))))
  ## Breaks sit halfway between cluster centres on the log scale.
  expect_equal(bins_kmeans(2, log_time = TRUE)(c(0.5, 2, 50, 200)), c(0.5, 10, 200))
  ## Times at or below zero form their own bin, counted in n.
  pre <- bins_kmeans(4, log_time = TRUE)(c(0, 0, times))
  expect_equal(pre[1:2], c(0, min(times)))
  expect_length(pre, 5)
  expect_equal(bins_kmeans(3, log_time = TRUE)(c(-1, 0, 0)), c(-1, 0))
  expect_equal(bins_kmeans(1, log_time = TRUE)(c(0, times)), c(0, max(times)))
  expect_error(bins_kmeans(4, log_time = "yes"), class = "pmxhelpr_error_bad_arg")
  ## Through the pipeline every record is kept.
  sim <- sim_pk(5)
  expect_no_warning(out <- df_vpcstats(sim, loq = 1,
                                       bin_breaks = bins_kmeans(6, log_time = TRUE)))
  expect_equal(sum(out$stats$obs_n), sum(sim$SIM == 1 & sim$EVID == 0))
})

test_that("function bin_breaks keep every record and record the resolved breaks", {
  sim <- sim_pk(5)
  expect_no_warning(out <- df_vpcstats(sim, loq = 1, bin_breaks = bins_equal(5)))
  expect_equal(sum(out$stats$obs_n), sum(sim$SIM == 1 & sim$EVID == 0))
  obs_times <- sim$TIME[sim$SIM == 1 & sim$EVID == 0]
  expect_equal(out$config$bin_breaks, bins_equal(5)(obs_times))
  ## Outer breaks are widened to the data's time range.
  narrow <- df_vpcstats(sim, loq = 1, bin_breaks = function(x) c(10, 20, 30))
  expect_equal(range(narrow$config$bin_breaks), range(obs_times))
  expect_equal(sum(narrow$stats$obs_n), length(obs_times))
})

test_that("function bin_breaks run per stratum; numeric breaks are shared", {
  sim <- sim_pk(5, carry_out = "FOOD")
  sim$TIME[sim$FOOD == 1] <- sim$TIME[sim$FOOD == 1] / 2
  per <- df_vpcstats(sim, loq = 1, strat_var = FOOD, bin_breaks = bins_equal(4))
  expect_type(per$config$bin_breaks, "list")
  expect_named(per$config$bin_breaks, c("0", "1"))
  expect_false(isTRUE(all.equal(per$config$bin_breaks[["0"]], per$config$bin_breaks[["1"]])))
  for (lvl in c(0, 1)) {
    rows <- per$stats[per$stats$FOOD == lvl, ]
    expect_true(all(rows$BIN_LOW %in% per$config$bin_breaks[[as.character(lvl)]]))
  }
  shared <- df_vpcstats(sim, loq = 1, strat_var = FOOD, bin_breaks = c(0, 24, 200))
  expect_equal(shared$config$bin_breaks, c(0, 24, 200))
  expect_setequal(unique(shared$stats$BIN_LOW), c(0, 24))
  ## Shared edges, but each stratum's bins sit at its own median time.
  first <- shared$stats[shared$stats$BIN_LOW == 0, ]
  expect_false(first$BIN_MID[first$FOOD == 0] == first$BIN_MID[first$FOOD == 1])
  ## Two-variable strata whose space-joined names collide still keep distinct medians.
  sim$S1 <- ifelse(sim$FOOD == 0, "a b", "a")
  sim$S2 <- ifelse(sim$FOOD == 0, "c", "b c")
  sp <- df_vpcstats(sim, loq = 1, strat_var = c(S1, S2), bin_breaks = c(0, 24, 200))
  sp_first <- sp$stats[sp$stats$BIN_LOW == 0, ]
  expect_equal(sp_first$BIN_MID[sp_first$S1 == "a b"], first$BIN_MID[first$FOOD == 0])
  expect_equal(sp_first$BIN_MID[sp_first$S1 == "a"],   first$BIN_MID[first$FOOD == 1])
})

test_that("a stratum observed at a single time is one bin", {
  sim <- sim_pk(5, carry_out = "FOOD")
  sim$TIME[sim$FOOD == 1] <- 4
  n_fed <- sum(sim$SIM == 1 & sim$EVID == 0 & sim$FOOD == 1)
  for (bins in list(bins_kmeans(3), bins_quantile(3), bins_equal(3))) {
    out <- df_vpcstats(sim, loq = 1, strat_var = FOOD, bin_breaks = bins)
    fed <- out$stats[out$stats$FOOD == 1, ]
    expect_equal(nrow(fed), 1L)
    expect_equal(c(fed$BIN_LOW, fed$BIN_MID, fed$BIN_HI), c(4, 4, 4))
    expect_equal(fed$obs_n, n_fed)
    expect_equal(out$config$bin_breaks[["1"]], c(4, 4))
    expect_gt(sum(out$stats$FOOD == 0), 1L)
  }
  expect_no_error(ggplot2::ggplot_build(plot_vpc_cont(out, bin_style = "rect")))
})

test_that("interval-binned stats carry BIN_LOW and BIN_HI around BIN_MID", {
  sim <- sim_pk(5)
  out <- df_vpcstats(sim, loq = 1, bin_breaks = bins_quantile(5))
  expect_equal(names(out$stats)[1:3], c("BIN_MID", "BIN_LOW", "BIN_HI"))
  expect_true(all(out$stats$BIN_LOW <= out$stats$BIN_MID & out$stats$BIN_MID <= out$stats$BIN_HI))
  obs1 <- sim[sim$SIM == 1 & sim$EVID == 0, ]
  bin <- findInterval(obs1$TIME, out$config$bin_breaks, rightmost.closed = TRUE)
  expect_equal(out$stats$BIN_MID, unname(c(tapply(obs1$TIME, bin, median))))
  expect_true(all(c("BIN_LOW", "BIN_HI") %in% summary(out)$column_groups$identifiers))
  nominal <- df_vpcstats(sim, loq = 1)
  expect_false(any(c("BIN_LOW", "BIN_HI") %in% names(nominal$stats)))
})

test_that("a bin_breaks function that returns too few breaks errors, naming the stratum", {
  sim <- sim_pk(5, carry_out = "FOOD")
  expect_error(df_vpcstats(sim, bin_breaks = function(x) 1), class = "pmxhelpr_error_bad_arg")
  expect_error(df_vpcstats(sim, bin_breaks = function(x) c(0, NA_real_, 24, 168)),
               class = "pmxhelpr_error_bad_arg")
  expect_error(df_vpcstats(sim, bin_breaks = function(x) list(0, 24)),
               class = "pmxhelpr_error_bad_arg")
  expect_error(df_vpcstats(sim, strat_var = FOOD, bin_breaks = function(x) NA_real_),
               "for FOOD = 0")
})

test_that("bin_style = 'rect' draws simulated intervals as rectangles and keeps lines", {
  sim <- sim_pk(5)
  vs <- df_vpcstats(sim, loq = 1, bin_breaks = bins_quantile(5))
  roles_of <- function(p) unname(vapply(p$layers, function(l) attr(l, "ggstylekit_series_key") %||% NA_character_, ""))
  geoms_of <- function(p) unname(vapply(p$layers, function(l) class(l$geom)[1], ""))
  all_shown <- plot_vpc_shown(sim_pi_line = TRUE, sim_pi_area = TRUE, sim_median_line = TRUE)

  line_roles <- c("sim_pi_line", "sim_median_line", "obs_median_line", "obs_pi_line")
  interval_roles <- c("sim_pi_area", "sim_pi_ci", "sim_median_ci")

  line <- plot_vpc_cont(vs, shown = all_shown)
  rect <- plot_vpc_cont(vs, shown = all_shown, bin_style = "rect")
  rg <- geoms_of(rect)
  rr <- roles_of(rect)
  expect_true(all(rg[rr %in% interval_roles] == "GeomRect"))
  expect_false("GeomSegment" %in% rg)
  ## Each line keeps its lines and gains one point layer per line, under its role.
  for (role in line_roles) {
    expect_equal(sum(rg == "GeomLine" & rr == role), sum(geoms_of(line) == "GeomLine" & roles_of(line) == role))
    expect_equal(sum(rg == "GeomPoint" & rr == role), sum(rg == "GeomLine" & rr == role))
  }
  ## The points sit on the bin positions and take their line's colour.
  built <- ggplot2::ggplot_build(rect)
  med_line <- which(rr == "obs_median_line" & rg == "GeomLine")
  med_point <- which(rr == "obs_median_line" & rg == "GeomPoint")
  pts <- built$data[[med_point]]
  expect_setequal(pts$x[!is.na(pts$y)], vs$stats$BIN_MID[!is.na(vs$stats$obs_med)])
  expect_equal(unique(built$data[[med_point]]$colour), unique(built$data[[med_line]]$colour))
  ## Line style is unchanged: no point layers besides the observations.
  expect_equal(sum(geoms_of(line) == "GeomPoint"), 1)

  cens <- plot_vpc_cens(vs, bin_style = "rect", shown = all_shown)
  cg <- geoms_of(cens)
  cr <- roles_of(cens)
  expect_equal(cg[cr == "sim_median_ci"], "GeomRect")
  expect_equal(cg[cr == "sim_median_line"], c("GeomLine", "GeomPoint"))
  ## The obs BLQ line's bin positions are already marked by obs_point.
  expect_equal(cg[cr == "obs_median_line"], "GeomLine")
  expect_no_error(ggplot2::ggplot_build(cens))
  no_obs_pts <- plot_vpc_cens(vs, bin_style = "rect",
                              shown = plot_vpc_shown(obs_point = FALSE))
  expect_equal(geoms_of(no_obs_pts)[roles_of(no_obs_pts) == "obs_median_line"],
               c("GeomLine", "GeomPoint"))

  ## Raw-data path and builder/autoplot.
  expect_true("GeomRect" %in% geoms_of(plot_vpc_cont(sim, bin_breaks = c(0, 4, 24, 200),
                                                      bin_style = "rect")))
  expect_true("GeomRect" %in% geoms_of(plot_build_vpc(vs, bin_style = "rect")))
  expect_true("GeomRect" %in% geoms_of(ggplot2::autoplot(vs, bin_style = "rect")))
})

test_that("bin_style = 'rect' needs interval bins", {
  vs <- df_vpcstats(sim_pk(5))
  expect_error(plot_vpc_cont(vs, bin_style = "rect"), class = "pmxhelpr_error_bad_arg")
  expect_error(plot_build_vpc(vs, bin_style = "rect"), "needs interval bins")
  expect_error(plot_vpc_cont(vs, bin_style = "bars"))
})
