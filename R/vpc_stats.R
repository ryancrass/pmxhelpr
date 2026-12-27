#' Compute VPC summary statistics from raw simulation data
#'
#' @description
#' Returns the VPC summary statistics and observation overlay underlying a
#' continuous-data VPC plot. Takes raw simulation output (e.g., from
#' [df_mrgsim_replicate()]) and always emits **both** standard and
#' prediction-corrected statistics in a single call. Preprocessing — column
#' renames, dose-row filtering, BLQ encoding, prediction-correction — is
#' applied internally.
#'
#' For a plotted VPC, use [plot_vpc_cont()], which is a thin wrapper that
#' calls `df_vpcstats()` and forwards the result to the internal plot
#' builder. The standard vs. prediction-corrected view is selected at plot
#' time via `plot_vpc_cont(pcvpc = TRUE/FALSE)`.
#'
#' @param data Raw simulation output. Must contain `EVID`, `MDV`, `PRED`, and
#'    columns named by `time_var`, `ntime_var`, `sim_dv_var`, `obs_dv_var`,
#'    and `rep_var`.
#' @param time_var Column containing the actual time variable in `data`.
#'    Accepts bare names or strings. Default is `TIME`.
#' @param ntime_var Column containing the nominal time variable in `data`.
#'    Accepts bare names or strings. Default is `NTIME`.
#' @param pred_var Column containing population predictions in `data`.
#'    Accepts bare names or strings. Default is `PRED`. Required for the
#'    prediction-corrected statistics.
#' @param sim_dv_var Column containing simulated DV in `data`.
#'    Accepts bare names or strings. Default is `SIMDV`.
#' @param obs_dv_var Column containing observed DV in `data`.
#'    Accepts bare names or strings. Default is `OBSDV`.
#' @param rep_var Replicate identifier column. Accepts bare names or strings.
#'    Default is `SIM`.
#' @param irep_name `r lifecycle::badge("deprecated")` Use `rep_var`.
#' @param strat_var One or two stratification variables, as bare names or
#'    strings (`c(FOOD, DOSE)`). Default is `NULL`. Statistics are computed
#'    per stratum (per combination of the two variables), and the plots lay
#'    two variables out as a grid, the first as rows and the second as
#'    columns (see [plot_vpc_cont()] for nested designs). Each variable's strata are ordered for the facets, the stats
#'    rows and `summary()`: a factor keeps its levels, a numeric sorts by
#'    value, and a character is converted to a factor whose labels sort by
#'    the number they carry (`"5 mg"` before `"20 mg"`) when every label has
#'    a distinct one, and otherwise keep their order of first appearance.
#'    Pass a factor to set the order yourself.
#' @param loq Numeric scalar, or `NULL`. When `NULL` and column `LLOQ` is
#'    present in `data`, per-row `LLOQ` values are used as the censoring
#'    threshold; the unique non-NA values are exposed via `config$loq` for
#'    plotting. A scalar `loq` broadcasts to a constant threshold across rows.
#' @param mode One of `"auto"` (default), `"rank"`, or `"drop"`. See
#'    [plot_vpc_cont()] for semantics. `"auto"` resolves to `"rank"` for the
#'    standard VPC and `"drop"` for the prediction-corrected VPC.
#' @param pi Numeric vector of length 2 specifying prediction interval quantiles.
#'    Default is `c(0.05, 0.95)`.
#' @param ci Numeric scalar in `(0, 1)` specifying the simulation interval
#'    (e.g., `0.90` for a 90% CI). Default is `0.90`.
#' @param bin_breaks Time-interval bins: a numeric vector of breaks, a
#'    function that returns breaks, or `NULL` (default) to bin by nominal time
#'    (`ntime_var`). With interval bins, the actual time (`time_var`) is cut
#'    into intervals `[a, b)` (the last one closed), and each bin is plotted
#'    at the median time of its records (`BIN_MID`), within each stratum.
#'    * A numeric vector applies to every stratum. Records outside it are
#'      dropped with a warning.
#'    * A function, such as [bins_kmeans()], [bins_quantile()], or
#'      [bins_equal()], takes the observation times of one replicate and
#'      returns breaks. With `strat_var`, it runs on each stratum's times, so
#'      the bins can differ by stratum. Its outer breaks are widened to the
#'      data's time range, so no record is dropped.
#'
#'    For data without nominal time, pass `ntime_var = time_var`.
#' @inheritParams var_predcorr
#'
#' @family vpc
#' @return A `vpc_stats` container (subclass of `pmx_stats`) with three
#'    slots:
#'    \describe{
#'      \item{`stats`}{Wide summary statistics, one row per bin (and
#'        stratum). `BIN_MID` is the bin's x position: the nominal time, or
#'        the median time of the bin's records with `bin_breaks`, in which
#'        case `BIN_LOW` and
#'        `BIN_HI` follow it with the interval edges. Standard-VPC columns are
#'        unprefixed (`obs_low/med/hi`, `sim_low_low/med/hi`, etc.);
#'        prediction-corrected counterparts carry a `pc_` prefix
#'        (`pc_obs_low`, `pc_sim_low_med`, etc.). `obs_n`, `obs_n_blq`,
#'        `obs_prop_blq`, `sim_prop_blq_*`, `ci`, `pi_low`, `pi_hi` are
#'        single (not duplicated). `sim_prop_blq_*` is std-only — LOQ has
#'        no meaning on the prediction-corrected scale. `-Inf` quantile
#'        values from rank-mode fully-censored bins are masked to `NA`.
#'        `pc_sim_*` quantiles are `NA` in bins with no quantifiable
#'        observations (`obs_n == obs_n_blq`). All `pc_*` columns are `NA`
#'        when `PRED` differs by replicate (simulations with parameter
#'        uncertainty): prediction correction is not appropriate there.}
#'      \item{`obs`}{First-replicate observation rows with `MDV == 0`, used as
#'        the scatter overlay in [plot_vpc_cont()]. `OBSDV` carries the
#'        std-scale value; `PC_OBSDV` carries the prediction-corrected
#'        counterpart.}
#'      \item{`config`}{Named list of the run configuration: `n_replicates`,
#'        `ci`, `pi`, `mode` (as passed, before `"auto"` is resolved
#'        for each VPC), `loq` (unique non-NA LOQ values, or `NULL`),
#'        `strat_var`, `bin_breaks` (the breaks used: a numeric vector, a
#'        list of them named by stratum when a function binned each stratum,
#'        or `NULL` for nominal-time bins),
#'        `pred_corrected` (`FALSE` when `PRED` differs by replicate and
#'        the `pc_*` columns are `NA`),
#'        and the source column names `rep_var`, `time_var`,
#'        `ntime_var`, `pred_var`, `sim_dv_var`, and `obs_dv_var`.
#'        [plot_vpc_legend()] reads `ci`, `pi`, and `loq` from it via its
#'        `stats` argument.}
#'    }
#'    Pass directly to [plot_vpc_cont()], [plot_vpc_cens()], or
#'    [plot_build_vpc()] to replot without recomputing.
#' @export df_vpcstats
#'
#' @examples
#' model <- model_mread_load(model = "pkmodel")
#' simout <- df_mrgsim_replicate(data = dplyr::filter(data_sad, CMT %in% c(1, 2)),
#'                               model = model, replicates = 10,
#'                               dv_var = ODV)
#' result <- df_vpcstats(simout, loq = 1)
#' head(result$stats)
#' head(result$obs)

df_vpcstats <- function(data,
                        time_var = "TIME",
                        ntime_var = "NTIME",
                        pred_var = "PRED",
                        sim_dv_var = "SIMDV",
                        obs_dv_var = "OBSDV",
                        strat_var = NULL,
                        loq = NULL,
                        rep_var = "SIM",
                        lower_bound = 0,
                        mode = c("auto", "rank", "drop"),
                        pi = c(0.05, 0.95),
                        ci = 0.90,
                        bin_breaks = NULL,
                        irep_name) {

  data_cols <- names(data)
  time_var_str   <- resolve_var(rlang::enquo(time_var), cols = data_cols)
  ntime_var_str  <- resolve_var(rlang::enquo(ntime_var), cols = data_cols)
  pred_var_str   <- resolve_var(rlang::enquo(pred_var), cols = data_cols)
  sim_dv_var_str <- resolve_var(rlang::enquo(sim_dv_var), cols = data_cols)
  obs_dv_var_str <- resolve_var(rlang::enquo(obs_dv_var), cols = data_cols)
  strat_var_str  <- resolve_var(rlang::enquo(strat_var), nullable = TRUE,
                                cols = data_cols, multiple = TRUE)
  rep_var_q <- rlang::enquo(rep_var)
  if (use_deprecated_arg(!missing(irep_name), !missing(rep_var), "df_vpcstats",
                         "irep_name", "rep_var")) {
    rep_var_q <- rlang::enquo(irep_name)
  }
  rep_var_str    <- resolve_var(rep_var_q, cols = data_cols)

  pre <- df_vpcpreprocess(
    data,
    time_var_str   = time_var_str,
    ntime_var_str  = ntime_var_str,
    pred_var_str   = pred_var_str,
    sim_dv_var_str = sim_dv_var_str,
    obs_dv_var_str = obs_dv_var_str,
    strat_var_str  = strat_var_str,
    rep_var_str    = rep_var_str,
    loq = loq,
    bin_breaks = bin_breaks
  )

  out <- df_vpccompute(
    pre,
    pi = pi, ci = ci,
    bin_var = .vpc_bin_col,
    strat_var = strat_var_str,
    rep_var = rep_var_str,
    lower_bound = lower_bound,
    mode = mode
  )

  ## Source column names, for provenance; the stats use standardized names.
  out$config[c("time_var", "ntime_var", "pred_var", "sim_dv_var", "obs_dv_var")] <-
    list(time_var_str, ntime_var_str, pred_var_str, sim_dv_var_str, obs_dv_var_str)
  out$config["bin_breaks"] <- list(attr(pre, "bin_breaks"))
  out
}


#' Test whether an object is a `vpc_stats` container
#'
#' @description
#' Predicate that returns `TRUE` if `x` carries the `"vpc_stats"` class — i.e.,
#' it is the container returned by [df_vpcstats()] (also accepted by
#' [plot_vpc_cont()] on the precomputed-stats fast path).
#'
#' @param x Object to test.
#' @param strict Logical. When `TRUE`, additionally runs
#'    [validate_pmx_stats()] and returns `FALSE` on validation failure.
#'    Default `FALSE` (class-tag check only, cheap).
#'
#' @family vpc
#' @return Logical scalar.
#' @export is_vpc_stats
#'
#' @examples
#' model <- model_mread_load(model = "pkmodel")
#' simout <- df_mrgsim_replicate(data = dplyr::filter(data_sad, CMT %in% c(1, 2)),
#'                               model = model, replicates = 5,
#'                               dv_var = ODV)
#' out <- df_vpcstats(simout)
#' is_vpc_stats(out)        # TRUE
#' is_vpc_stats(out$stats)  # FALSE — that's the inner data.frame

is_vpc_stats <- function(x, strict = FALSE) {
  ok <- inherits(x, "vpc_stats")
  if (!ok || !isTRUE(strict)) return(ok)
  tryCatch({validate_vpc_stats(x); TRUE}, error = function(e) FALSE)
}


#' Print method for `vpc_stats`
#'
#' @description
#' Focused summary of a [df_vpcstats()] result: object dimensions, run-config
#' values (`n_replicates`, `ci`, `pi`, `mode`, `loq`, `strat_var`), the column groups present
#' in `stats`, and a short head preview. Inspect the underlying data.frames
#' directly via `x$stats` and `x$obs`; inspect run config via `x$config`.
#'
#' @param x A `vpc_stats` object.
#' @param n_head Integer. Number of rows of `stats` to preview.
#' @param ... Currently unused.
#'
#' @return `invisible(x)`.
#' @export
#' @method print vpc_stats

print.vpc_stats <- function(x, n_head = 3, ...) {
  cat_summary_header(pmx_summary_header(x, .vpc_summary_keys))
  cat_vpc_column_groups(vpc_column_groups(x))
  cat_vpc_pred_note(x$config$pred_corrected)

  if (n_head > 0 && nrow(x$stats) > 0) {
    cat(sprintf("\n  head(stats, %d):\n", n_head))
    print(utils::head(x$stats, n_head))
  }

  cat("\n  Use `x$stats` and `x$obs` for the underlying data.frames.\n")
  invisible(x)
}


.vpc_summary_keys <- c("n_replicates", "ci", "pi", "mode", "loq", "strat_var")


## Columns of `x$stats` in each print group, in print order; absent groups
## are character(0).
vpc_column_groups <- function(x) {
  cols <- colnames(x$stats)
  list(
    identifiers   = c(intersect(c(.vpc_bin_col, .vpc_bin_bounds), cols),
                      intersect(x$config$strat_var, cols)),
    counts        = intersect(.vpc_count_cols, cols),
    sim_blq       = intersect(.vpc_blq_cols, cols),
    std_observed  = intersect(.vpc_obs_quantile_cols, cols),
    std_simulated = intersect(.vpc_sim_quantile_cols, cols),
    pc_observed   = intersect(paste0("pc_", .vpc_obs_quantile_cols), cols),
    pc_simulated  = intersect(paste0("pc_", .vpc_sim_quantile_cols), cols),
    metadata      = intersect(.vpc_meta_cols, cols)
  )
}

## Note printed when the pc columns were not computed.
cat_vpc_pred_note <- function(pred_corrected) {
  if (isFALSE(pred_corrected)) {
    cat("  pc columns are NA: PRED differs by replicate (parameter uncertainty).\n")
  }
}

cat_vpc_column_groups <- function(groups) {
  labels <- c(identifiers = "identifiers", counts = "counts", sim_blq = "sim BLQ",
              std_observed = "std observed", std_simulated = "std simulated",
              pc_observed = "pc observed", pc_simulated = "pc simulated",
              metadata = "metadata")
  cat("  column groups (stats):\n")
  for (g in names(labels)) {
    cols <- groups[[g]]
    if (length(cols) == 0) next
    cat(sprintf("    %-13s: %s%s\n", labels[[g]], paste(cols, collapse = ", "),
                if (g == "sim_blq") "  [std-only]" else ""))
  }
}


#' Summary method for `vpc_stats`
#'
#' @description
#' Summarises a [df_vpcstats()] result: the run configuration, the column
#' groups present in `stats`, the coverage of each observed quantile by
#' its simulated confidence interval (CI coverage), and the share of
#' observations outside the simulated prediction interval (PI coverage).
#' Printing it shows the same content as [print.vpc_stats()] without the head
#' preview, followed by the two coverage tables, which suits vignette output
#' and test snapshots.
#'
#' CI coverage flags, in each bin and stratum, whether the observed quantile
#' lies inside the simulated CI of the same quantile, e.g.
#' `sim_med_low <= obs_med <= sim_med_hi`, and the `pc_` columns likewise for
#' the prediction-corrected VPC. The flag is `NA` where either side is `NA`
#' (fully censored bins in `"rank"` mode, or prediction-corrected bins with no
#' quantifiable observations), and those bins are not counted in the shares.
#' When `stats` has a LOQ (the `sim_prop_blq_*` columns), the censored VPC's
#' median line is flagged the same way: the observed proportion BLQ against
#' its simulated CI (`sim_prop_blq_low <= obs_prop_blq <= sim_prop_blq_hi`).
#' The censored VPC has no lower or upper line. The shares are the proportion of flagged bins inside the CI,
#' per stratum and across all strata. When the model describes the data,
#' each observed value falls inside its interval with probability of about
#' `ci`.
#' Neighbouring bins are correlated, so coverage is descriptive and is not a
#' test.
#'
#' PI coverage counts the observations below and above the simulated
#' prediction interval, the band drawn by `plot_vpc_shown(sim_pi_area = TRUE)`
#' (`sim_low_med` to `sim_hi_med`, and the `pc_` columns with `PC_OBSDV` for
#' the prediction-corrected VPC). An observation on a bound is inside. When
#' the model describes the data, about `pi[1]` of the observations fall below
#' and `1 - pi[2]` above. BLQ observations are counted on the standard scale
#' when `stats` has a LOQ: below when the interval's lower bound is at or
#' above the bin's highest LLOQ, and inside otherwise. Without a LOQ, and on
#' the prediction-corrected scale, only quantifiable observations are
#' counted. Bins with no interval are not counted. Like CI coverage, it is
#' descriptive and is not a test.
#'
#' @param object A `vpc_stats` object.
#' @param x A `summary.vpc_stats` object.
#' @param ... Currently unused.
#'
#' @return A `summary.vpc_stats` object (also `summary.pmx_stats`): a list
#'    with `header` (the class tag, `dim` of `stats`, `obs_rows`, and the
#'    `config` values `n_replicates`, `ci`, `pi`, `mode`, `loq`, `strat_var`),
#'    `column_groups` (a named list of the `stats` columns in each group:
#'    `identifiers`, `counts`, `sim_blq`, `std_observed`, `std_simulated`,
#'    `pc_observed`, `pc_simulated`, `metadata`; empty groups are
#'    `character(0)`), `pred_corrected` (the `config` value), `ci_coverage`,
#'    and `pi_coverage`.
#'
#'    `ci_coverage` is a list of three data.frames. Each
#'    identifies the line by `quantile` (`"low"`, `"med"`, `"hi"`) and `prob`
#'    (its probability, from `pi`; `NA` for the censored VPC, whose median
#'    line is a proportion BLQ, not a quantile), and the VPC by `type`
#'    (`"cont"` or `"cens"`) and `pcvpc`, as in [plot_build_vpc()]: standard
#'    (`"cont"`, `FALSE`), prediction-corrected (`"cont"`, `TRUE`), or
#'    censored (`"cens"`, `FALSE`; only when `stats` has a LOQ):
#'    \describe{
#'      \item{`bins`}{One row per bin, stratum, quantile, and VPC: `BIN_MID`,
#'        the `strat_var` column, `quantile`, `prob`, `type`, `pcvpc`, and
#'        `inside` (`TRUE`, `FALSE`, or `NA` when the bin cannot be judged).}
#'      \item{`strata`}{Per stratum (`NULL` when the VPC is not stratified):
#'        the `strat_var` column, `quantile`, `prob`, `type`, `pcvpc`,
#'        `n_bins` (bins with a non-`NA` flag), `n_inside`, and `coverage`
#'        (`n_inside / n_bins`, `NA` when `n_bins` is 0).}
#'      \item{`overall`}{The same shares pooled across all bins and strata.}
#'    }
#'
#'    `pi_coverage` is a list of three data.frames, with one row per scale
#'    (`pcvpc`):
#'    \describe{
#'      \item{`bins`}{Per bin and stratum: `BIN_MID`, the `strat_var` column,
#'        `pcvpc`, `n_obs` (observations counted), `n_below`, `n_above`,
#'        `prop_below`, and `prop_above` (`NA` when `n_obs` is 0).}
#'      \item{`strata`}{The same counts summed per stratum (`NULL` when the
#'        VPC is not stratified).}
#'      \item{`overall`}{The same counts summed across all bins and strata.}
#'    }
#' @export
#' @method summary vpc_stats
#'
#' @examples
#' model <- model_mread_load(model = "pkmodel")
#' simout <- df_mrgsim_replicate(data = dplyr::filter(data_sad, CMT %in% c(1, 2)),
#'                               model = model, replicates = 10,
#'                               dv_var = ODV, carry_out = "FOOD")
#' s <- summary(df_vpcstats(simout, strat_var = FOOD, loq = 1))
#' s
#' s$ci_coverage$strata
#' s$pi_coverage$overall

summary.vpc_stats <- function(object, ...) {
  structure(
    list(header = pmx_summary_header(object, .vpc_summary_keys),
         column_groups = vpc_column_groups(object),
         pred_corrected = object$config$pred_corrected,
         ci_coverage = vpc_ci_coverage(object$stats, object$config$strat_var,
                                       object$config$pi),
         pi_coverage = vpc_pi_coverage(object$stats, object$obs,
                                       object$config$strat_var, object$config$loq)),
    class = c("summary.vpc_stats", "summary.pmx_stats")
  )
}


#' @rdname summary.vpc_stats
#' @export
print.summary.vpc_stats <- function(x, ...) {
  cat_summary_header(x$header)
  cat_vpc_column_groups(x$column_groups)
  cat_vpc_pred_note(x$pred_corrected)
  cat_vpc_ci_coverage(x$ci_coverage, x$header$config$ci, x$header$config$strat_var)
  cat_vpc_pi_coverage(x$pi_coverage, x$header$config$pi, x$header$config$strat_var)
  cat("\n  Use `x$stats` and `x$obs` for the underlying data.frames.\n")
  invisible(x)
}


## Coverage of each observed quantile by the simulated CI of that quantile.
## Each row names its VPC by the plot builder's arguments: `type` ("cont" or
## "cens") and `pcvpc`. The cens VPC has one line, the median proportion BLQ,
## so its row is `quantile = "med"` with `prob = NA` (it is not a DV
## quantile); it is present only when `stats` carries the sim_prop_blq_*
## columns (a LOQ was given). `bins` flags each (bin x stratum x quantile x
## VPC): `inside` is NA when the observed value or a CI bound is NA.
## `strata` (NULL when unstratified) and `overall` are the shares of the
## flagged bins.
vpc_ci_coverage <- function(stats, strat_var, pi) {
  quantiles <- c("low", "med", "hi")
  probs <- c(pi[1], 0.5, pi[2])
  keys <- as.data.frame(stats[c(.vpc_bin_col, strat_var)])
  flag <- function(quantile, prob, type, pcvpc, obs, low, hi) {
    part <- keys
    part$quantile <- factor(quantile, levels = quantiles)
    part$prob     <- prob
    part$type     <- factor(type, levels = c("cont", "cens"))
    part$pcvpc    <- pcvpc
    part$inside   <- obs >= low & obs <= hi
    part
  }
  parts <- list()
  for (pcvpc in c(FALSE, TRUE)) {
    prefix <- if (pcvpc) "pc_" else ""
    for (i in seq_along(quantiles)) {
      q <- quantiles[i]
      parts[[length(parts) + 1]] <- flag(
        q, probs[i], "cont", pcvpc,
        obs = stats[[paste0(prefix, "obs_", q)]],
        low = stats[[paste0(prefix, "sim_", q, "_low")]],
        hi  = stats[[paste0(prefix, "sim_", q, "_hi")]]
      )
    }
  }
  if (all(.vpc_blq_cols %in% names(stats))) {
    parts[[length(parts) + 1]] <- flag(
      "med", NA_real_, "cens", FALSE,
      obs = stats[["obs_prop_blq"]],
      low = stats[["sim_prop_blq_low"]],
      hi  = stats[["sim_prop_blq_hi"]]
    )
  }
  bins <- dplyr::bind_rows(parts) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(
      c(strat_var, .vpc_bin_col, "quantile", "type", "pcvpc")
    )))
  out <- list(
    bins    = bins,
    strata  = if (!is.null(strat_var)) ci_coverage_shares(bins, strat_var),
    overall = ci_coverage_shares(bins, NULL)
  )
  out$bins$quantile <- as.character(out$bins$quantile)
  out$bins$type     <- as.character(out$bins$type)
  out
}

ci_coverage_shares <- function(bins, strat_var) {
  out <- bins |>
    dplyr::group_by(dplyr::across(dplyr::all_of(
      c(strat_var, "quantile", "prob", "type", "pcvpc")
    ))) |>
    dplyr::summarise(n_bins = sum(!is.na(.data$inside)),
                     n_inside = sum(.data$inside, na.rm = TRUE),
                     .groups = "drop")
  out$coverage <- ifelse(out$n_bins > 0, out$n_inside / out$n_bins, NA_real_)
  out$quantile <- as.character(out$quantile)
  out$type     <- as.character(out$type)
  as.data.frame(out)
}

## Display label for a coverage row: the quantile's percent (`"5%"`), or
## `"BLQ"` for the cens VPC's proportion-BLQ line.
coverage_label <- function(prob, type) {
  ifelse(type == "cens", "BLQ", paste0(signif(100 * prob, 3), "%"))
}

## Display text for coverage shares: `"n_inside/n_bins pct"`, or `"-"` when
## no bin could be judged. `pad = TRUE` right-aligns the counts and percents
## across the vector, for the printed summary; the default is unpadded, for
## text that is not aligned with spaces.
fmt_coverage <- function(n_inside, n_bins, coverage, pad = FALSE) {
  counts <- paste0(n_inside, "/", n_bins)
  pct <- sprintf("%.0f%%", 100 * coverage)
  if (pad) {
    counts <- format(counts, justify = "right")
    pct <- format(pct, justify = "right")
  }
  ifelse(n_bins == 0, "-", paste(counts, pct))
}

## One line per (stratum x quantile), then the Overall lines, with the std,
## pc, and (with a LOQ) cens cells side by side. The cens VPC has only the
## median line, so its cell is blank on the low and hi lines. Unstratified
## coverage prints the Overall lines without a stratum column.
cat_vpc_ci_coverage <- function(coverage, ci, strat_var) {
  shares <- coverage$overall
  shares$.overall <- TRUE
  if (!is.null(coverage$strata)) {
    strata <- coverage$strata
    strata$.overall <- FALSE
    strata[strat_var] <- lapply(strata[strat_var], as.character)
    shares[strat_var] <- as.list(c("Overall", rep("", length(strat_var) - 1L)))
    shares <- rbind(strata, shares[names(strata)])
  }
  shares$cell <- fmt_coverage(shares$n_inside, shares$n_bins, shares$coverage, pad = TRUE)
  row_key <- function(d) {
    do.call(paste, c(unname(as.list(d[c(".overall", strat_var, "quantile")])), sep = "\r"))
  }
  vpcs <- list(std  = shares$type == "cont" & !shares$pcvpc,
               pc   = shares$type == "cont" & shares$pcvpc,
               cens = shares$type == "cens")
  std <- shares[vpcs$std, ]
  vpc_cols <- list()
  for (v in names(vpcs)) {
    if (!any(vpcs[[v]])) next
    rows <- shares[vpcs[[v]], ]
    cell <- rows$cell[match(row_key(std), row_key(rows))]
    vpc_cols[[v]] <- ifelse(is.na(cell), "", cell)
  }
  tab <- c(as.list(std[strat_var]),
           list(quantile = coverage_label(std$prob, std$type)),
           vpc_cols)
  ## Left-justify each column (header included) to its widest entry.
  cols <- Map(function(col, nm) format(c(nm, as.character(col))), tab, names(tab))
  lines <- trimws(do.call(paste, c(cols, sep = "  ")), "right")
  cat(sprintf("  CI coverage (observed quantile inside its %s%% simulated CI):\n",
              format(100 * ci)))
  cat(paste0("    ", lines), sep = "\n")
}


## Observations below and above the simulated prediction interval, the
## `sim_pi_area` band (sim_low_med to sim_hi_med), on the standard and
## prediction-corrected scales (`pcvpc`). A value on a bound is inside.
## * Standard, with a LOQ: every observation is counted (`obs_n`). The bin's
##   BLQ observations are below when the lower bound is at or above the bin's
##   LLOQ (the highest `LOQ` among its rows in `obs`, else the highest `loq`),
##   and inside otherwise.
## * Standard without a LOQ, and prediction-corrected: quantifiable
##   observations only.
## A bin with no interval is not counted. `bins` has one row per (bin x
## stratum x scale); `strata` (NULL when unstratified) and `overall` sum it.
vpc_pi_coverage <- function(stats, obs, strat_var, loq) {
  keys <- c(.vpc_bin_col, strat_var)
  key_id <- function(d) do.call(paste, c(unname(as.list(d[keys])), sep = "\r"))
  n_bins <- nrow(stats)
  bin <- match(key_id(obs), key_id(stats))
  tally <- function(flag) tabulate(bin[which(flag)], n_bins)

  n_obs_std <- stats$obs_n - stats$obs_n_blq
  n_blq_below <- integer(n_bins)
  if (!is.null(loq)) {
    bin_loq <- rep(max(loq), n_bins)
    if ("LOQ" %in% names(obs)) {
      known <- !is.na(bin) & !is.na(obs$LOQ)
      highest <- tapply(obs$LOQ[known], bin[known], max)
      bin_loq[as.integer(names(highest))] <- highest
    }
    n_obs_std <- stats$obs_n
    blq_below <- !is.na(stats$sim_low_med) & stats$sim_low_med >= bin_loq
    n_blq_below[blq_below] <- stats$obs_n_blq[blq_below]
  }

  count <- function(pcvpc, value, low, hi, n_obs, n_blq_below) {
    part <- as.data.frame(stats[keys])
    part$pcvpc   <- pcvpc
    part$n_obs   <- as.integer(n_obs)
    part$n_below <- as.integer(tally(value < low[bin]) + n_blq_below)
    part$n_above <- tally(value > hi[bin])
    part[is.na(low) | is.na(hi), c("n_obs", "n_below", "n_above")] <- 0L
    part
  }
  bins <- rbind(
    count(FALSE, obs$OBSDV, stats$sim_low_med, stats$sim_hi_med, n_obs_std, n_blq_below),
    count(TRUE, obs$PC_OBSDV, stats$pc_sim_low_med, stats$pc_sim_hi_med,
          tally(!is.na(obs$PC_OBSDV)), 0L)
  )
  bins_out <- pi_coverage_shares(bins, c(strat_var, .vpc_bin_col))
  list(
    bins    = as.data.frame(dplyr::relocate(bins_out, dplyr::all_of(keys))),
    strata  = if (!is.null(strat_var)) pi_coverage_shares(bins, strat_var),
    overall = pi_coverage_shares(bins, NULL)
  )
}

pi_coverage_shares <- function(bins, by) {
  out <- bins |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(by, "pcvpc")))) |>
    dplyr::summarise(n_obs = sum(.data$n_obs), n_below = sum(.data$n_below),
                     n_above = sum(.data$n_above), .groups = "drop")
  out$prop_below <- ifelse(out$n_obs > 0, out$n_below / out$n_obs, NA_real_)
  out$prop_above <- ifelse(out$n_obs > 0, out$n_above / out$n_obs, NA_real_)
  as.data.frame(out)
}

## One line per stratum, then Overall, with the shares below and above the
## interval side by side for the std and pc VPC. Unstratified coverage prints
## the Overall line without a stratum column.
cat_vpc_pi_coverage <- function(pi_coverage, pi, strat_var) {
  shares <- pi_coverage$overall
  if (!is.null(pi_coverage$strata)) {
    strata <- pi_coverage$strata
    strata[strat_var] <- lapply(strata[strat_var], as.character)
    shares[strat_var] <- as.list(c("Overall", rep("", length(strat_var) - 1L)))
    shares <- rbind(strata, shares[names(strata)])
  }
  below <- fmt_coverage(shares$n_below, shares$n_obs, shares$prop_below, pad = TRUE)
  above <- fmt_coverage(shares$n_above, shares$n_obs, shares$prop_above, pad = TRUE)
  std <- !shares$pcvpc
  tab <- c(
    as.list(shares[std, strat_var, drop = FALSE]),
    list(`std below` = below[std], `std above` = above[std],
         `pc below`  = below[!std], `pc above` = above[!std])
  )
  ## Left-justify each column (header included) to its widest entry.
  cols <- Map(function(col, nm) format(c(nm, as.character(col))), tab, names(tab))
  lines <- trimws(do.call(paste, c(cols, sep = "  ")), "right")
  pct <- function(p) paste0(signif(100 * p, 3), "%")
  cat(sprintf("  PI coverage (observations outside the %s-%s simulated PI; expected %s below, %s above):\n",
              pct(pi[1]), pct(pi[2]), pct(pi[1]), pct(1 - pi[2])))
  cat(paste0("    ", lines), sep = "\n")
}


#' Validate a `vpc_stats` object
#'
#' @description
#' Internal helper. Asserts that `x` carries the `vpc_stats` class, contains
#' the `stats` and `obs` data.frames, and that each carries the column groups
#' downstream consumers (notably [plot_build_vpc()]) depend on. Aborts with a
#' clear message on failure; returns `x` invisibly on success.
#'
#' @param x Object to validate.
#' @param arg,call The argument name and call reported in errors.
#'
#' @return `invisible(x)` on success.
#' @keywords internal

validate_vpc_stats <- function(x, arg = rlang::caller_arg(x),
                               call = rlang::caller_env()) {
  ## Stats: identifiers, counts, full quantile sets (std + pc), metadata.
  ## Use the medians as the canonical column for each group so we don't
  ## depend on every CI bound being present.
  check_pmx_stats(
    x, "vpc_stats", "df_vpcstats",
    stats_cols = c(.vpc_bin_col, .vpc_count_cols,
                   "obs_low", "obs_med", "obs_hi",
                   "sim_low_med", "sim_med_med", "sim_hi_med",
                   "pc_obs_low", "pc_obs_med", "pc_obs_hi",
                   "pc_sim_low_med", "pc_sim_med_med", "pc_sim_hi_med"),
    obs_cols = c("OBSDV", "PC_OBSDV", "TIME", .vpc_bin_col),
    config_keys = c("n_replicates", "ci", "pi", "loq", "strat_var"),
    arg = arg, call = call
  )

  strat <- x$config$strat_var
  if (!is.null(strat)) {
    miss_stats <- setdiff(strat, colnames(x$stats))
    if (length(miss_stats) > 0) {
      pmx_abort("{.code {arg}$stats} is missing {.code config$strat_var} column{?s}: {.var {miss_stats}}.",
                "bad_stats", call = call)
    }
    miss_obs <- setdiff(strat, colnames(x$obs))
    if (length(miss_obs) > 0) {
      pmx_abort("{.code {arg}$obs} is missing {.code config$strat_var} column{?s}: {.var {miss_obs}}.",
                "bad_stats", call = call)
    }
  }

  ## Cens invariant: if df_vpcstats() was called with a LOQ source, the
  ## sim_prop_blq_* columns must be present. Catches malformed
  ## manually-constructed containers; legit no-LOQ containers (config$loq
  ## NULL, columns absent) are handled by the cens user-facing check in
  ## plot_build_vpc().
  if (!is.null(x$config$loq) && !"sim_prop_blq_med" %in% colnames(x$stats)) {
    pmx_abort("{.code {arg}$config$loq} is set but {.code {arg}$stats} is missing {.code sim_prop_blq_*} columns.",
              "bad_stats", call = call)
  }

  invisible(x)
}


#' @rdname validate_pmx_stats
#' @export
validate_pmx_stats.vpc_stats <- function(x, ..., arg = rlang::caller_arg(x),
                                         call = rlang::caller_env()) {
  validate_vpc_stats(x, arg = arg, call = call)
}
