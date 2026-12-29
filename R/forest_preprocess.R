#' Reshape Replicate Simulation Output for Covariate Forest Plots
#'
#' @description
#' Turns raw replicate simulation output into the long draws frame
#' [df_forest()] consumes. Input is one row per covariate scenario per
#' replicate with the exposure metrics as columns (an N replicates by M
#' scenarios table, the shape an `mrgsolve` forest simulation produces once
#' metrics are derived over the interval of interest). Output is one row per
#' metric per scenario per replicate, with the covariate name and the
#' covariate level label.
#'
#' Scenarios are read from the covariate columns themselves: the reference
#' scenario is the one where every covariate equals its `cov_val_ref`
#' value, and every other scenario must differ from it in exactly one
#' covariate, which becomes that scenario's covariate name. No scenario
#' identifier column is needed.
#'
#' @details
#' Covariate values are matched to `cov_val_ref` on their character
#' representation, so a numeric column and a character reference value still
#' match. Covariate columns may not contain `NA`.
#'
#' With `ratio = TRUE` each metric is also divided by the same replicate's
#' reference-scenario value, producing a within-replicate test/reference
#' ratio named `<metric><ratio_suffix>`. Because the parameter draw is shared
#' across scenarios within a replicate, uncertainty common to both arms
#' cancels in the ratio, which is why ratio intervals are narrower than
#' absolute-exposure intervals.
#'
#' Reference rows carry `cov_name_ref` as both their covariate name and their
#' covariate level, so [df_forest()] renders them as the reference panel by
#' default. To place the reference inside each covariate panel
#' instead, pass the per-covariate reference labels to [df_forest()] as
#' `cov_level_ref`; the mapping is returned on the `"cov_level_ref"`
#' attribute of the output. Pass it explicitly; `df_forest()` does not read
#' it.
#'
#' @param data Input data.frame. One row per covariate scenario per
#'    replicate, with exposure metrics as columns.
#' @param metric_vars Character vector naming the exposure metric columns in
#'    `data` (e.g., `c("CMAX", "AUC")`). Must be numeric columns.
#' @param cov_vars Character vector naming the covariate columns in `data`
#'    that define the scenarios (e.g., `c("FOOD", "WTBL")`).
#' @param cov_val_ref Named vector giving the reference-scenario value of
#'    every `cov_vars` column (e.g., `c(FOOD = 0, WTBL = 70)`). Not to be
#'    confused with `cov_level_ref` in [df_forest()], which holds display
#'    labels rather than source values.
#' @param rep_var Column in `data` identifying the replicate.
#'    Accepts bare names or strings. Default is `SIM`. Required only when
#'    `ratio = TRUE`, which forms ratios within a replicate.
#' @param irep_name `r lifecycle::badge("deprecated")` Use `rep_var`.
#' @param ratio Logical. When `TRUE` (default), append a test/reference
#'    ratio metric for every entry of `metric_vars`. When `FALSE`, emit the
#'    absolute metrics only.
#' @param ratio_suffix Suffix appended to a metric name to name its ratio.
#'    Default `"RATIO"`, so `AUC` yields `AUCRATIO`.
#' @param cov_labels Optional named list of display labels, one entry per
#'    covariate. Each entry is either a named character vector keyed on the
#'    character form of the covariate value
#'    (`c("0" = "Fasted", "1" = "Fed")`) or a function applied to the
#'    covariate values (`function(x) paste(x, "kg")`). Values with no label
#'    fall back to their character form with a warning. Default `NULL`
#'    (every level labeled by its character form).
#' @param cov_name_ref Label written into the covariate name and covariate
#'    level columns for reference-scenario rows. Default `"Reference"`,
#'    matching the [df_forest()] argument of the same name.
#' @param metric_name_var Name of the output column of metric names.
#'    Accepts bare names or strings. Default `metric`.
#' @param metric_value_var Name of the output column of metric values.
#'    Accepts bare names or strings. Default `value`.
#' @param cov_name_var Name of the output column of covariate names.
#'    Accepts bare names or strings. Default `cov_name`.
#' @param cov_level_var Name of the output column of covariate level labels.
#'    Accepts bare names or strings. Default `cov_level`.
#'
#' @section Output columns:
#' Every column of `data` that is not a metric column passes through
#' unchanged and in its original order, followed by `metric_name_var`,
#' `metric_value_var`, `cov_name_var`, and `cov_level_var`.
#' An output name that collides with a passthrough column replaces it, with
#' a warning.
#'
#' @family forest plot
#' @return A `data.frame` with one row per metric per scenario per
#'    replicate, carrying a `"cov_level_ref"` attribute: a named character
#'    vector mapping each covariate that varies in `data` to its reference
#'    level label, ready to pass to [df_forest()] as `cov_level_ref`.
#' @export df_forest_preprocess
#'
#' @examples
#' # Raw replicate simulation output: one row per scenario per replicate
#' head(data_sad_pkforest_sim)
#'
#' draws <- df_forest_preprocess(
#'   data_sad_pkforest_sim,
#'   metric_vars   = c("CMAX", "AUC"),
#'   cov_vars      = c("FOOD", "WTBL"),
#'   cov_val_ref = c(FOOD = 0, WTBL = 70),
#'   cov_labels    = list(
#'     FOOD = c("0" = "Fasted", "1" = "Fed"),
#'     WTBL = function(x) paste(x, "kg")
#'   )
#' )
#' head(draws)
#'
#' # The per-covariate reference labels come back as an attribute
#' attr(draws, "cov_level_ref")
#'
#' # Feed straight into the forest pipeline
#' df_forest(draws)
#'
#' # ... or draw the reference row in each covariate panel
#' df_forest(draws, cov_level_ref = attr(draws, "cov_level_ref"))
#'
#' # Absolute metrics only
#' df_forest_preprocess(
#'   data_sad_pkforest_sim,
#'   metric_vars   = "AUC",
#'   cov_vars      = c("FOOD", "WTBL"),
#'   cov_val_ref = c(FOOD = 0, WTBL = 70),
#'   ratio         = FALSE
#' )

df_forest_preprocess <- function(
  data,
  metric_vars,
  cov_vars,
  cov_val_ref,
  rep_var = "SIM",
  ratio = TRUE,
  ratio_suffix = "RATIO",
  cov_labels = NULL,
  cov_name_ref = "Reference",
  metric_name_var = "metric",
  metric_value_var = "value",
  cov_name_var = "cov_name",
  cov_level_var = "cov_level",
  irep_name
) {
  rep_var_q <- rlang::enquo(rep_var)
  if (use_deprecated_arg(!missing(irep_name), !missing(rep_var), "df_forest_preprocess",
                         "irep_name", "rep_var")) {
    rep_var_q <- rlang::enquo(irep_name)
  }
  data_cols <- names(data)
  rep_var_str <- resolve_var(rep_var_q, cols = data_cols)
  metric_name_var_str <- resolve_var(rlang::enquo(metric_name_var), cols = data_cols)
  metric_value_var_str <- resolve_var(rlang::enquo(metric_value_var), cols = data_cols)
  cov_name_var_str <- resolve_var(rlang::enquo(cov_name_var), cols = data_cols)
  cov_level_var_str <- resolve_var(rlang::enquo(cov_level_var), cols = data_cols)

  check_df(data, "data")
  check_character_vars(metric_vars, "metric_vars")
  check_character_vars(cov_vars, "cov_vars")
  check_cov_val_ref(cov_val_ref, cov_vars)
  check_cov_labels(cov_labels, cov_vars)
  check_boolean(ratio, "ratio")
  check_string(ratio_suffix, "ratio_suffix")
  check_string(cov_name_ref, "cov_name_ref")
  check_varsindf(data, c(metric_vars, cov_vars), "data", "metric_vars/cov_vars")
  if (isTRUE(ratio)) {
    check_varsindf(data, rep_var_str, "data", "rep_var")
  }

  data <- as.data.frame(data)
  not_numeric <- metric_vars[!vapply(data[metric_vars], is.numeric, logical(1))]
  if (length(not_numeric) > 0) {
    pmx_abort("{.arg metric_vars} must name numeric columns in {.arg data}; {cli::qty(not_numeric)}{?this is/these are} not: {.var {not_numeric}}.",
              "bad_arg")
  }
  if (isTRUE(ratio)) {
    ratio_clash <- intersect(paste0(metric_vars, ratio_suffix), names(data))
    if (length(ratio_clash) > 0) {
      pmx_abort(c(
        "{.code ratio = TRUE} would overwrite {cli::qty(ratio_clash)}{?this column/these columns} of {.arg data}: {.var {ratio_clash}}.",
        "i" = "Rename or drop {cli::qty(ratio_clash)}{?it/them}, set a different {.arg ratio_suffix}, or set {.code ratio = FALSE}."
      ), "bad_arg")
    }
  }

  ## ---- Scenario derivation -----------------------------------------------
  ## A scenario is one combination of the `cov_vars` columns. Matching is on
  ## the character form so a numeric column and a character reference value
  ## still line up.
  cov_chr <- lapply(data[cov_vars], value_chr)
  names(cov_chr) <- cov_vars
  has_na <- cov_vars[vapply(cov_chr, function(x) any(is.na(x)), logical(1))]
  if (length(has_na) > 0) {
    pmx_abort("Covariate columns must not contain {.code NA}; {cli::qty(has_na)}{?this one does/these do}: {.var {has_na}}.",
              "bad_data")
  }
  ref_chr <- vapply(cov_vars, function(cn) value_chr(cov_val_ref[[cn]]), character(1), USE.NAMES = FALSE)

  diff_mat <- matrix(
    unlist(Map(function(x, r) x != r, cov_chr, ref_chr)),
    nrow = nrow(data),
    ncol = length(cov_vars),
    dimnames = list(NULL, cov_vars)
  )
  n_diff <- rowSums(diff_mat)
  is_ref <- n_diff == 0L

  scenario_label <- do.call(
    paste,
    c(lapply(cov_vars, function(cn) paste0(cn, " = ", cov_chr[[cn]])), list(sep = ", "))
  )
  if (!any(is_ref)) {
    ref_label <- paste0(cov_vars, " = ", ref_chr, collapse = ", ")
    scenarios <- unique(scenario_label)
    pmx_abort(c(
      "No reference scenario found: no rows in {.arg data} match {.arg cov_val_ref} ({ref_label}).",
      "i" = "Scenarios present: {.val {scenarios}}."
    ), "bad_data")
  }
  multi <- n_diff >= 2L
  if (any(multi)) {
    multi_scenarios <- unique(scenario_label[multi])
    pmx_abort(c(
      "Every non-reference scenario must differ from the reference in exactly one covariate.",
      "x" = "{cli::qty(multi_scenarios)}{?This scenario differs/These scenarios differ} in more than one: {.val {multi_scenarios}}.",
      "i" = "{.fn df_forest_preprocess} does not support factorial scenario designs."
    ), "bad_data")
  }

  ## Which covariate each non-reference scenario varies, and its raw value.
  which_cov <- rep(NA_character_, nrow(data))
  which_cov[!is_ref] <- cov_vars[
    max.col(diff_mat[!is_ref, , drop = FALSE], ties.method = "first")
  ]

  ## ---- Covariate level labels --------------------------------------------
  unlabeled <- character(0)
  label_vals <- function(cn, orig) {
    chr <- value_chr(orig)
    lab <- cov_labels[[cn]]
    if (is.null(lab)) return(chr)
    if (is.function(lab)) return(as.character(lab(orig)))
    out <- unname(lab[chr])
    miss <- is.na(out)
    if (any(miss)) {
      unlabeled <<- c(unlabeled, paste0(cn, " = ", unique(chr[miss])))
      out[miss] <- chr[miss]
    }
    out
  }

  cov_level <- rep(NA_character_, nrow(data))
  for (cn in cov_vars) {
    sel <- which(!is_ref & which_cov == cn)
    if (length(sel) > 0) cov_level[sel] <- label_vals(cn, data[[cn]][sel])
  }

  ## The same labeller applied to each covariate's reference value gives the
  ## `cov_level_ref` mapping `df_forest()` takes for distributed references.
  ## A covariate that never varies has no panel, so it is left out.
  varied_covs <- intersect(cov_vars, which_cov)
  cov_level_ref <- vapply(
    varied_covs,
    function(cn) label_vals(cn, cov_val_ref[[cn]]),
    character(1)
  )
  names(cov_level_ref) <- varied_covs

  if (length(unlabeled) > 0) {
    unlabeled <- unique(unlabeled)
    pmx_warn("{.arg cov_labels} has no entry for {cli::qty(unlabeled)}{?this covariate value/these covariate values}: {.val {unlabeled}}. {cli::qty(unlabeled)}{?It is/They are} labeled by {?its/their} character value.",
             "ignored_arg")
  }

  ## ---- Within-replicate test/reference ratios -----------------------------
  wide <- data
  ratio_vars <- character(0)
  if (isTRUE(ratio)) {
    rep_key <- as.character(data[[rep_var_str]])
    if (any(is.na(rep_key))) {
      pmx_abort("Column {.var {rep_var_str}} must not contain {.code NA}.", "bad_data")
    }
    reps <- unique(rep_key)
    n_ref_per <- tabulate(match(rep_key[is_ref], reps), nbins = length(reps))
    bad_rep <- n_ref_per != 1L
    if (any(bad_rep)) {
      bad_reps <- paste0(reps[bad_rep], " (", n_ref_per[bad_rep], " found)")
      pmx_abort(c(
        "Each replicate must contain exactly one reference-scenario row.",
        "x" = "{cli::qty(bad_reps)}{?This value/These values} of {.var {rep_var_str}} {?does/do} not: {.val {bad_reps}}."
      ), "bad_data")
    }
    ref_idx <- which(is_ref)
    denom_idx <- ref_idx[match(rep_key, rep_key[ref_idx])]
    ratio_vars <- paste0(metric_vars, ratio_suffix)
    for (i in seq_along(metric_vars)) {
      wide[[ratio_vars[i]]] <- data[[metric_vars[i]]] / data[[metric_vars[i]]][denom_idx]
    }
  }

  ## ---- Assemble the long frame -------------------------------------------
  out_vars <- c(
    metric_name_var_str, metric_value_var_str,
    cov_name_var_str, cov_level_var_str
  )
  passthrough <- setdiff(names(data), c(metric_vars, out_vars))
  clobbered <- intersect(names(data), out_vars)
  if (length(clobbered) > 0) {
    pmx_warn(c(
      "{cli::qty(clobbered)}{?This column/These columns} of {.arg data} {?is/are} replaced by output columns of the same name: {.var {clobbered}}.",
      "i" = "Rename {cli::qty(clobbered)}{?it/them} in {.arg data}, or choose different output column names."
    ), "overwrite")
  }

  cov_name_col <- ifelse(is_ref, cov_name_ref, which_cov)
  cov_level_col <- ifelse(is_ref, cov_name_ref, cov_level)

  stacked_vars <- c(metric_vars, ratio_vars)
  blocks <- lapply(seq_along(stacked_vars), function(i) {
    b <- wide[, passthrough, drop = FALSE]
    b[[metric_name_var_str]] <- stacked_vars[i]
    b[[metric_value_var_str]] <- wide[[stacked_vars[i]]]
    b[[cov_name_var_str]] <- cov_name_col
    b[[cov_level_var_str]] <- cov_level_col
    b$.src_row <- seq_len(nrow(wide))
    b$.src_metric <- i
    b
  })

  ## Order by source row then metric, so each input row's metrics stay
  ## together (the row-major order a wide-to-long pivot produces).
  out <- dplyr::bind_rows(blocks)
  out <- out[order(out$.src_row, out$.src_metric), , drop = FALSE]
  out$.src_row <- NULL
  out$.src_metric <- NULL
  rownames(out) <- NULL
  out <- as.data.frame(out)

  attr(out, "cov_level_ref") <- cov_level_ref
  out
}


#' Internal helper: covariate values as character, never in scientific
#' notation
#'
#' `as.character()` writes doubles of 1e5 and above as `"1e+05"` but integers
#' as `"100000"`, so an integer column would not match a double reference
#' value, and level labels would read `"1e+05"`. Numerics are written in fixed
#' notation (up to 15 significant digits) instead; other types use
#' `as.character()`.
#'
#' @param x A vector.
#' @return A character vector, `NA` where `x` is `NA`.
#' @keywords internal
#' @noRd
value_chr <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  out <- trimws(formatC(as.double(x), digits = 15, format = "fg"))
  out[is.na(x)] <- NA_character_
  out
}
