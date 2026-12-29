#' Add population predictions (`PRED`) to a data.frame
#'
#' @description  `df_mrgsim_addpred()` is a wrapper function for
#' [mrgsolve::mrgsim_df()] and [mrgsolve::zero_re()] that returns
#' a data.frame with the addition of a new variable (`PRED`).
#'
#' @param data Input dataset.
#' @param model `mrgsolve` model object.
#' @param ipred_output Name of the individual prediction output captured by
#'    `model`. It is simulated with random effects zeroed
#'    ([mrgsolve::zero_re()]) and returned as `PRED`. Accepts bare names or
#'    strings. Default is `IPRED`.
#' @param ... Additional arguments passed to [mrgsolve::mrgsim_df()]. A
#'    `carry_out` is merged with `ipred_output`. Arguments that change the
#'    number of output rows (e.g., `obsonly`) are an error, since `PRED` is
#'    matched to `data` by row.
#'
#' @param output_var `r lifecycle::badge("deprecated")` Use `ipred_output`.
#'
#' @family mrgsolve wrappers
#' @return A data.frame with the same number of rows as `data` and on additional
#'  numeric variable `PRED`.
#' @export df_mrgsim_addpred
#'
#' @examples
#' pkmodel <- model_mread_load(model = "pkmodel")
#' data <- df_mrgsim_addpred(data = dplyr::filter(data_sad, CMT != 3), model = pkmodel)
#'
df_mrgsim_addpred <- function(data,
                       model,
                       ipred_output = "IPRED",
                       ...,
                       output_var){

  check_mrgmod(model, "model")
  model_outputs <- mrgsolve::outvars(model)$capture
  ipred_output_q <- rlang::enquo(ipred_output)
  if (use_deprecated_arg(!missing(output_var), !missing(ipred_output), "df_mrgsim_addpred",
                         "output_var", "ipred_output")) {
    ipred_output_q <- rlang::enquo(output_var)
  }
  ipred_output_str <- resolve_var(ipred_output_q, cols = model_outputs)

  check_df(data, "data")
  check_capture(model, ipred_output_str, "model", "ipred_output")

  if ("PRED" %in% colnames(data)) {
    pmx_warn("{.arg data} already contains a {.var PRED} column; it will be overwritten.",
             "overwrite")
  }

  ## `...` goes to mrgsim_df(); a user `carry_out` is merged with the output
  ## captured as PRED rather than clashing with it.
  dots <- list(...)
  carry_out <- unique(c(ipred_output_str, dots$carry_out))
  dots$carry_out <- NULL
  sim <- do.call(mrgsolve::mrgsim_df, c(
    list(x = mrgsolve::zero_re(model), data = data, carry_out = carry_out),
    dots
  ))
  ## PRED is matched to `data` by row position.
  if (nrow(sim) != nrow(data)) {
    n_sim <- nrow(sim)
    n_data <- nrow(data)
    pmx_abort(c(
      "The simulation returned {n_sim} row{?s} for {n_data} row{?s} of {.arg data}.",
      "i" = "{.fn df_mrgsim_addpred} needs one output row per input row; drop arguments in {.arg ...} that add or remove rows (e.g., {.arg obsonly})."
    ), "bad_arg")
  }
  data$PRED <- sim[[ipred_output_str]]
  return(data)
}
