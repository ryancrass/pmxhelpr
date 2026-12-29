#' Internal helper: Resolve function input conflicts to standard internal string constants
#'
#' Resolves a column argument to a string, in this order: a string literal is
#' used as is; a bare name found in `cols` is that column; otherwise the
#' expression is evaluated and a string result is used (so a variable holding
#' a column name works); failing that, a bare name is used as the column name.
#' A `c()` call resolves each of its elements by these rules, so several
#' columns can be given as `c(FOOD, DOSE)` or `c("FOOD", "DOSE")`.
#'
#' @param quo Function argument as a quosure (wrapped in rlang::ensym)
#' @param nullable Logical argument specifying if the argument may be `NULL`.
#'    Default is `FALSE`.
#' @param cols Names the argument is looked up in (e.g., `names(data)`, or a
#'    model's outputs), so a bare name matching one of them is never replaced
#'    by a same-named variable. `NULL` (default) skips that check.
#' @param multiple Logical. When `FALSE` (default), the resolved value (unless
#'    `NULL` with `nullable = TRUE`) must be a single non-empty, non-`NA`
#'    string. Set `TRUE` for arguments that accept multiple columns (e.g.,
#'    `strat_var`).
#' @param call The call reported in the error.
#'
#' @return A character vector of column names (length 1 unless `multiple = TRUE`),
#'    or `NULL` when `nullable = TRUE`.
#' @keywords internal
#' @examples
#' f <- function(x = DV) pmxhelpr:::resolve_var(rlang::enquo(x))
#' f()
#' f("ODV")
#' f(CONC)
#' fm <- function(x) pmxhelpr:::resolve_var(rlang::enquo(x), multiple = TRUE)
#' fm(c(FOOD, "DOSE"))
#'
resolve_var <- function(quo, nullable = FALSE, cols = NULL, multiple = FALSE,
                        call = rlang::caller_env()) {
  expr <- rlang::quo_get_expr(quo)
  out <- if (is.character(expr)) {
    expr
  } else if (is.symbol(expr) && as.character(expr) %in% cols) {
    as.character(expr)
  } else if (rlang::is_call(expr, "c")) {
    env <- rlang::quo_get_env(quo)
    unlist(lapply(rlang::call_args(expr), function(arg) {
      resolve_var(rlang::new_quosure(arg, env), cols = cols, multiple = multiple, call = call)
    }), use.names = FALSE)
  } else {
    val <- tryCatch(
      list(value = rlang::eval_tidy(quo), ok = TRUE),
      error = function(e) list(value = NULL, ok = FALSE)
    )
    if (val$ok && is.null(val$value) && nullable) return(NULL)
    if (val$ok && is.character(val$value)) {
      val$value
    } else if (is.symbol(expr)) {
      as.character(expr)
    } else {
      pmx_abort("Column specification must be a name or string.", "bad_arg", call = call)
    }
  }
  if (!isTRUE(multiple) && (length(out) != 1L || is.na(out) || !nzchar(out))) {
    pmx_abort("Column specification must be a single non-empty name or string.",
              "bad_arg", call = call)
  }
  out
}


#' Internal helper: Standardize time variable names in a data.frame
#'
#' Renames columns in `data` to the standardized `TIME` and `NTIME` names.
#' When both time variables map to the same source column, the column is
#' renamed to `NTIME` and `TIME` is created as a copy (or vice versa if the
#' source is already named `TIME`).
#'
#' @param data Input data.frame.
#' @param time_var_str String name of the actual time column in `data`.
#' @param ntime_var_str String name of the nominal time column in `data`.
#'
#' @return A data.frame with standardized `TIME` and `NTIME` columns
#' @keywords internal
#' @examples
#' data <- dplyr::rename(data_sad, NTFD = NTIME)
#' c("TIME", "NTIME") %in% colnames(data)
#' data_std <- pmxhelpr:::df_prep_timevars(data, "TIME", "NTFD")
#' c("TIME", "NTIME") %in% colnames(data_std)
#'
df_prep_timevars <- function(data, time_var_str, ntime_var_str) {
  if (time_var_str == ntime_var_str) {
    data <- dplyr::rename(data, dplyr::any_of(c(NTIME = ntime_var_str)))
    if (!"TIME" %in% colnames(data)) data$TIME <- data$NTIME
  } else {
    data <- dplyr::rename(data, dplyr::any_of(c(TIME = time_var_str,
                                                 NTIME = ntime_var_str)))
  }
  data
}


#' Internal helper: Remove NULL entries from a list
#'
#' @param x A named list potentially containing NULL values.
#'
#' @return A list with all NULL entries removed
#' @keywords internal
#' @examples
#' pmxhelpr:::compact(list(a = 1, b = NULL, c = 3))
#'
compact <- function(x) x[!vapply(x, is.null, logical(1))]


