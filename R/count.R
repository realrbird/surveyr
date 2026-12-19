#' Count cases by one or more variables
#'
#' Counts cases (or sums a weight) for every combination of `vars`, and adds a
#' percentage column `Freq`. With a single factor and `.drop = FALSE` the
#' result has the same shape as a target table (a column named for the
#' variable, plus `Freq`), so it can be used directly as a target.
#'
#' `haven_labelled` columns are converted to factors with
#' `haven::as_factor(levels = "both")` so that every label is counted; this
#' needs the haven package.
#'
#' @param data A data frame or tibble.
#' @param vars A character vector of column names to count by.
#' @param wt Optional name of a numeric column to sum instead of counting
#'   cases. `NULL` counts cases.
#' @param .drop If `FALSE`, every level of every factor in `vars` appears,
#'   including combinations with no cases (shown as 0). If `TRUE`, only
#'   combinations that occur in the data appear.
#' @param na_rm If `TRUE`, cases with a missing value on any of `vars` are
#'   removed before counting, so `Freq` is a percentage of non-missing cases.
#'   If `FALSE`, `NA` is counted as its own value.
#'
#' @return A tibble with one column per variable in `vars`, then `n` (the count
#'   or weighted sum) and `Freq` (the percentage of the total, summing to 100).
#'
#' @examples
#' data(survey_df)
#' svy_count(survey_df, "region")
#' svy_count(survey_df, c("age_group", "sex_group"), wt = "WEIGHT")
#'
#' @family data and target preparation
#' @export
svy_count <- function(data, vars, wt = NULL, .drop = FALSE, na_rm = TRUE) {

  check_data(data)
  check_columns(data, vars)
  check_flag(.drop)
  check_flag(na_rm)

  w <- if (is.null(wt)) {
    rep(1, nrow(data))
  } else {
    if (!is.character(wt) || length(wt) != 1L || is.na(wt)) {
      cli::cli_abort("{.arg wt} must be a single column name, or {.code NULL}.",
                     class = "surveyr_error_type")
    }
    check_columns(data, wt)
    check_weight_vector(data[[wt]], arg = wt)
    data[[wt]]
  }

  cols <- lapply(vars, function(v) as_countable(data[[v]], v))
  names(cols) <- vars

  if (na_rm) {
    keep <- Reduce(`&`, lapply(cols, function(x) !is.na(x)))
    cols <- lapply(cols, function(x) x[keep])
    w <- w[keep]
  }

  # The values each variable can take, in display order.
  sets <- lapply(cols, function(x) {
    vals <- if (is.factor(x)) {
      lv <- if (.drop) levels(x)[levels(x) %in% as.character(x)] else levels(x)
      factor(lv, levels = levels(x))
    } else {
      sort(unique(x[!is.na(x)]))
    }
    if (anyNA(x)) vals <- c(vals, vals[NA_integer_])
    vals
  })

  # Index of each case's value within its set, then one key per combination.
  idx <- Map(function(x, s) match(x, s, incomparables = FALSE), cols, sets)
  case_key <- do.call(paste, c(idx, sep = "\r"))

  if (.drop) {
    present <- unique(do.call(cbind, idx))
    present <- present[do.call(order, as.data.frame(present)), , drop = FALSE]
    grid <- as.data.frame(present)
  } else {
    # expand.grid varies its first argument fastest; reverse so the first
    # variable varies slowest, as in a sorted count.
    grid <- rev(expand.grid(rev(lapply(sets, seq_along)), KEEP.OUT.ATTRS = FALSE))
  }
  names(grid) <- vars
  grid_key <- do.call(paste, c(as.list(grid), sep = "\r"))

  totals <- tapply(w, factor(case_key, levels = unique(c(grid_key, case_key))), sum)
  n <- as.numeric(totals[grid_key])
  n[is.na(n)] <- 0

  out <- lapply(vars, function(v) sets[[v]][grid[[v]]])
  names(out) <- vars
  out <- tibble::as_tibble(out)
  out$n <- n
  out$Freq <- if (sum(n) > 0) n / sum(n) * 100 else rep(NA_real_, length(n))
  out
}

#' Count cases for several sets of variables
#'
#' Applies [svy_count()] to each element of `var_list`.
#'
#' @inheritParams svy_count
#' @param var_list A list of character vectors, each a set of variables to
#'   count by. Unnamed elements are named after their variables, joined with
#'   `"_"`.
#'
#' @return A named list of tibbles, one per element of `var_list`.
#'
#' @examples
#' data(survey_df)
#' svy_counts(survey_df, list("age_group", "region", c("age_group", "sex_group")))
#'
#' @family data and target preparation
#' @export
svy_counts <- function(data, var_list, wt = NULL, .drop = FALSE, na_rm = TRUE) {

  check_data(data)
  if (!is.list(var_list) || inherits(var_list, "data.frame") || length(var_list) == 0) {
    cli::cli_abort("{.arg var_list} must be a non-empty list of character vectors.",
                   class = "surveyr_error_type")
  }

  nms <- names(var_list)
  if (is.null(nms)) nms <- rep("", length(var_list))
  auto <- vapply(var_list, function(v) paste(v, collapse = "_"), character(1))
  nms[is.na(nms) | nms == ""] <- auto[is.na(nms) | nms == ""]

  out <- lapply(var_list, function(v) {
    svy_count(data, v, wt = wt, .drop = .drop, na_rm = na_rm)
  })
  names(out) <- nms
  out
}

# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' Convert a labelled vector to a factor for counting; leave others alone
#' @keywords internal
#' @noRd
as_countable <- function(x, v, call = rlang::caller_env()) {
  if (inherits(x, "haven_labelled")) {
    if (!requireNamespace("haven", quietly = TRUE)) {
      cli::cli_abort(
        c("Column {.val {v}} is a labelled vector and the {.pkg haven} package is needed to count it.",
          "i" = 'Install it with {.code install.packages("haven")}, or convert the column to a factor first.'),
        class = "surveyr_error_dependency", call = call
      )
    }
    return(haven::as_factor(x, levels = "both"))
  }
  x
}

#' @keywords internal
#' @noRd
check_flag <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort("{.arg {arg}} must be {.val TRUE} or {.val FALSE}.",
                   class = "surveyr_error_type", call = call)
  }
  invisible(x)
}
