#' Internal validation helpers
#'
#' All user-facing errors in surveyr are raised through these helpers so that
#' messages are consistent and carry a condition class callers can catch.
#'
#' @name utils-checks
#' @keywords internal
NULL

#' Check that a vector is numeric with no missing values
#' @keywords internal
#' @noRd
check_weight_vector <- function(x,
                                arg = rlang::caller_arg(x),
                                allow_zero = TRUE,
                                call = rlang::caller_env()) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      c("{.arg {arg}} must be a numeric vector.",
        "x" = "Got {.cls {class(x)[1]}}."),
      class = "surveyr_error_type", call = call
    )
  }
  if (anyNA(x)) {
    n_na <- sum(is.na(x))
    cli::cli_abort(
      c("{.arg {arg}} must not contain missing values.",
        "x" = "Found {n_na} {.val NA} value{?s}."),
      class = "surveyr_error_missing", call = call
    )
  }
  if (any(!is.finite(x))) {
    cli::cli_abort(
      "{.arg {arg}} contains non-finite values.",
      class = "surveyr_error_value", call = call
    )
  }
  if (any(x < 0)) {
    cli::cli_abort(
      "{.arg {arg}} contains negative values.",
      class = "surveyr_error_value", call = call
    )
  }
  if (!allow_zero && any(x == 0)) {
    cli::cli_abort(
      "{.arg {arg}} contains zero values, which cannot be used as base weights.",
      class = "surveyr_error_value", call = call
    )
  }
  invisible(x)
}

#' Check that `data` is a data frame with rows
#' @keywords internal
#' @noRd
check_data <- function(data, arg = rlang::caller_arg(data), call = rlang::caller_env()) {
  if (!inherits(data, "data.frame")) {
    cli::cli_abort(
      c("{.arg {arg}} must be a data frame or tibble.",
        "x" = "Got {.cls {class(data)[1]}}."),
      class = "surveyr_error_type", call = call
    )
  }
  if (nrow(data) == 0) {
    cli::cli_abort(
      "{.arg {arg}} has no rows.",
      class = "surveyr_error_value", call = call
    )
  }
  invisible(data)
}

#' Resolve and validate the `base_weight` argument
#'
#' `base_weight` is required and must name a numeric column in the data. A
#' numeric constant is deliberately not accepted: if every case should start at
#' the same weight, the user creates that column explicitly so that the
#' starting point is visible in the data rather than implied by a default.
#'
#' @keywords internal
#' @noRd
check_base_weight <- function(data, base_weight, call = rlang::caller_env()) {

  if (missing(base_weight) || is.null(base_weight)) {
    cli::cli_abort(
      c("{.arg base_weight} is required.",
        "i" = "Supply the name of a numeric column in {.arg data} holding the starting weights.",
        "i" = "For an unweighted sample, add a column of 1s first, e.g. {.code data$base_wt <- 1}."),
      class = "surveyr_error_missing_arg", call = call
    )
  }

  if (is.numeric(base_weight)) {
    cli::cli_abort(
      c("{.arg base_weight} must be a column name, not a number.",
        "i" = "Add the column to {.arg data} first, e.g. {.code data$base_wt <- 1}, then pass {.code base_weight = \"base_wt\"}."),
      class = "surveyr_error_type", call = call
    )
  }

  if (!is.character(base_weight) || length(base_weight) != 1L || is.na(base_weight)) {
    cli::cli_abort(
      c("{.arg base_weight} must be a single column name.",
        "x" = "Got {.cls {class(base_weight)[1]}} of length {length(base_weight)}."),
      class = "surveyr_error_type", call = call
    )
  }

  if (!base_weight %in% names(data)) {
    cli::cli_abort(
      c("Column {.val {base_weight}} not found in {.arg data}.",
        "i" = "Available columns: {.val {names(data)}}."),
      class = "surveyr_error_missing_col", call = call
    )
  }

  check_weight_vector(
    data[[base_weight]], arg = base_weight,
    allow_zero = FALSE, call = call
  )

  invisible(base_weight)
}

#' Validate a proportion-like scalar
#' @keywords internal
#' @noRd
check_proportion <- function(x,
                             arg = rlang::caller_arg(x),
                             call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > 1) {
    cli::cli_abort(
      "{.arg {arg}} must be a single number between 0 and 1.",
      class = "surveyr_error_value", call = call
    )
  }
  invisible(x)
}

#' Require an argument to be supplied
#' @keywords internal
#' @noRd
check_required <- function(x, arg, hint = NULL, call = rlang::caller_env()) {
  if (missing(x) || is.null(x)) {
    cli::cli_abort(
      c("{.arg {arg}} is required and has no default.",
        if (!is.null(hint)) c("i" = hint) else NULL),
      class = "surveyr_error_missing_arg", call = call
    )
  }
  invisible(x)
}

#' Validate raking solver controls
#' @keywords internal
#' @noRd
check_solver <- function(maxit, epsilon, call = rlang::caller_env()) {
  if (!is.numeric(maxit) || length(maxit) != 1L || is.na(maxit) || maxit < 1) {
    cli::cli_abort("{.arg maxit} must be a single number of at least 1.",
                   class = "surveyr_error_value", call = call)
  }
  if (!is.numeric(epsilon) || length(epsilon) != 1L || is.na(epsilon) || epsilon <= 0) {
    cli::cli_abort("{.arg epsilon} must be a single positive number.",
                   class = "surveyr_error_value", call = call)
  }
  invisible(TRUE)
}

#' Check that `vars` is a character vector of columns present in `data`
#' @keywords internal
#' @noRd
check_columns <- function(data, vars, arg = rlang::caller_arg(vars),
                          call = rlang::caller_env()) {
  if (!is.character(vars) || length(vars) == 0 || anyNA(vars)) {
    cli::cli_abort("{.arg {arg}} must be a character vector of column names.",
                   class = "surveyr_error_type", call = call)
  }
  miss <- setdiff(vars, names(data))
  if (length(miss) > 0) {
    cli::cli_abort(
      c("Column{?s} {.val {miss}} not found in {.arg data}.",
        "i" = "Available columns: {.val {names(data)}}."),
      class = "surveyr_error_missing_col", call = call
    )
  }
  invisible(vars)
}
