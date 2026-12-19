#' Most common value of a vector
#'
#' Returns the most frequent non-missing value. Ties are broken by taking the
#' smallest value (numerically, alphabetically, or by level order for
#' factors). Missing values are never the mode.
#'
#' @param x A vector.
#' @param print_output If `TRUE`, report the number and percentage of missing
#'   values as a message.
#'
#' @return A length-one vector of the same type as `x`; `NA` of that type if
#'   `x` has no non-missing values.
#'
#' @examples
#' svy_mode(c(1, 2, 2, 3, NA))
#' svy_mode(c("b", "a", "b", "a"))   # tie: "a"
#'
#' @family data and target preparation
#' @export
svy_mode <- function(x, print_output = FALSE) {

  check_flag(print_output)

  if (print_output) {
    n_miss <- sum(is.na(x))
    pct <- if (length(x) > 0) round(mean(is.na(x)) * 100, 2) else 0
    cli::cli_inform("Missing cases: {n_miss} ({pct}%)")
  }

  x <- x[!is.na(x)]
  if (length(x) == 0) return(x[NA_integer_])

  ux <- unique(x)
  freqs <- tabulate(match(x, ux))
  modes <- ux[freqs == max(freqs)]
  if (length(modes) == 1) modes else sort(modes)[1]
}

#' Unique values of a vector
#'
#' @param x A vector.
#' @param na_rm If `TRUE`, missing values are dropped.
#' @param sort If `TRUE`, values are sorted (by level order for factors), with
#'   any `NA` last.
#'
#' @return A vector of the unique values of `x`.
#'
#' @examples
#' svy_unique(c(3, 1, NA, 3, 2))
#' svy_unique(c(3, 1, NA, 3, 2), na_rm = FALSE)
#'
#' @family data and target preparation
#' @export
svy_unique <- function(x, na_rm = TRUE, sort = TRUE) {
  check_flag(na_rm)
  check_flag(sort)
  res <- unique(x)
  if (na_rm) res <- res[!is.na(res)]
  if (sort) res <- sort(res, na.last = TRUE)
  res
}
