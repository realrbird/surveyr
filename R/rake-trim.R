#' Rake and trim until both the targets and the caps hold
#'
#' Rakes to the targets, trims the weights to the caps, then rakes again using
#' the trimmed weights as the base, repeating until the raked weights fall
#' within the caps. The result hits every target *and* respects the caps (to
#' within `tol`). This replaces `svy_rake_with_trim()`, which ran a fixed
#' number of iterations without checking whether it had converged.
#'
#' Quantile caps are computed once, from the weights produced by the first
#' rake, and then held fixed as absolute caps. Recomputing a quantile on every
#' pass would always trim the same share of cases and could never converge.
#'
#' Raked weights are normalised to a mean of 1 (they sum to the number of
#' cases), so absolute caps are on that scale: `max_weight = 5` means five
#' times the average weight.
#'
#' @inheritParams svy_rake
#' @param lower_quantile,upper_quantile Quantile cut points in `[0, 1]` of the
#'   first-pass raked weights. Use `NULL` for no quantile cap on that side.
#' @param min_weight,max_weight Absolute caps on the normalised weights. Use
#'   `NULL` for none. When both a quantile and an absolute cap are given for a
#'   side, the tighter one applies. At least one of the four must be supplied.
#' @param max_iter Maximum number of rake-and-trim passes.
#' @param tol Relative tolerance for the caps: weights within `tol` of a cap
#'   count as respecting it.
#'
#' @return A numeric vector of weights with `nrow(data)` elements, in the same
#'   order as `data`, summing to the number of cases (within each group when
#'   `.by` is used).
#'
#' @section Errors:
#' If the caps and the targets cannot both be met within `max_iter` passes,
#' an error of class `surveyr_error_converge` is thrown. Loosen the caps,
#' raise `max_iter`, or collapse sparse target categories.
#'
#' @seealso [svy_rake()], [svy_trim()], and [svy_rake_optimize()], which
#'   relaxes the targets instead of erroring when caps and targets conflict;
#'   `vignette("trimming")` compares the trimming approaches.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' survey_df$BASE_WT <- 1
#'
#' w <- svy_rake_trim(survey_df, target_list, base_weight = "BASE_WT",
#'                    min_weight = 0.3, max_weight = 3)
#' range(w)
#'
#' @family weighting functions
#' @export
svy_rake_trim <- function(data,
                          targets,
                          base_weight,
                          lower_quantile = NULL,
                          upper_quantile = NULL,
                          min_weight = NULL,
                          max_weight = NULL,
                          .by = NULL,
                          max_iter = 50L,
                          tol = 1e-4,
                          maxit = 100L,
                          epsilon = 1e-8) {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")
  base_weight <- check_base_weight(data, if (missing(base_weight)) NULL else base_weight)
  check_solver(maxit, epsilon)
  check_iter_tol(max_iter, tol)
  pts <- resolve_trim_args(lower_quantile, upper_quantile, min_weight, max_weight)

  by_cols <- eval_by(data, rlang::enquo(.by))
  call <- rlang::current_env()

  rake_by(
    data, targets, by_cols, data[[base_weight]],
    fun = function(d, tg, bw, grouped, group_label) {
      rake_trim_block(d, tg, bw, pts,
                      max_iter = max_iter, tol = tol,
                      maxit = maxit, epsilon = epsilon,
                      grouped = grouped, group_label = group_label, call = call)
    }
  )
}

# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' @keywords internal
#' @noRd
check_iter_tol <- function(max_iter, tol, call = rlang::caller_env()) {
  if (!is.numeric(max_iter) || length(max_iter) != 1L || is.na(max_iter) || max_iter < 1) {
    cli::cli_abort("{.arg max_iter} must be a single number of at least 1.",
                   class = "surveyr_error_value", call = call)
  }
  if (!is.numeric(tol) || length(tol) != 1L || is.na(tol) || tol <= 0) {
    cli::cli_abort("{.arg tol} must be a single positive number.",
                   class = "surveyr_error_value", call = call)
  }
  invisible(TRUE)
}

#' Rake and trim one block until the caps hold
#' @keywords internal
#' @noRd
rake_trim_block <- function(data, targets, bw, pts,
                            max_iter, tol, maxit, epsilon,
                            grouped = FALSE, group_label = NULL,
                            call = rlang::caller_env()) {

  where <- if (is.null(group_label)) "" else sprintf(" in group '%s'", group_label)

  w <- rake_block(data, targets, bw, maxit = maxit, epsilon = epsilon,
                  grouped = grouped, group_label = group_label, call = call)

  # Fix the caps once, from the first-pass raked weights.
  b <- trim_bounds(w, pts)
  if (b$lower >= b$upper) {
    cli::cli_abort(
      c(paste0("The lower cap is not below the upper cap{where}."),
        "x" = "Lower cap {signif(b$lower, 4)}, upper cap {signif(b$upper, 4)}."),
      class = "surveyr_error_value", call = call
    )
  }

  within_caps <- function(w) {
    all(w >= b$lower * (1 - tol)) && all(w <= b$upper * (1 + tol))
  }

  for (i in seq_len(max_iter)) {
    if (within_caps(w)) return(w)
    trimmed <- pmin(pmax(w, b$lower), b$upper)
    w <- rake_block(data, targets, trimmed, maxit = maxit, epsilon = epsilon,
                    grouped = grouped, group_label = group_label, call = call)
  }
  if (within_caps(w)) return(w)

  cli::cli_abort(
    c(paste0("Raking and trimming did not converge{where} after {max_iter} pass{?es}."),
      "x" = "The weights cannot hit the targets and stay within [{signif(b$lower, 4)}, {signif(b$upper, 4)}].",
      "i" = "Loosen the caps, raise {.arg max_iter}, or collapse sparse target categories."),
    class = "surveyr_error_converge", call = call
  )
}
