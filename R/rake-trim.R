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
#' @seealso [svy_rake()], [svy_trim()], [svy_rake_optimize()].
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

#' Rake to targets with the weights tightened until a statistic is met
#'
#' Finds the loosest upper cap on the weights for which [svy_rake_trim()]
#' produces weights meeting `max_deff` and/or `max_wt_ratio`, so that no more
#' trimming is done than the constraints require. If plain raking already
#' meets them, the raked weights are returned untrimmed.
#'
#' The cap is found by bisection between the largest raked weight (no
#' trimming) and the tightest cap that still converges. With `.by`, each group
#' is optimised separately, so the constraints hold within every group.
#'
#' Only the upper tail is capped. If `max_wt_ratio` cannot be reached that way
#' because some weights are very small, use [svy_rake_trim()] with a
#' `min_weight` as well.
#'
#' @inheritParams svy_rake_trim
#' @param max_deff Maximum allowed Kish design effect. `NULL` for no limit.
#' @param max_wt_ratio Maximum allowed ratio of the largest to the smallest
#'   weight. `NULL` for no limit. At least one of `max_deff` and
#'   `max_wt_ratio` must be supplied.
#'
#' @return A numeric vector of weights, as for [svy_rake_trim()].
#'
#' @section Errors:
#' If the constraints cannot be met by any cap that still lets raking hit the
#' targets, an error of class `surveyr_error_optimize` is thrown.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' survey_df$BASE_WT <- survey_df$WEIGHT
#'
#' w <- svy_rake_optimize(survey_df, target_list, base_weight = "BASE_WT",
#'                        max_deff = 1.5)
#' svy_stats(w, conf_level = 0.95, p = 0.5)$deff
#'
#' @export
svy_rake_optimize <- function(data,
                              targets,
                              base_weight,
                              max_deff = NULL,
                              max_wt_ratio = NULL,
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

  if (is.null(max_deff) && is.null(max_wt_ratio)) {
    cli::cli_abort(
      c("No constraint was given.",
        "i" = "Supply {.arg max_deff}, {.arg max_wt_ratio}, or both."),
      class = "surveyr_error_missing_arg"
    )
  }
  if (!is.null(max_deff) &&
      (!is.numeric(max_deff) || length(max_deff) != 1L || is.na(max_deff) || max_deff < 1)) {
    cli::cli_abort("{.arg max_deff} must be a single number of at least 1.",
                   class = "surveyr_error_value")
  }
  if (!is.null(max_wt_ratio) &&
      (!is.numeric(max_wt_ratio) || length(max_wt_ratio) != 1L ||
       is.na(max_wt_ratio) || max_wt_ratio < 1)) {
    cli::cli_abort("{.arg max_wt_ratio} must be a single number of at least 1.",
                   class = "surveyr_error_value")
  }

  by_cols <- eval_by(data, rlang::enquo(.by))
  call <- rlang::current_env()

  rake_by(
    data, targets, by_cols, data[[base_weight]],
    fun = function(d, tg, bw, grouped, group_label) {
      optimize_block(d, tg, bw,
                     max_deff = max_deff, max_wt_ratio = max_wt_ratio,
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

#' Find the loosest upper cap meeting the constraints, for one block
#' @keywords internal
#' @noRd
optimize_block <- function(data, targets, bw,
                           max_deff, max_wt_ratio,
                           max_iter, tol, maxit, epsilon,
                           grouped = FALSE, group_label = NULL,
                           call = rlang::caller_env()) {

  where <- if (is.null(group_label)) "" else sprintf(" in group '%s'", group_label)

  meets <- function(w) {
    deff <- length(w) * sum(w^2) / sum(w)^2
    ratio <- max(w) / min(w)
    (is.null(max_deff) || deff <= max_deff) &&
      (is.null(max_wt_ratio) || ratio <= max_wt_ratio)
  }

  w0 <- rake_block(data, targets, bw, maxit = maxit, epsilon = epsilon,
                   grouped = grouped, group_label = group_label, call = call)
  if (meets(w0)) return(w0)

  # Weights at a given upper cap, or NULL when that cap cannot be reached.
  at_cap <- function(cap) {
    pts <- list(lq = NULL, uq = NULL, minw = NULL, maxw = cap)
    tryCatch(
      rake_trim_block(data, targets, bw, pts,
                      max_iter = max_iter, tol = tol,
                      maxit = maxit, epsilon = epsilon,
                      grouped = grouped, group_label = group_label, call = call),
      surveyr_error_converge = function(e) NULL
    )
  }

  # Weights have mean 1, so the cap lives between 1 and the largest weight.
  # Step towards 1 until a cap meets the constraints.
  bad <- max(w0)
  good <- NULL
  best <- NULL
  cap <- bad
  for (i in seq_len(40)) {
    cap <- 1 + (cap - 1) / 2
    w <- at_cap(cap)
    if (is.null(w)) break
    if (meets(w)) {
      good <- cap
      best <- w
      break
    }
    bad <- cap
  }

  if (is.null(good)) {
    cli::cli_abort(
      c(paste0("Could not meet the constraints{where}."),
        "x" = "No upper cap lets raking hit the targets while meeting {.arg max_deff}/{.arg max_wt_ratio}.",
        "i" = "Relax the constraints, collapse sparse target categories, or use {.fn svy_rake_trim} with a {.arg min_weight}."),
      class = "surveyr_error_optimize", call = call
    )
  }

  # Bisect between the loosest failing cap and the tightest passing one.
  for (i in seq_len(30)) {
    if ((bad - good) / good < 1e-4) break
    mid <- (bad + good) / 2
    w <- at_cap(mid)
    if (!is.null(w) && meets(w)) {
      good <- mid
      best <- w
    } else {
      bad <- mid
    }
  }

  best
}
