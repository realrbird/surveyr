#' Rake with trimming tightened until a design-effect or weight-ratio limit is met
#'
#' The legacy (0.0.0.9000) optimizer, ported. Tightens an upper cap on the
#' weights step by step until the raked-and-trimmed weights meet `max_deff`
#' and/or `max_wt_ratio`, and returns the first weights that do. Those limits
#' are the only requirement: the weights are **not** required to hit the
#' targets exactly, and whatever differences remain are accepted. Unlike
#' [svy_rake()] and [svy_rake_trim()], which always hit every target, check
#' the remaining differences with [svy_comps()].
#'
#' @section Algorithm:
#' 1. If the plain rake already meets the limits, it is returned unchanged,
#'    with every target hit exactly.
#' 2. Otherwise, for each upper cap from `max_weight_start` down to
#'    `max_weight_min` in steps of `step` (on weights with mean 1), the weights
#'    are raked, trimmed to the cap with the excess shared equally among the
#'    untrimmed cases (as `survey::trimWeights(strict = FALSE)` does), and used
#'    as the base for the next rake. After `max_iter` passes the trimmed
#'    weights are checked.
#' 3. The first cap whose weights meet the limits, judged by their Kish design
#'    effect and weight ratio as [svy_stats()] computes them, is returned. This
#'    is the loosest cap on the grid that works, so no more trimming is done
#'    than needed.
#'
#' `min_weight`, when given, is applied as a lower cap at every step, as the
#' legacy version did when `min_weight` was passed through `...`.
#'
#' Intermediate rakes use [survey::calibrate()] with `calfun = "raking"` (as
#' the legacy version did through `pewmethods`), which gives the same raking
#' solution as [survey::rake()] but is much faster with many target
#' variables. A cap at which raking fails is skipped.
#'
#' Differences from the legacy version: `base_weight` is a required column
#' name; when no cap meets the limits an error is thrown instead of a warning
#' and the strictest cap's weights; and nothing is printed.
#'
#' @inheritParams svy_rake_trim
#' @param max_deff Maximum allowed Kish design effect. `NULL` for no limit.
#' @param max_wt_ratio Maximum allowed ratio of the largest to the smallest
#'   weight. `NULL` for no limit. At least one of `max_deff` and
#'   `max_wt_ratio` must be supplied.
#' @param max_iter Number of rake-and-trim passes per cap. The legacy version
#'   used 10.
#' @param tol Not used. Kept so that existing calls still work.
#' @param min_weight Optional lower cap on the weights (mean-1 scale), applied
#'   at every cap.
#' @param max_weight_start,max_weight_min,step The legacy cap grid: from
#'   `max_weight_start` down to `max_weight_min` in steps of `step`, on weights
#'   with mean 1. The legacy defaults were 5, 1.5 and 0.1.
#'
#' @return A numeric vector of positive weights with `nrow(data)` elements, in
#'   the same order as `data`, summing to the number of cases (within each
#'   group when `.by` is used). With `.by`, each group is optimised separately,
#'   so the limits hold within every group; the design effect of the combined
#'   weights after [svy_project()] can be higher.
#'
#' @section Errors:
#' An error is thrown only if the inputs are invalid, or if no candidate meets
#' the limits (class `surveyr_error_optimize`).
#'
#' @seealso [svy_comps()] to see how far each target is from the weighted
#'   result, [svy_rake_trim()] for exact raking within fixed caps.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' survey_df$BASE_WT <- survey_df$WEIGHT
#'
#' # These weights are close to even, so use a finer cap grid than the
#' # legacy default of 5 down to 1.5.
#' w <- svy_rake_optimize(survey_df, target_list, base_weight = "BASE_WT",
#'                        max_wt_ratio = 1.8,
#'                        max_weight_start = 1.4, max_weight_min = 1.05,
#'                        step = 0.05)
#' svy_stats(w, conf_level = 0.95, p = 0.5)$wt_ratio
#' max(abs(svy_comps(survey_df, target_list, weights = w)$target_wt_diff))
#'
#' @export
svy_rake_optimize <- function(data,
                              targets,
                              base_weight,
                              max_deff = NULL,
                              max_wt_ratio = NULL,
                              .by = NULL,
                              max_iter = 10L,
                              tol = 1e-4,
                              maxit = 100L,
                              epsilon = 1e-8,
                              min_weight = NULL,
                              max_weight_start = 5,
                              max_weight_min = 1.5,
                              step = 0.1) {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")
  base_weight <- check_base_weight(data, if (missing(base_weight)) NULL else base_weight)
  check_solver(maxit, epsilon)
  check_iter_tol(max_iter, tol)
  ctl <- check_optimize_args(max_deff, max_wt_ratio, min_weight,
                             max_weight_start, max_weight_min, step)

  by_cols <- eval_by(data, rlang::enquo(.by))
  call <- rlang::current_env()

  rake_by(
    data, targets, by_cols, data[[base_weight]],
    fun = function(d, tg, bw, grouped, group_label) {
      optimize_search(d, tg, bw, ctl,
                      max_iter = max_iter, maxit = maxit, epsilon = epsilon,
                      grouped = grouped, group_label = group_label,
                      call = call)$weights
    }
  )
}

# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' Validate the optimizer's limits and grid, and bundle them
#' @keywords internal
#' @noRd
check_optimize_args <- function(max_deff, max_wt_ratio, min_weight,
                                max_weight_start, max_weight_min, step,
                                call = rlang::caller_env()) {

  if (is.null(max_deff) && is.null(max_wt_ratio)) {
    cli::cli_abort(
      c("No constraint was given.",
        "i" = "Supply {.arg max_deff}, {.arg max_wt_ratio}, or both."),
      class = "surveyr_error_missing_arg", call = call
    )
  }
  is_num1 <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x)

  if (!is.null(max_deff) && (!is_num1(max_deff) || max_deff < 1)) {
    cli::cli_abort("{.arg max_deff} must be a single number of at least 1.",
                   class = "surveyr_error_value", call = call)
  }
  if (!is.null(max_wt_ratio) && (!is_num1(max_wt_ratio) || max_wt_ratio < 1)) {
    cli::cli_abort("{.arg max_wt_ratio} must be a single number of at least 1.",
                   class = "surveyr_error_value", call = call)
  }
  if (!is.null(min_weight) && (!is_num1(min_weight) || min_weight <= 0 || min_weight >= 1)) {
    cli::cli_abort(
      c("{.arg min_weight} must be a single number between 0 and 1.",
        "i" = "Weights are on a mean-1 scale, so a lower cap of 1 or more would raise every weight."),
      class = "surveyr_error_value", call = call
    )
  }
  if (!is_num1(max_weight_min) || max_weight_min <= 1) {
    cli::cli_abort(
      c("{.arg max_weight_min} must be a single number greater than 1.",
        "i" = "Weights are on a mean-1 scale, so an upper cap of 1 or less is impossible."),
      class = "surveyr_error_value", call = call
    )
  }
  if (!is_num1(max_weight_start) || max_weight_start < max_weight_min) {
    cli::cli_abort("{.arg max_weight_start} must be a single number no smaller than {.arg max_weight_min}.",
                   class = "surveyr_error_value", call = call)
  }
  if (!is_num1(step) || step <= 0) {
    cli::cli_abort("{.arg step} must be a single positive number.",
                   class = "surveyr_error_value", call = call)
  }

  list(max_deff = max_deff, max_wt_ratio = max_wt_ratio, min_weight = min_weight,
       start = max_weight_start, floor = max_weight_min, step = step)
}

#' Find the first cap, going down, whose weights meet the limits, for one block
#'
#' @return A list with `weights` (the selected weights) and `candidates` (a
#'   tibble with one row per cap tried: `upper`, `deff`, `wt_ratio`,
#'   `feasible`; the plain rake has `upper = Inf`).
#' @keywords internal
#' @noRd
optimize_search <- function(data, targets, bw, ctl,
                            max_iter, maxit, epsilon,
                            grouped = FALSE, group_label = NULL,
                            call = rlang::caller_env()) {

  where <- if (is.null(group_label)) "" else sprintf(" in group '%s'", group_label)
  n <- length(bw)

  meets <- function(s) {
    (is.null(ctl$max_deff) || s$deff <= ctl$max_deff) &&
      (is.null(ctl$max_wt_ratio) || s$ratio <= ctl$max_wt_ratio)
  }
  rows <- list()
  record <- function(upper, s, ok) {
    rows[[length(rows) + 1L]] <<- list(upper = upper, deff = s$deff,
                                       wt_ratio = s$ratio, feasible = ok)
  }

  # The plain rake: validates the data and targets. If it already meets the
  # limits no trimming is needed.
  w0 <- rake_block(data, targets, bw, maxit = maxit, epsilon = epsilon,
                   grouped = grouped, group_label = group_label, call = call)
  s0 <- weight_shape(w0)
  record(Inf, s0, meets(s0))
  if (meets(s0)) {
    return(list(weights = w0, candidates = candidate_table(rows)))
  }

  fast_rake <- make_fast_raker(data, targets, maxit = maxit, epsilon = epsilon)
  lower <- if (is.null(ctl$min_weight)) NA_real_ else ctl$min_weight
  caps <- round(seq(ctl$start, ctl$floor, by = -ctl$step), 10)
  if (!is.na(lower)) caps <- caps[caps > lower]
  # A cap at or above the largest raked weight trims nothing, so it reproduces
  # the plain rake, which has already failed: skip it.
  caps <- caps[caps < max(w0)]

  for (cap in caps) {
    w <- bw
    failed <- FALSE
    for (pass in seq_len(max_iter)) {
      r <- fast_rake(w)
      t <- if (is.null(r)) NULL else legacy_trim(r, lower, cap)
      if (is.null(t)) {
        failed <- TRUE
        break
      }
      w <- t * (n / sum(t))
    }
    if (failed) next
    s <- weight_shape(w)
    ok <- meets(s)
    record(cap, s, ok)
    if (ok) return(list(weights = w, candidates = candidate_table(rows)))
  }

  cli::cli_abort(
    c(paste0("Could not meet the limits{where}."),
      "x" = "No upper cap from {ctl$start} down to {ctl$floor} met {.arg max_deff}/{.arg max_wt_ratio}.",
      "i" = "Relax the limits, lower {.arg max_weight_min}, supply {.arg min_weight}, or collapse sparse target categories."),
    class = "surveyr_error_optimize", call = call
  )
}

#' @keywords internal
#' @noRd
candidate_table <- function(rows) {
  tibble::as_tibble(do.call(rbind.data.frame, rows))
}

#' Kish design effect and max/min ratio of a weight vector
#' @keywords internal
#' @noRd
weight_shape <- function(w) {
  list(deff = length(w) * sum(w^2) / sum(w)^2, ratio = max(w) / min(w))
}

#' Trim once and share the trimmed amount equally among untrimmed cases
#'
#' A port of `survey::trimWeights(strict = FALSE)`, which the legacy optimizer
#' used through `pewmethods::trim_weights()`. Returns `NULL` when nothing can
#' absorb the trimmings or when the result would not be strictly positive.
#'
#' @param w Weights.
#' @param lower Lower cap, or `NA` for none.
#' @param upper Upper cap.
#' @keywords internal
#' @noRd
legacy_trim <- function(w, lower, upper) {
  lo <- if (is.na(lower)) -Inf else lower
  outside <- w < lo | w > upper
  if (!any(outside)) return(w)
  out <- pmax(lo, pmin(w, upper))
  trimmings <- sum(w - out)
  can_take <- !outside
  if (!any(can_take)) return(NULL)
  out[can_take] <- out[can_take] + trimmings / sum(can_take)
  if (any(!is.finite(out)) || any(out <= 0)) return(NULL)
  out
}

#' Build a fast raking function for repeated rakes of one block
#'
#' Precomputes the design data, formula and population totals once, and
#' returns `function(bw)` that rakes base weights `bw` with
#' [survey::calibrate()] (`calfun = "raking"`) and returns weights normalised
#' to sum to the number of cases, or `NULL` if calibration fails. The data
#' must already have passed `diagnose_rakeability()`.
#' @keywords internal
#' @noRd
make_fast_raker <- function(data, targets, maxit, epsilon) {

  n <- nrow(data)
  vars <- names(targets)
  # Single-level variables are satisfied by any weights; leave them out.
  vars <- vars[vapply(vars, function(v) length(targets[[v]]$level) > 1L, logical(1))]
  if (length(vars) == 0) {
    return(function(bw) bw * (n / sum(bw)))
  }

  safe <- paste0(".surveyr_v", seq_along(vars))
  df <- data.frame(row.names = seq_len(n))
  for (i in seq_along(vars)) {
    df[[safe[i]]] <- factor(as.character(data[[vars[i]]]), levels = targets[[vars[i]]]$level)
  }
  fml <- stats::as.formula(paste("~", paste(safe, collapse = " + ")), env = globalenv())
  cols <- colnames(stats::model.matrix(fml, data = df))

  # Population proportions in model-matrix column order: the intercept, then
  # each variable's non-reference levels in level order.
  props <- c(1, unlist(lapply(vars, function(v) targets[[v]]$prop[-1]), use.names = FALSE))
  if (length(props) != length(cols)) {
    cli::cli_abort("Internal error building calibration totals.",
                   class = "surveyr_error_internal")
  }

  function(bw) {
    df[[".surveyr_bw"]] <- bw
    pop <- stats::setNames(props * sum(bw), cols)
    des <- survey::svydesign(ids = ~1, weights = ~.surveyr_bw, data = df)
    cal <- tryCatch(
      suppressWarnings(survey::calibrate(des, formula = fml, population = pop,
                                         calfun = "raking", maxit = maxit,
                                         epsilon = epsilon)),
      error = function(e) NULL
    )
    if (is.null(cal)) return(NULL)
    w <- as.numeric(stats::weights(cal))
    if (any(!is.finite(w)) || any(w <= 0)) return(NULL)
    w * (n / sum(w))
  }
}
