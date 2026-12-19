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
#' Differences from the legacy version: `base_weight` is a required column
#' name; when no cap meets the limits an error is thrown instead of a warning
#' and the strictest cap's weights; and nothing is printed.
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
#' 3. The first cap whose weights meet the limits, judged by the Kish design
#'    effect and weight ratio of the actual final weights as [svy_stats()]
#'    computes them, is returned. This is the loosest cap on the grid that
#'    works, so no more trimming is done than needed. Only the limits that
#'    were supplied are checked: no weight-ratio limit is applied unless
#'    `max_wt_ratio` is given, and no lower cap unless `min_weight` is.
#'
#' `min_weight`, when given, is applied as a lower cap at every step, as the
#' legacy version did when `min_weight` was passed through `...`.
#'
#' @section Raking engines:
#' The first pass at every cap reuses the plain rake from step 1, which is
#' done with [survey::rake()] exactly as in [svy_rake()]. Later passes re-rake
#' the trimmed weights with an accelerated engine, [survey::calibrate()] with
#' `calfun = "raking"` (as the legacy version did through `pewmethods`), which
#' gives the same raking solution as [survey::rake()] but is much faster with
#' many target variables.
#'
#' The accelerated engine is only used where it is reliable. It is not used at
#' all when its model matrix is rank-deficient, which happens whenever target
#' variables overlap, for example an education margin together with an
#' age-by-education margin. Such targets are valid and are all kept, but when
#' the overlapping margins are rounded separately they agree only
#' approximately, and the calibration solver cannot converge on them. A rake
#' from the accelerated engine is also rejected if it errors, does not
#' converge, gives weights that are not positive and finite, or misses any
#' target margin by more than a small tolerance. In every such case that pass
#' is re-raked with the standard engine, [survey::rake()] as [svy_rake()] uses
#' it, from the same weights, and the standard engine is used for the rest of
#' that block (group). The choice of engine changes only speed: results agree
#' to within the solver tolerance.
#'
#' @section Target alignment:
#' When trimming is needed the final weights are trimmed, so they match the
#' targets only approximately; how closely depends on how much trimming the
#' limits required. Check the remaining differences with [svy_comps()]. The
#' trimming shares out the trimmed weight once, so some final weights can end
#' up slightly above the cap: the cap is a search setting, and the limits are
#' always checked on the actual final weights.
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
#' An error is thrown if the inputs are invalid or the plain rake fails (as in
#' [svy_rake()]), or if no candidate meets the limits. A failed search has
#' class `surveyr_error_optimize` and one of two subclasses:
#' * `surveyr_error_optimize_limits`: weights were produced on the cap grid
#'   but none met `max_deff`/`max_wt_ratio`. Relax the limits or widen the
#'   grid (for example a lower `max_weight_min`).
#' * `surveyr_error_optimize_numerical`: raking or trimming failed at every
#'   cap tried, with both raking engines, so the limits could never be
#'   checked.
#'
#' The error's `candidates` field is a table with one row per candidate tried,
#' including failed ones: the cap, the passes completed, the raking engine
#' used and whether the standard-engine fallback was needed, whether raking
#' and trimming succeeded, the minimum and maximum weight, design effect and
#' weight ratio of the result, whether it met the limits, and why it was
#' rejected. Get it with `tryCatch(..., surveyr_error_optimize = function(e)
#' e$candidates)`.
#'
#' @seealso [svy_comps()] to see how far each target is from the weighted
#'   result, [svy_rake_trim()] for exact raking within fixed caps;
#'   `vignette("trimming")` compares the trimming approaches.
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
#' @family weighting functions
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
#' Every cap that is tried is recorded in the candidate table, including caps
#' at which raking or trimming failed, so a failed search can say whether it
#' failed for numerical reasons or because no weights it produced met the
#' limits.
#'
#' @return A list with `weights` (the selected weights) and `candidates` (a
#'   tibble with one row per candidate, described in `candidate_row()`; the
#'   plain rake is the first row, with `upper = Inf`).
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
  add_row <- function(...) rows[[length(rows) + 1L]] <<- candidate_row(...)
  result <- function(w) list(weights = w, candidates = candidate_table(rows))

  # The plain rake, with the standard engine: validates the data and targets,
  # and any error here is an input problem, so it is not caught. If it already
  # meets the limits no trimming is needed.
  w0 <- rake_block(data, targets, bw, maxit = maxit, epsilon = epsilon,
                   grouped = grouped, group_label = group_label, call = call)
  s0 <- weight_shape(w0)
  ok0 <- meets(s0)
  add_row(upper = Inf, passes = 0L, engine = "standard", fallback = FALSE,
          rake_ok = TRUE, trim_ok = NA, w = w0, feasible = ok0,
          reason = if (ok0) NA_character_ else "limits not met")
  if (ok0) return(result(w0))

  lower <- if (is.null(ctl$min_weight)) NA_real_ else ctl$min_weight
  caps <- round(seq(ctl$start, ctl$floor, by = -ctl$step), 10)
  if (!is.na(lower)) caps <- caps[caps > lower]
  # A cap at or above the largest raked weight trims nothing, so it reproduces
  # the plain rake, which has already failed: skip it.
  caps <- caps[caps < max(w0)]

  # Passes after the first re-rake the trimmed weights. They use the
  # accelerated engine while it works, and the standard engine (rake_block(),
  # as svy_rake() uses) once it does not. A failure of the accelerated engine
  # switches it off for the rest of this block, so a known failure is not
  # retried at every pass.
  fast <- if (length(caps) > 0 && max_iter > 1) {
    make_fast_raker(data, targets, maxit = maxit, epsilon = epsilon)
  }
  use_fast <- !is.null(fast) && is.null(fast_raker_problem(fast))
  engine_note <- if (is.null(fast)) NA_character_ else
    fast_raker_note(fast_raker_problem(fast))

  rake_pass <- function(w) {
    if (use_fast) {
      r <- fast(w)
      if (!is.null(r)) return(list(weights = r, engine = "fast", reason = NA_character_))
      use_fast <<- FALSE
      engine_note <<- fast_raker_note(fast_raker_problem(fast))
    }
    r <- tryCatch(
      rake_block(data, targets, w, maxit = maxit, epsilon = epsilon,
                 grouped = grouped, group_label = group_label, call = call),
      error = function(e) e
    )
    if (inherits(r, "error")) {
      msg <- gsub("\\s+", " ", paste(conditionMessage(r), collapse = " "))
      return(list(weights = NULL, engine = "standard",
                  reason = paste("standard raking failed:", trimws(msg))))
    }
    if (!valid_weights(r, n)) {
      return(list(weights = NULL, engine = "standard",
                  reason = "standard raking produced non-finite or non-positive weights"))
    }
    list(weights = r, engine = "standard", reason = NA_character_)
  }

  for (cap in caps) {
    w <- bw
    passes <- 0L
    engines <- character(0)
    rake_ok <- TRUE
    trim_ok <- TRUE
    reason <- NA_character_
    for (pass in seq_len(max_iter)) {
      if (pass == 1L) {
        # The first pass rakes the base weights, which is exactly the plain
        # rake already computed: reuse it.
        r <- w0
      } else {
        rp <- rake_pass(w)
        engines <- c(engines, rp$engine)
        if (is.null(rp$weights)) {
          rake_ok <- FALSE
          reason <- rp$reason
          break
        }
        r <- rp$weights
      }
      t <- legacy_trim(r, lower, cap)
      if (is.null(t)) {
        trim_ok <- FALSE
        reason <- legacy_trim_problem(r, lower, cap)
        break
      }
      w <- t * (n / sum(t))
      passes <- pass
    }
    engine <- if (length(engines) == 0) "standard" else paste(unique(engines), collapse = "+")
    fallback <- "standard" %in% engines

    if (!rake_ok || !trim_ok) {
      add_row(upper = cap, passes = passes, engine = engine, fallback = fallback,
              rake_ok = rake_ok, trim_ok = if (rake_ok) trim_ok else NA,
              w = NULL, feasible = FALSE, reason = reason, engine_note = engine_note)
      next
    }
    if (!valid_weights(w, n)) {
      add_row(upper = cap, passes = passes, engine = engine, fallback = fallback,
              rake_ok = TRUE, trim_ok = FALSE, w = NULL, feasible = FALSE,
              reason = "rake-and-trim produced non-finite or non-positive weights",
              engine_note = engine_note)
      next
    }
    s <- weight_shape(w)
    ok <- meets(s)
    add_row(upper = cap, passes = passes, engine = engine, fallback = fallback,
            rake_ok = TRUE, trim_ok = TRUE, w = w, feasible = ok,
            reason = if (ok) NA_character_ else "limits not met",
            engine_note = engine_note)
    if (ok) return(result(w))
  }

  abort_optimize(candidate_table(rows), ctl, where, n_caps = length(caps), call = call)
}

#' One row of the optimizer's candidate table
#'
#' Columns: `upper` (the cap; `Inf` for the plain rake), `passes` (completed
#' rake-and-trim passes), `engine` (the engine used for the re-rakes after the
#' first pass: `"fast"`, `"standard"` or `"fast+standard"`; the first pass
#' always reuses the plain rake, done with the standard engine), `fallback`
#' (whether any re-rake had to use the standard engine), `rake_ok`, `trim_ok`,
#' `min_wt`, `max_wt`, `deff`, `wt_ratio` (of the final weights, `NA` when none
#' were produced), `feasible` (whether they meet the limits), `reason` (why the
#' candidate was not accepted, `NA` if it was) and `engine_note` (why the
#' accelerated engine was not used, if it was not).
#' @keywords internal
#' @noRd
candidate_row <- function(upper, passes, engine, fallback, rake_ok, trim_ok,
                          w, feasible, reason, engine_note = NA_character_) {
  s <- if (is.null(w)) list(deff = NA_real_, ratio = NA_real_) else weight_shape(w)
  list(upper = upper, passes = as.integer(passes), engine = engine,
       fallback = fallback, rake_ok = rake_ok, trim_ok = as.logical(trim_ok),
       min_wt = if (is.null(w)) NA_real_ else min(w),
       max_wt = if (is.null(w)) NA_real_ else max(w),
       deff = s$deff, wt_ratio = s$ratio, feasible = feasible,
       reason = as.character(reason), engine_note = as.character(engine_note))
}

#' @keywords internal
#' @noRd
candidate_table <- function(rows) {
  tibble::as_tibble(do.call(rbind.data.frame, c(rows, stringsAsFactors = FALSE)))
}

#' Abort a search in which no candidate met the limits
#'
#' Distinguishes a search in which no weights could be produced at all
#' (class `surveyr_error_optimize_numerical`) from one in which weights were
#' produced but none met the limits (class `surveyr_error_optimize_limits`).
#' Both also have class `surveyr_error_optimize`, and the condition carries
#' the candidate table as `candidates`.
#' @keywords internal
#' @noRd
abort_optimize <- function(cand, ctl, where, n_caps, call) {

  tried <- cand[is.finite(cand$upper), , drop = FALSE]
  produced <- tried[tried$rake_ok & tried$trim_ok %in% TRUE, , drop = FALSE]
  failed <- tried[!(tried$rake_ok & tried$trim_ok %in% TRUE), , drop = FALSE]
  grid <- sprintf("from %s down to %s", format(ctl$start), format(ctl$floor))
  limits <- paste(c(if (!is.null(ctl$max_deff)) sprintf("max_deff = %s", format(ctl$max_deff)),
                    if (!is.null(ctl$max_wt_ratio)) sprintf("max_wt_ratio = %s", format(ctl$max_wt_ratio))),
                  collapse = " and ")
  plain <- cand[1, ]
  plain_line <- sprintf("The plain rake has design effect %.3f and weight ratio %.2f.",
                        plain$deff, plain$wt_ratio)
  fail_lines <- if (nrow(failed) > 0) {
    tab <- sort(table(failed$reason), decreasing = TRUE)
    shown <- utils::head(tab, 3L)
    sprintf("%d cap%s: %s", as.integer(shown), ifelse(shown == 1L, "", "s"), names(shown))
  }
  hint <- "The `candidates` field of this error lists every cap tried."

  if (n_caps == 0L) {
    cli::cli_abort(
      c(paste0("Could not meet the limits{where}."),
        "x" = "The plain rake does not meet {limits}, and no upper cap on the grid {grid} is below its largest weight ({format(round(max(plain$max_wt), 3))}), so there was nothing to trim.",
        "i" = plain_line,
        "i" = "Relax the limits, or lower {.arg max_weight_start} and {.arg max_weight_min}."),
      class = c("surveyr_error_optimize_limits", "surveyr_error_optimize"),
      candidates = cand, call = call
    )
  }

  if (nrow(produced) == 0L) {
    cli::cli_abort(
      c(paste0("No candidate weights could be produced{where}."),
        "x" = "Raking or trimming failed at all {nrow(failed)} upper cap{?s} tried ({grid}); {limits} was never evaluated.",
        stats::setNames(fail_lines, rep("*", length(fail_lines))),
        "i" = plain_line,
        "i" = hint),
      class = c("surveyr_error_optimize_numerical", "surveyr_error_optimize"),
      candidates = cand, call = call
    )
  }

  best <- produced[which.min(produced$deff), ]
  cli::cli_abort(
    c(paste0("Could not meet the limits{where}."),
      "x" = "None of the {nrow(produced)} candidate{?s} produced on the upper-cap grid {grid} met {limits}.",
      "i" = sprintf("Lowest design effect reached: %.3f (weight ratio %.2f) at cap %s.",
                    best$deff, best$wt_ratio, format(best$upper)),
      if (nrow(failed) > 0) c("!" = "{nrow(failed)} other cap{?s} failed numerically:",
                              stats::setNames(fail_lines, rep("*", length(fail_lines)))),
      "i" = "Relax the limits, lower {.arg max_weight_min}, supply {.arg min_weight}, or collapse sparse target categories.",
      "i" = hint),
    class = c("surveyr_error_optimize_limits", "surveyr_error_optimize"),
    candidates = cand, call = call
  )
}

#' Kish design effect and max/min ratio of a weight vector
#'
#' The same Kish design effect as [svy_stats()]: `n * sum(w^2) / sum(w)^2`.
#' @keywords internal
#' @noRd
weight_shape <- function(w) {
  list(deff = length(w) * sum(w^2) / sum(w)^2, ratio = max(w) / min(w))
}

#' TRUE if `w` is a vector of `n` positive, finite weights
#' @keywords internal
#' @noRd
valid_weights <- function(w, n) {
  is.numeric(w) && length(w) == n && all(is.finite(w)) && all(w > 0)
}

#' Trim once and share the trimmed amount equally among untrimmed cases
#'
#' A port of `survey::trimWeights(strict = FALSE)`, which the legacy optimizer
#' used through `pewmethods::trim_weights()`. Returns `NULL` when nothing can
#' absorb the trimmings or when the result would not be strictly positive.
#'
#' Because the trimmings are shared out once, without re-trimming, cases that
#' were under the cap can end up above it: the cap is not a hard maximum.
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

#' Why legacy_trim() returned NULL for these weights and caps
#' @keywords internal
#' @noRd
legacy_trim_problem <- function(w, lower, upper) {
  lo <- if (is.na(lower)) -Inf else lower
  if (all(w < lo | w > upper)) {
    "trimming failed: every weight is outside the caps, so none can absorb the trimmed weight"
  } else {
    "trimming failed: sharing out the trimmed weight would make some weights non-positive"
  }
}

#' Build a fast raking function for repeated rakes of one block
#'
#' Precomputes the design data, formula and population totals once, and
#' returns `function(bw)` that rakes base weights `bw` with
#' [survey::calibrate()] (`calfun = "raking"`) and returns weights normalised
#' to sum to the number of cases, or `NULL` if that fails. The data must
#' already have passed `diagnose_rakeability()`.
#'
#' The result is `NULL` (and the standard engine should be used instead) when:
#' * the calibration model matrix is rank-deficient, as it is whenever target
#'   variables overlap, e.g. an education margin together with an
#'   age-by-education margin. Such targets are valid, and `survey::rake()`
#'   handles them, but the calibration solver must then hit redundant totals
#'   exactly, and target margins that are rounded separately are very slightly
#'   inconsistent, so it fails to converge. The function never calibrates;
#' * [survey::calibrate()] errors or does not converge;
#' * the weights are not all positive and finite;
#' * the weighted distribution of any target variable is further than a small
#'   tolerance from its target.
#'
#' `fast_raker_problem()` gives the reason for the most recent `NULL`.
#' @keywords internal
#' @noRd
make_fast_raker <- function(data, targets, maxit, epsilon) {

  n <- nrow(data)
  problem <- NULL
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
  mm <- stats::model.matrix(fml, data = df)
  cols <- colnames(mm)

  # Population proportions in model-matrix column order: the intercept, then
  # each variable's non-reference levels in level order.
  props <- c(1, unlist(lapply(vars, function(v) targets[[v]]$prop[-1]), use.names = FALSE))
  if (length(props) != length(cols)) {
    cli::cli_abort("Internal error building calibration totals.",
                   class = "surveyr_error_internal")
  }

  rank <- qr(mm)$rank
  if (rank < length(cols)) {
    problem <- sprintf(paste(
      "the calibration model matrix is rank-deficient (rank %d of %d columns)",
      "because target variables overlap"), rank, length(cols))
    return(function(bw) NULL)
  }

  # For checking every target margin after calibration.
  codes <- lapply(safe, function(s) as.integer(df[[s]]))
  nlev <- vapply(vars, function(v) length(targets[[v]]$level), integer(1))
  tprops <- lapply(vars, function(v) targets[[v]]$prop)
  tol <- if (epsilon < 1) max(1e-6, 10 * epsilon) else max(1e-6, 10 * epsilon / n)

  fail <- function(msg) {
    problem <<- msg
    NULL
  }

  function(bw) {
    df[[".surveyr_bw"]] <- bw
    pop <- stats::setNames(props * sum(bw), cols)
    des <- survey::svydesign(ids = ~1, weights = ~.surveyr_bw, data = df)
    converged <- TRUE
    cal <- withCallingHandlers(
      tryCatch(
        survey::calibrate(des, formula = fml, population = pop,
                          calfun = "raking", maxit = maxit, epsilon = epsilon),
        error = function(e) e
      ),
      warning = function(w) {
        if (grepl("converge", conditionMessage(w), ignore.case = TRUE)) converged <<- FALSE
        invokeRestart("muffleWarning")
      }
    )
    if (!converged) {
      return(fail(sprintf("calibration did not converge in %d iterations", maxit)))
    }
    if (inherits(cal, "error")) {
      return(fail(paste("calibration failed:", conditionMessage(cal))))
    }
    w <- as.numeric(stats::weights(cal))
    if (!valid_weights(w, n)) {
      return(fail("calibration produced non-finite or non-positive weights"))
    }
    w <- w * (n / sum(w))
    gap <- max(vapply(seq_along(vars), function(i) {
      got <- tabulate_weights(codes[[i]], w, nlev[[i]]) / n
      max(abs(got - tprops[[i]]))
    }, numeric(1)))
    if (!is.finite(gap) || gap > tol) {
      return(fail(sprintf("calibrated weights missed a target by %.3g (tolerance %.3g)", gap, tol)))
    }
    problem <<- NULL
    w
  }
}

#' The reason a fast raker last returned NULL, or NULL if it did not
#' @keywords internal
#' @noRd
fast_raker_problem <- function(f) {
  environment(f)$problem
}

#' @keywords internal
#' @noRd
fast_raker_note <- function(problem) {
  if (is.null(problem)) NA_character_ else paste("accelerated engine not used:", problem)
}

#' Sum weights by integer category code
#' @keywords internal
#' @noRd
tabulate_weights <- function(code, w, nlev) {
  out <- numeric(nlev)
  s <- rowsum(w, code, reorder = TRUE)
  out[as.integer(rownames(s))] <- s[, 1]
  out
}
