#' The raking engine
#'
#' A thin, single-purpose wrapper over [survey::rake()], which performs
#' iterative proportional fitting (raking) by post-stratifying to each margin
#' in turn until the weights stop changing.
#'
#' Everything here operates on one ungrouped block of data. Group handling
#' lives in [svy_rake()] and friends, which call this once per group through
#' `rake_by()`.
#'
#' @name engine-rake
#' @keywords internal
NULL

#' Validate that data can actually be raked to a set of targets
#'
#' Returns the problems found. Empty `errors` means the data is rakeable. This
#' is shared by the engine (which aborts on any error) and by [svy_check()]
#' (which reports them).
#'
#' The rules:
#' * every target variable is a column in the data, and is a factor;
#' * it has no missing values;
#' * every level of the factor has at least one case;
#' * every level of the factor has a target, and every target level is a level
#'   of the factor;
#' * levels with fewer than `min_cell` cases are a warning, not an error.
#'
#' Target values of zero never reach this point: `as_targets()` rejects them.
#'
#' @param data A data frame.
#' @param targets A canonical target list, from `as_targets()`.
#' @param min_cell Cell count below which a level is flagged as thin.
#' @param grouped Logical. When `TRUE`, `data` is one group of a grouped rake.
#'   A factor level that has no cases in this group *and* no target in this
#'   group's targets is then ignored, because it belongs to other groups (for
#'   example, counties of other states). A level with a target but no cases is
#'   still an error.
#' @return A list with `errors` and `warnings`, both character vectors.
#' @keywords internal
#' @noRd
diagnose_rakeability <- function(data, targets, min_cell = 10L, grouped = FALSE) {

  errors <- character(0)
  warnings <- character(0)

  for (v in names(targets)) {

    if (!v %in% names(data)) {
      errors <- c(errors, sprintf(
        "Target variable '%s' is not a column in the data.", v))
      next
    }

    col <- data[[v]]

    type_err <- factor_type_problem(col, v)
    if (!is.null(type_err)) {
      errors <- c(errors, type_err)
      next
    }

    if (anyNA(col)) {
      errors <- c(errors, sprintf(
        "Variable '%s' contains %d missing value(s). Raking requires complete data on target variables.",
        v, sum(is.na(col))))
    }

    tgt_levels <- targets[[v]]$level
    counts <- table(factor(col, levels = levels(col)))
    data_levels <- names(counts)

    # In a grouped rake, levels that are absent from this group and not
    # targeted for this group belong to other groups: leave them alone.
    if (grouped) {
      foreign <- data_levels[counts == 0 & !data_levels %in% tgt_levels]
      data_levels <- setdiff(data_levels, foreign)
      counts <- counts[data_levels]
    }

    # Levels with no cases. Raking cannot move weight into an empty cell.
    empty <- data_levels[counts == 0]
    if (length(empty) > 0) {
      errors <- c(errors, sprintf(
        "Variable '%s': level(s) %s have 0 cases in the data.",
        v, quote_vals(empty)))
    }

    # Levels the data has that the targets say nothing about.
    untargeted <- setdiff(data_levels, tgt_levels)
    if (length(untargeted) > 0) {
      errors <- c(errors, sprintf(
        "Variable '%s': level(s) %s have no target.",
        v, quote_vals(untargeted)))
    }

    # Target levels that are not levels of the factor at all.
    unknown <- setdiff(tgt_levels, data_levels)
    if (length(unknown) > 0) {
      errors <- c(errors, sprintf(
        "Variable '%s': target level(s) %s are not levels of the factor in the data.",
        v, quote_vals(unknown)))
    }

    # Thin cells: raking will run but the weights will be unstable.
    thin <- data_levels[counts > 0 & counts < min_cell]
    if (length(thin) > 0) {
      warnings <- c(warnings, sprintf(
        "Variable '%s': level(s) %s have fewer than %d cases. Weights may be unstable.",
        v, paste0("'", thin, "' (n=", counts[thin], ")", collapse = ", "), min_cell))
    }
  }

  list(errors = errors, warnings = warnings)
}

#' Describe why a column is not an acceptable factor, or NULL if it is
#' @keywords internal
#' @noRd
factor_type_problem <- function(col, v) {
  if (inherits(col, "haven_labelled")) {
    return(sprintf(
      "Variable '%s' is a labelled vector, not a factor. Convert it first, e.g. with haven::as_factor().", v))
  }
  if (!is.factor(col)) {
    return(sprintf(
      "Variable '%s' must be a factor, not %s. Convert it first, e.g. with factor().",
      v, class(col)[1]))
  }
  NULL
}

#' @keywords internal
#' @noRd
quote_vals <- function(x) paste0("'", x, "'", collapse = ", ")

#' Rake one ungrouped block of data
#'
#' @param data A data frame.
#' @param targets A canonical target list.
#' @param bw Numeric vector of base weights, one per row of `data`.
#' @param maxit,epsilon Solver controls passed to [survey::rake()]. An
#'   `epsilon` below 1 is a proportion of the total weight.
#' @param grouped Passed to `diagnose_rakeability()`.
#' @param group_label Optional label used to make errors name the failing group.
#' @return A numeric vector of weights, normalised to sum to `nrow(data)`.
#' @keywords internal
#' @noRd
rake_block <- function(data, targets, bw,
                       maxit, epsilon,
                       grouped = FALSE,
                       group_label = NULL,
                       call = rlang::caller_env()) {

  where <- if (is.null(group_label)) "" else sprintf(" in group '%s'", group_label)

  # Fail before handing anything to survey, so the message names the actual
  # problem rather than an error from deep inside postStratify().
  diag <- diagnose_rakeability(data, targets, grouped = grouped)
  if (length(diag$errors) > 0) {
    cli::cli_abort(
      c(paste0("Cannot rake{where}."),
        stats::setNames(diag$errors, rep("x", length(diag$errors)))),
      class = "surveyr_error_rake", call = call
    )
  }

  n <- nrow(data)
  total <- sum(bw)
  vars <- names(targets)

  # Only the target variables go to survey, re-levelled to exactly the target
  # levels (in grouped mode this drops other groups' empty levels). They are
  # renamed to safe internal names because survey::rake() rebuilds formulas
  # from variable names and cannot handle non-syntactic ones.
  safe <- paste0(".surveyr_v", seq_along(vars))
  df <- data.frame(row.names = seq_len(n))
  for (i in seq_along(vars)) {
    v <- vars[i]
    df[[safe[i]]] <- factor(as.character(data[[v]]), levels = targets[[v]]$level)
  }
  df[[".surveyr_bw"]] <- bw

  sample_margins <- lapply(safe, function(s) {
    stats::as.formula(paste0("~", s), env = globalenv())
  })
  population_margins <- lapply(seq_along(vars), function(i) {
    tg <- targets[[vars[i]]]
    pm <- data.frame(factor(tg$level, levels = tg$level), tg$prop * total)
    names(pm) <- c(safe[i], "Freq")
    pm
  })

  des <- survey::svydesign(ids = ~1, weights = ~.surveyr_bw, data = df)

  converged <- TRUE
  raked <- withCallingHandlers(
    tryCatch(
      survey::rake(
        des,
        sample.margins = sample_margins,
        population.margins = population_margins,
        control = list(maxit = maxit, epsilon = epsilon, verbose = FALSE)
      ),
      error = function(e) {
        cli::cli_abort(
          c(paste0("Raking failed{where}."), "x" = conditionMessage(e)),
          class = "surveyr_error_rake", call = call
        )
      }
    ),
    warning = function(w) {
      if (grepl("did not converge", conditionMessage(w), fixed = TRUE)) {
        converged <<- FALSE
        invokeRestart("muffleWarning")
      }
    }
  )

  if (!converged) {
    cli::cli_abort(
      c(paste0("Raking did not converge{where} after {maxit} iteration{?s}."),
        "i" = "Raise {.arg maxit}, or collapse sparse target categories."),
      class = "surveyr_error_converge", call = call
    )
  }

  w <- as.numeric(stats::weights(raked))

  # Normalise so the weights sum to the number of cases. With .by this happens
  # within each group, so group weights sum to that group's n and the whole
  # vector sums to nrow(data). Use svy_project() to move to population scale.
  w * (n / sum(w))
}

#' Run a block-level weighting function over the groups of a dataset
#'
#' Shared by [svy_rake()], [svy_rake_trim()] and [svy_rake_optimize()]. Handles
#' both the ungrouped case and the `.by` case, checks the shape of `targets`
#' against the grouping, and writes each group's weights back to its original
#' rows.
#'
#' @param data A data frame.
#' @param targets A target list, or one per group.
#' @param by_cols Character vector of grouping columns, possibly empty.
#' @param fun A function `(data, targets, bw, grouped, group_label)` returning
#'   a weight vector for that block.
#' @param bw The full base weight vector.
#' @keywords internal
#' @noRd
rake_by <- function(data, targets, by_cols, bw, fun, call = rlang::caller_env()) {

  if (length(by_cols) == 0) {
    if (is_grouped_targets(targets)) {
      cli::cli_abort(
        c("{.arg targets} looks like one target list per group, but {.arg .by} was not supplied.",
          "i" = "Pass {.arg .by} to rake by group, or supply a single target list."),
        class = "surveyr_error_targets", call = call
      )
    }
    return(fun(data, as_targets(targets, call = call), bw,
               grouped = FALSE, group_label = NULL))
  }

  keys <- by_keys(data, by_cols, call = call)
  check_grouped_targets(targets, keys, by_cols, call = call)
  idx <- by_split(keys)

  out <- rep(NA_real_, nrow(data))
  for (g in names(idx)) {
    rows <- idx[[g]]
    out[rows] <- fun(
      data[rows, , drop = FALSE],
      as_targets(targets[[g]], call = call),
      bw[rows],
      grouped = TRUE,
      group_label = g
    )
  }
  out
}
