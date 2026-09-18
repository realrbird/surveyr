#' The raking engine
#'
#' A thin, single-purpose wrapper over [survey::calibrate()] with
#' `calfun = "raking"`. This replaces the previous dependency on
#' `pewmethods::rake_survey()`, which wrapped the same call.
#'
#' Everything here operates on one ungrouped block of data. Group handling
#' lives in [svy_rake()], which calls this once per group.
#'
#' @name engine-rake
#' @keywords internal
NULL

#' Validate that data can actually be raked to a set of targets
#'
#' Returns a character vector of problems. Empty means the data is rakeable.
#' This is shared by the engine (which aborts on any problem) and by
#' [svy_check()] (which reports them).
#'
#' @param data A data frame.
#' @param targets A canonical target list, from `as_targets()`.
#' @param min_cell Cell count below which a level is flagged as thin.
#' @return A list with `errors` and `warnings`, both character vectors.
#' @keywords internal
#' @noRd
diagnose_rakeability <- function(data, targets, min_cell = 10L) {

  errors <- character(0)
  warnings <- character(0)

  for (v in names(targets)) {

    if (!v %in% names(data)) {
      errors <- c(errors, sprintf(
        "Target variable '%s' is not a column in the data.", v))
      next
    }

    col <- data[[v]]

    if (anyNA(col)) {
      errors <- c(errors, sprintf(
        "Variable '%s' contains %d missing value(s). Raking requires complete data on target variables.",
        v, sum(is.na(col))))
    }

    data_levels <- if (is.factor(col)) levels(col) else sort(unique(as.character(col)))
    data_levels <- data_levels[!is.na(data_levels)]
    tgt_levels <- targets[[v]]$level

    # Levels the targets describe but the data never shows. Raking cannot
    # move mass into an empty cell, so this is fatal.
    absent <- setdiff(tgt_levels, unique(as.character(col[!is.na(col)])))
    if (length(absent) > 0) {
      positive <- targets[[v]]$prop[match(absent, tgt_levels)] > 0
      if (any(positive)) {
        errors <- c(errors, sprintf(
          "Variable '%s': target level(s) %s have a positive target but no cases in the data.",
          v, paste0("'", absent[positive], "'", collapse = ", ")))
      }
    }

    # Levels present in the data that the targets say nothing about.
    unspecified <- setdiff(data_levels, tgt_levels)
    if (length(unspecified) > 0) {
      errors <- c(errors, sprintf(
        "Variable '%s': level(s) %s appear in the data but have no target.",
        v, paste0("'", unspecified, "'", collapse = ", ")))
    }

    # Thin cells: raking will run but the weights will be unstable.
    counts <- table(as.character(col))
    thin <- names(counts)[counts < min_cell & names(counts) %in% tgt_levels]
    if (length(thin) > 0) {
      warnings <- c(warnings, sprintf(
        "Variable '%s': level(s) %s have fewer than %d cases. Weights may be unstable.",
        v, paste0("'", thin, "' (n=", counts[thin], ")", collapse = ", "), min_cell))
    }
  }

  list(errors = errors, warnings = warnings)
}

#' Build the population totals vector survey::calibrate() expects
#'
#' `calibrate()` wants a named numeric vector matching the columns of
#' `model.matrix(formula, data)`: an intercept holding the population total,
#' then one entry per non-reference level of each factor. We construct those
#' names ourselves and then verify them against `model.matrix()` so that a
#' naming mismatch fails loudly here rather than producing silently wrong
#' weights.
#'
#' @keywords internal
#' @noRd
build_population <- function(data, targets, total, formula, call = rlang::caller_env()) {

  pop <- c("(Intercept)" = total)

  for (v in names(targets)) {
    lv <- levels(data[[v]])
    tg <- targets[[v]]
    props <- tg$prop[match(lv, tg$level)]

    if (anyNA(props)) {
      cli::cli_abort(
        c("Could not match all levels of {.val {v}} to its targets.",
          "x" = "Unmatched level{?s}: {.val {lv[is.na(props)]}}."),
        class = "surveyr_error_targets", call = call
      )
    }

    # Drop the reference (first) level: it is absorbed by the intercept.
    if (length(lv) > 1L) {
      pop <- c(pop, stats::setNames(props[-1] * total, paste0(v, lv[-1])))
    }
  }

  expected <- colnames(stats::model.matrix(formula, data = data))
  if (!setequal(expected, names(pop))) {
    cli::cli_abort(
      c("Internal error constructing population totals for calibration.",
        "x" = "Expected term{?s}: {.val {setdiff(expected, names(pop))}}.",
        "x" = "Unexpected term{?s}: {.val {setdiff(names(pop), expected)}}.",
        "i" = "Please report this at {.url https://github.com/realrbird/surveyr/issues}."),
      class = "surveyr_error_internal", call = call
    )
  }

  pop[expected]
}

#' Rake one ungrouped block of data
#'
#' @param data A data frame.
#' @param targets A canonical target list.
#' @param base_weight Name of the base weight column in `data`.
#' @param maxit,epsilon Solver controls passed to [survey::calibrate()].
#' @param group_label Optional label used to make errors name the failing group.
#' @return A numeric vector of weights, normalised to sum to `nrow(data)`.
#' @keywords internal
#' @noRd
rake_block <- function(data, targets, base_weight,
                       maxit = 100L, epsilon = 1e-10,
                       group_label = NULL,
                       call = rlang::caller_env()) {

  where <- if (is.null(group_label)) "" else sprintf(" in group '%s'", group_label)

  # Fail before handing anything to survey, so the message names the actual
  # problem rather than a singular-matrix error from deep inside calibrate().
  diag <- diagnose_rakeability(data, targets)
  if (length(diag$errors) > 0) {
    cli::cli_abort(
      c(paste0("Cannot rake{where}."),
        stats::setNames(diag$errors, rep("x", length(diag$errors)))),
      class = "surveyr_error_rake", call = call
    )
  }

  # Drop unused factor levels so model.matrix and the population vector agree.
  for (v in names(targets)) {
    col <- data[[v]]
    if (!is.factor(col)) col <- factor(col)
    data[[v]] <- factor(as.character(col), levels = targets[[v]]$level)
  }

  n  <- nrow(data)
  bw <- data[[base_weight]]
  total <- sum(bw)

  df <- as.data.frame(data)
  df[[".surveyr_bw"]] <- bw

  fml <- stats::as.formula(paste("~", paste(names(targets), collapse = " + ")))
  pop <- build_population(df, targets, total = total, formula = fml, call = call)

  des <- survey::svydesign(ids = ~1, weights = ~.surveyr_bw, data = df)

  cal <- withCallingHandlers(
    tryCatch(
      survey::calibrate(
        des, formula = fml, population = pop,
        calfun = "raking", maxit = maxit, epsilon = epsilon
      ),
      error = function(e) {
        cli::cli_abort(
          c(paste0("Raking failed to converge{where}."),
            "x" = conditionMessage(e),
            "i" = "Collapsing sparse target categories or raising {.arg maxit} often resolves this."),
          class = "surveyr_error_converge", call = call
        )
      }
    ),
    warning = function(w) {
      # survey warns on non-convergence rather than erroring; promote it so
      # the caller cannot miss it, but keep going.
      if (grepl("did not converge|failed to converge", conditionMessage(w), ignore.case = TRUE)) {
        cli::cli_warn(
          c(paste0("Calibration did not fully converge{where}."),
            "i" = "Weights are returned but may not hit every target. Try raising {.arg maxit}."),
          class = "surveyr_warning_converge"
        )
        invokeRestart("muffleWarning")
      }
    }
  )

  w <- as.numeric(stats::weights(cal))

  # Normalise so the weights sum to the number of cases. With .by this happens
  # within each group, so group weights sum to that group's n and the whole
  # vector sums to nrow(data). Use svy_project() to move to population scale.
  w * (n / sum(w))
}
