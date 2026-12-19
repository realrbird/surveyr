#' Check that data can be raked to a set of targets
#'
#' Runs the structural checks that [svy_rake()] would run, and reports what it
#' finds instead of raking. Use it before weighting to catch mismatched levels,
#' missing values and thin cells while they are still cheap to fix.
#'
#' @param data A data frame or tibble.
#' @param targets A target list, in any of the forms [svy_rake()] accepts. When
#'   `.by` is supplied, one target list per group.
#' @param base_weight The name of the base weight column that will be passed to
#'   [svy_rake()]. Required, with no default, so the check mirrors the rake.
#' @param .by Optional grouping columns, using tidyselect, matching what will be
#'   passed to [svy_rake()].
#' @param min_cell Cell count below which a level is reported as thin.
#'
#' @return A tibble with one row per problem found, with columns `group`,
#'   `severity` (`"error"` or `"warning"`) and `message`. A zero-row tibble
#'   means the data is ready to rake. The result carries an `ok` attribute
#'   holding `TRUE` when no errors were found, so it can be used in a
#'   conditional.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#'
#' survey_df$BASE_WT <- 1
#' svy_check(survey_df, target_list, base_weight = "BASE_WT")
#'
#' # A mismatch is reported rather than thrown
#' bad <- survey_df
#' levels(bad$region)[1] <- "NE"
#' svy_check(bad, target_list, base_weight = "BASE_WT")
#'
#' @family data and target preparation
#' @export
svy_check <- function(data,
                      targets,
                      base_weight,
                      .by = NULL,
                      min_cell = 10L) {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")
  if (missing(base_weight) || is.null(base_weight)) {
    check_base_weight(data, NULL)
  }

  problems <- list()
  add <- function(group, severity, message) {
    problems[[length(problems) + 1L]] <<-
      tibble::tibble(group = group, severity = severity, message = message)
  }

  # --- base weight -------------------------------------------------------
  res <- tryCatch({
    check_base_weight(data, base_weight); NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(res)) add(NA_character_, "error", res)

  by_cols <- eval_by(data, rlang::enquo(.by))

  # --- ungrouped ---------------------------------------------------------
  if (length(by_cols) == 0) {
    tg <- tryCatch(as_targets(targets), error = function(e) e)
    if (inherits(tg, "error")) {
      add(NA_character_, "error", conditionMessage(tg))
      return(finalise_check(problems))
    }
    d <- diagnose_rakeability(data, tg, min_cell = min_cell)
    for (m in d$errors)   add(NA_character_, "error", m)
    for (m in d$warnings) add(NA_character_, "warning", m)
    return(finalise_check(problems))
  }

  # --- grouped -----------------------------------------------------------
  keys <- tryCatch(by_keys(data, by_cols), error = function(e) e)
  if (inherits(keys, "error")) {
    add(NA_character_, "error", conditionMessage(keys))
    return(finalise_check(problems))
  }

  gt <- tryCatch({
    check_grouped_targets(targets, keys, by_cols); targets
  }, error = function(e) e)
  if (inherits(gt, "error")) {
    add(NA_character_, "error", conditionMessage(gt))
    return(finalise_check(problems))
  }

  idx <- by_split(keys)
  for (g in names(idx)) {
    tg <- tryCatch(as_targets(targets[[g]]), error = function(e) e)
    if (inherits(tg, "error")) {
      add(g, "error", conditionMessage(tg))
      next
    }
    d <- diagnose_rakeability(data[idx[[g]], , drop = FALSE], tg,
                              min_cell = min_cell, grouped = TRUE)
    for (m in d$errors)   add(g, "error", m)
    for (m in d$warnings) add(g, "warning", m)
  }

  finalise_check(problems)
}

#' @keywords internal
#' @noRd
finalise_check <- function(problems) {
  out <- if (length(problems) == 0) {
    tibble::tibble(group = character(0), severity = character(0), message = character(0))
  } else {
    do.call(rbind, problems)
  }
  structure(
    out,
    ok = !any(out$severity == "error"),
    class = c("surveyr_check", class(out))
  )
}

#' @export
print.surveyr_check <- function(x, ...) {
  n_err  <- sum(x$severity == "error")
  n_warn <- sum(x$severity == "warning")

  if (nrow(x) == 0) {
    cli::cli_alert_success("Ready to rake: no problems found.")
    return(invisible(x))
  }

  if (n_err > 0) {
    cli::cli_alert_danger("{n_err} error{?s} must be fixed before raking.")
  } else {
    cli::cli_alert_success("No errors: the data can be raked.")
  }
  if (n_warn > 0) cli::cli_alert_warning("{n_warn} warning{?s}.")

  for (sev in c("error", "warning")) {
    rows <- x[x$severity == sev, , drop = FALSE]
    if (nrow(rows) == 0) next
    cli::cli_h3(if (sev == "error") "Errors" else "Warnings")
    for (i in seq_len(nrow(rows))) {
      label <- if (!is.na(rows$group[i])) paste0("[", rows$group[i], "] ") else ""
      cli::cli_li(paste0(label, rows$message[i]))
    }
  }
  invisible(x)
}
