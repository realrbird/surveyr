#' Internal target handling
#'
#' `surveyr` keeps population targets in the plain named-list structure that
#' users already write by hand: a named list whose names are columns in the
#' data, and whose elements describe the population distribution of that
#' column. Nothing here is a new S3 class -- the list the user supplies is the
#' list the package uses. These helpers put that list into a single canonical
#' internal shape so the rest of the package never has to think about which of
#' the several accepted input forms was used.
#'
#' Canonical form is a named list of tibbles, each with exactly two columns:
#'   level (character) and prop (numeric, summing to 1).
#'
#' @name utils-targets
#' @keywords internal
NULL

# Column names accepted as the "value" column of a target table, in priority
# order. The scale of each is inferred and normalised to a proportion.
.target_value_cols <- c("prop", "Freq", "COUNT", "N", "n", "count", "freq")

#' Coerce one target element to canonical form
#'
#' @param x A tibble/data.frame, or a named numeric vector.
#' @param var The name of the variable this target describes.
#' @param call Calling environment for error reporting.
#' @return A tibble with columns `level` (character) and `prop` (numeric).
#' @keywords internal
#' @noRd
as_target_one <- function(x, var, call = rlang::caller_env()) {

  # --- Form 1: a bare named numeric vector, e.g. c(male = 49, female = 51) ---
  if (is.numeric(x) && !is.null(names(x)) && is.null(dim(x))) {
    if (any(names(x) == "" | is.na(names(x)))) {
      cli::cli_abort(
        "Target {.val {var}} is a numeric vector but some elements are unnamed.",
        class = "surveyr_error_targets", call = call
      )
    }
    out <- tibble::tibble(level = names(x), prop = as.numeric(unname(x)))
    return(finalise_target(out, var, call))
  }

  # --- Form 2: a data frame ---
  if (!inherits(x, "data.frame")) {
    cli::cli_abort(
      c("Target {.val {var}} must be a data frame or a named numeric vector.",
        "x" = "Got {.cls {class(x)[1]}}."),
      class = "surveyr_error_targets", call = call
    )
  }

  nms <- names(x)

  # Locate the level column: prefer one named after the variable itself (the
  # existing surveyr convention), otherwise fall back to a column called
  # "level", otherwise the first non-value column.
  level_col <- if (var %in% nms) {
    var
  } else if ("level" %in% nms) {
    "level"
  } else {
    cand <- setdiff(nms, .target_value_cols)
    if (length(cand) == 0) {
      cli::cli_abort(
        c("Target {.val {var}} has no column identifying the levels.",
          "i" = "Expected a column named {.val {var}} or {.val level}."),
        class = "surveyr_error_targets", call = call
      )
    }
    cand[1]
  }

  # Locate the value column.
  value_col <- intersect(.target_value_cols, nms)
  if (length(value_col) == 0) {
    cli::cli_abort(
      c("Target {.val {var}} has no column giving the population distribution.",
        "i" = "Expected one of: {.val {.target_value_cols}}."),
      class = "surveyr_error_targets", call = call
    )
  }
  value_col <- value_col[1]

  out <- tibble::tibble(
    level = as.character(x[[level_col]]),
    prop  = as.numeric(x[[value_col]])
  )

  finalise_target(out, var, call)
}

#' Validate and rescale a canonical target table to proportions
#' @keywords internal
#' @noRd
finalise_target <- function(out, var, call = rlang::caller_env()) {

  if (nrow(out) == 0) {
    cli::cli_abort("Target {.val {var}} has no rows.", call = call)
  }
  if (anyNA(out$prop)) {
    cli::cli_abort(
      "Target {.val {var}} contains missing values in its population column.",
      class = "surveyr_error_targets", call = call
    )
  }
  if (any(out$prop <= 0)) {
    bad <- out$level[out$prop <= 0]
    cli::cli_abort(
      c("Target {.val {var}} has values of zero or less.",
        "x" = "Level{?s}: {.val {bad}}.",
        "i" = "Every target level must have a positive population value."),
      class = "surveyr_error_targets", call = call
    )
  }
  if (anyDuplicated(out$level)) {
    dup <- unique(out$level[duplicated(out$level)])
    cli::cli_abort(
      c("Target {.val {var}} has duplicated levels.",
        "x" = "Duplicated: {.val {dup}}."),
      class = "surveyr_error_targets", call = call
    )
  }

  total <- sum(out$prop)

  # Normalise to proportions. This accepts percentages summing to 100,
  # proportions summing to 1, and raw population counts summing to anything,
  # without the user having to declare which they used.
  out$prop <- out$prop / total
  out
}

#' Coerce a full target list to canonical form
#'
#' @param targets A named list of target specifications.
#' @param call Calling environment for error reporting.
#' @return A named list of canonical target tibbles.
#' @keywords internal
#' @noRd
as_targets <- function(targets, call = rlang::caller_env()) {

  if (!is.list(targets) || inherits(targets, "data.frame")) {
    cli::cli_abort(
      c("{.arg targets} must be a named list.",
        "x" = "Got {.cls {class(targets)[1]}}."),
      class = "surveyr_error_targets", call = call
    )
  }
  if (length(targets) == 0) {
    cli::cli_abort("{.arg targets} is empty.", class = "surveyr_error_targets", call = call)
  }
  nms <- names(targets)
  if (is.null(nms) || any(nms == "" | is.na(nms))) {
    cli::cli_abort(
      c("{.arg targets} must be a named list.",
        "i" = "Each name must match a column in the data."),
      class = "surveyr_error_targets", call = call
    )
  }
  if (anyDuplicated(nms)) {
    dup <- unique(nms[duplicated(nms)])
    cli::cli_abort(
      c("{.arg targets} has duplicated names.",
        "x" = "Duplicated: {.val {dup}}."),
      class = "surveyr_error_targets", call = call
    )
  }

  out <- stats::setNames(vector("list", length(targets)), nms)
  for (v in nms) out[[v]] <- as_target_one(targets[[v]], v, call = call)
  out
}

#' Is this a list of target lists (one per group) rather than a single target list?
#'
#' A single target list has elements that are data frames or named numeric
#' vectors. A grouped target list has elements that are themselves lists of
#' those. This distinction is unambiguous because a target element can never
#' itself be an unnamed bare list.
#'
#' @keywords internal
#' @noRd
is_grouped_targets <- function(targets) {
  if (!is.list(targets) || inherits(targets, "data.frame") || length(targets) == 0) {
    return(FALSE)
  }
  el <- targets[[1]]
  is.list(el) && !inherits(el, "data.frame")
}
