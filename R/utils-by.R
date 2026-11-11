#' Internal grouping helpers
#'
#' Group handling in surveyr follows one rule: split the row indices, do the
#' work on each piece, then write the results back into a vector of the
#' original length at the original positions. Nothing is ever reordered, so a
#' weight vector returned by a grouped call lines up with the input data
#' exactly as an ungrouped one does.
#'
#' @name utils-by
#' @keywords internal
NULL

#' Separator used to build a single group key from several `.by` columns
#' @keywords internal
#' @noRd
.by_sep <- "|"

#' Resolve `.by` to column names via tidyselect
#'
#' @param data A data frame.
#' @param by A tidyselect expression, character vector, or NULL, quoted by the
#'   caller with `rlang::enquo()`.
#' @return Character vector of column names, possibly length 0.
#' @keywords internal
#' @noRd
eval_by <- function(data, by, call = rlang::caller_env()) {
  if (rlang::quo_is_null(by) || rlang::quo_is_missing(by)) {
    return(character(0))
  }
  cols <- tryCatch(
    names(tidyselect::eval_select(by, data)),
    error = function(e) {
      cli::cli_abort(
        c("Could not resolve {.arg .by}.", "x" = conditionMessage(e)),
        class = "surveyr_error_by", call = call
      )
    }
  )
  if (length(cols) == 0) {
    cli::cli_abort(
      "{.arg .by} selected no columns.",
      class = "surveyr_error_by", call = call
    )
  }
  cols
}

#' Build the group key for each row
#'
#' With a single `.by` column the key is just that column's value as a string,
#' which is what makes `targets` naturally keyed by the group level. With
#' several columns the key is the values pasted together with [.by_sep].
#'
#' @return A character vector of length `nrow(data)`.
#' @keywords internal
#' @noRd
by_keys <- function(data, by_cols, call = rlang::caller_env()) {

  for (cl in by_cols) {
    if (anyNA(data[[cl]])) {
      n_na <- sum(is.na(data[[cl]]))
      cli::cli_abort(
        c("Grouping column {.val {cl}} contains missing values.",
          "x" = "Found {n_na} {.val NA} value{?s}.",
          "i" = "Every row must belong to a group before weighting by group."),
        class = "surveyr_error_missing", call = call
      )
    }
  }

  parts <- lapply(by_cols, function(cl) as.character(data[[cl]]))
  if (length(parts) == 1L) return(parts[[1]])

  # With several columns the key is the values joined by "|". A value that
  # already contains "|" could make two different groups share a key.
  sep <- .by_sep
  for (i in seq_along(by_cols)) {
    if (any(grepl(sep, parts[[i]], fixed = TRUE))) {
      cli::cli_abort(
        c("Grouping column {.val {by_cols[i]}} has values containing {.val {sep}}.",
          "i" = "With several {.arg .by} columns, group names are built by joining values with {.val {sep}}, so values may not contain it."),
        class = "surveyr_error_by", call = call
      )
    }
  }
  do.call(paste, c(parts, sep = .by_sep))
}

#' Split row indices by group key, preserving first-appearance order of groups
#'
#' @return A named list of integer vectors.
#' @keywords internal
#' @noRd
by_split <- function(keys) {
  split(seq_along(keys), factor(keys, levels = unique(keys)))
}

#' Match a grouped target list against the group keys present in the data
#'
#' When `.by` is used, targets must be supplied for every
#' group. There is no recycling of a single target list across groups -- if the
#' groups share targets the caller repeats them explicitly, so that the call
#' site always shows what each group was raked to.
#'
#' @keywords internal
#' @noRd
check_grouped_targets <- function(targets, keys, by_cols, call = rlang::caller_env()) {

  present <- unique(keys)

  if (!is_grouped_targets(targets)) {
    cli::cli_abort(
      c("{.arg targets} must supply one target list per group when {.arg .by} is used.",
        "i" = "Expected a named list with one element per group, each holding that group's targets.",
        "i" = "Groups found in the data: {.val {present}}.",
        "i" = "For example: {.code list(`{present[1]}` = list(age_group = ..., sex_group = ...))}"),
      class = "surveyr_error_targets", call = call
    )
  }

  tnms <- names(targets)
  if (is.null(tnms) || any(tnms == "" | is.na(tnms))) {
    cli::cli_abort(
      c("{.arg targets} must be a named list when {.arg .by} is used.",
        "i" = "Names must match the group values in {.val {by_cols}}."),
      class = "surveyr_error_targets", call = call
    )
  }

  missing_t <- setdiff(present, tnms)
  if (length(missing_t) > 0) {
    cli::cli_abort(
      c("{.arg targets} is missing an entry for {length(missing_t)} group{?s}.",
        "x" = "No targets for: {.val {missing_t}}.",
        "i" = "Every group in the data must have its own targets."),
      class = "surveyr_error_targets", call = call
    )
  }

  extra_t <- setdiff(tnms, present)
  if (length(extra_t) > 0) {
    cli::cli_warn(
      c("{.arg targets} has entries for {length(extra_t)} group{?s} not present in the data.",
        "i" = "Ignoring targets for: {.val {extra_t}}."),
      class = "surveyr_warning_targets"
    )
  }

  invisible(targets)
}
