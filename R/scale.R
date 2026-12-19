#' Normalize weights to the sample size
#'
#' Rescales weights so they sum to the number of cases. With `.by`, each
#' group's weights sum to that group's own case count, so the whole vector
#' still sums to `length(weights)`.
#'
#' [svy_rake()] already returns normalized weights, so this is mainly for
#' returning to sample scale after projection or after an adjustment that
#' changed the total.
#'
#' @param weights A numeric vector of weights.
#' @param .by Optional vector of group labels, the same length as `weights`.
#'
#' @return A numeric vector the same length and order as `weights`.
#'
#' @seealso [svy_project()] to move to population scale instead.
#'
#' @examples
#' w <- c(2, 4, 6, 8)
#' svy_normalize(w)          # sums to 4
#'
#' g <- c("A", "A", "B", "B")
#' svy_normalize(w, .by = g) # sums to 2 within each group
#'
#' @family weighting functions
#' @export
svy_normalize <- function(weights, .by = NULL) {

  check_weight_vector(weights)

  if (is.null(.by)) {
    s <- sum(weights)
    if (s == 0) {
      cli::cli_abort("{.arg weights} sum to zero; cannot normalize.",
                     class = "surveyr_error_value")
    }
    return(weights * (length(weights) / s))
  }

  check_by_vector(.by, weights)

  out <- rep(NA_real_, length(weights))
  idx <- by_split(as.character(.by))
  for (g in names(idx)) {
    rows <- idx[[g]]
    s <- sum(weights[rows])
    if (s == 0) {
      cli::cli_abort(
        "Weights in group {.val {g}} sum to zero; cannot normalize.",
        class = "surveyr_error_value"
      )
    }
    out[rows] <- weights[rows] * (length(rows) / s)
  }
  out
}


#' Project weights to population counts
#'
#' Rescales weights so they sum to a population size rather than to the sample
#' size. With `.by`, each group is projected to its own population.
#'
#' This is the step that makes group-wise weights comparable. Raking by group
#' returns weights summing to each group's case count, which is the right scale
#' *within* a group but not *across* groups. Projecting each group to its
#' population puts every case on a common scale, so the resulting weight is
#' correct for the whole dataset, for one group, or for any combination of
#' groups.
#'
#' @param weights A numeric vector of weights.
#' @param population The population size to project to. Without `.by`, a single
#'   number. With `.by`, a named numeric vector or list with one entry per
#'   group, named for the group value. Populations are never recycled across
#'   groups: each group's population is stated explicitly.
#' @param .by Optional vector of group labels, the same length as `weights`.
#'
#' @return A numeric vector the same length and order as `weights`.
#'
#' @section Group-wise weighting workflow:
#' The usual sequence when groups are mutually exclusive and each has its own
#' targets and its own known population:
#'
#' ```r
#' pops <- c(CA = 39000000, TX = 30000000, NY = 19000000)
#'
#' df <- df |>
#'   dplyr::mutate(
#'     RAKE_WT  = svy_rake(df, targets_by_state, base_weight = "BASE_WT", .by = state),
#'     TRIM_WT  = svy_trim(RAKE_WT, 0.01, 0.99, rescale = TRUE, .by = state),
#'     FINAL_WT = svy_project(TRIM_WT, pops, .by = state)
#'   )
#' ```
#'
#' `FINAL_WT` is then the weight to analyse with, at any level of aggregation.
#'
#' @seealso [svy_normalize()] to return to sample scale.
#'
#' @examples
#' w <- c(1, 1, 1, 1)
#' sum(svy_project(w, 1000))    # 1000
#'
#' g <- c("A", "A", "B", "B")
#' p <- c(A = 600, B = 400)
#' out <- svy_project(w, p, .by = g)
#' tapply(out, g, sum)
#'
#' @family weighting functions
#' @export
svy_project <- function(weights, population, .by = NULL) {

  check_weight_vector(weights)
  check_required(if (missing(population)) NULL else population, "population",
                 hint = "Supply the population size to project to.")

  # --- ungrouped ---------------------------------------------------------
  if (is.null(.by)) {
    if (!is.numeric(population) || length(population) != 1L ||
        is.na(population) || population <= 0) {
      cli::cli_abort(
        c("{.arg population} must be a single positive number.",
          if (length(population) > 1L)
            c("i" = "Supply {.arg .by} to project each group to its own population.")
          else NULL),
        class = "surveyr_error_value"
      )
    }
    s <- sum(weights)
    if (s == 0) {
      cli::cli_abort("{.arg weights} sum to zero; cannot project.",
                     class = "surveyr_error_value")
    }
    return(weights * (population / s))
  }

  # --- grouped -----------------------------------------------------------
  check_by_vector(.by, weights)
  keys <- as.character(.by)
  idx <- by_split(keys)

  population <- check_group_population(population, names(idx))

  out <- rep(NA_real_, length(weights))
  for (g in names(idx)) {
    rows <- idx[[g]]
    s <- sum(weights[rows])
    if (s == 0) {
      cli::cli_abort(
        "Weights in group {.val {g}} sum to zero; cannot project.",
        class = "surveyr_error_value"
      )
    }
    out[rows] <- weights[rows] * (population[[g]] / s)
  }
  out
}


# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' Validate a `.by` vector against the weights it accompanies
#' @keywords internal
#' @noRd
check_by_vector <- function(by, weights,
                            arg = ".by",
                            call = rlang::caller_env()) {
  if (length(by) != length(weights)) {
    cli::cli_abort(
      c("{.arg {arg}} must be the same length as {.arg weights}.",
        "x" = "{.arg weights} has {length(weights)} element{?s}, {.arg {arg}} has {length(by)}."),
      class = "surveyr_error_value", call = call
    )
  }
  if (anyNA(by)) {
    cli::cli_abort(
      c("{.arg {arg}} contains missing values.",
        "i" = "Every case must belong to a group."),
      class = "surveyr_error_missing", call = call
    )
  }
  invisible(by)
}

#' Validate per-group populations against the groups actually present
#' @keywords internal
#' @noRd
check_group_population <- function(population, groups, call = rlang::caller_env()) {

  if (is.list(population)) population <- unlist(population)

  if (!is.numeric(population)) {
    cli::cli_abort(
      c("{.arg population} must be numeric.",
        "x" = "Got {.cls {class(population)[1]}}."),
      class = "surveyr_error_type", call = call
    )
  }

  if (is.null(names(population))) {
    cli::cli_abort(
      c("{.arg population} must be named when {.arg .by} is used.",
        "i" = "Give one population per group, e.g. {.code c({groups[1]} = 1000000)}.",
        "i" = "Groups found: {.val {groups}}."),
      class = "surveyr_error_value", call = call
    )
  }

  missing_p <- setdiff(groups, names(population))
  if (length(missing_p) > 0) {
    cli::cli_abort(
      c("{.arg population} is missing an entry for {length(missing_p)} group{?s}.",
        "x" = "No population for: {.val {missing_p}}.",
        "i" = "Every group must have its own population."),
      class = "surveyr_error_value", call = call
    )
  }

  extra_p <- setdiff(names(population), groups)
  if (length(extra_p) > 0) {
    cli::cli_warn(
      c("{.arg population} has entries for {length(extra_p)} group{?s} not in the data.",
        "i" = "Ignoring: {.val {extra_p}}."),
      class = "surveyr_warning_population"
    )
  }

  bad <- population[groups]
  if (anyNA(bad) || any(bad <= 0)) {
    offenders <- groups[is.na(bad) | bad <= 0]
    cli::cli_abort(
      c("{.arg population} must be positive for every group.",
        "x" = "Invalid for: {.val {offenders}}."),
      class = "surveyr_error_value", call = call
    )
  }

  population
}
