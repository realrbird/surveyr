#' Rake survey weights to population targets
#'
#' Calibrates weights so that the weighted sample distribution of each target
#' variable matches its population distribution. Raking is performed by
#' [survey::calibrate()] with `calfun = "raking"`.
#'
#' `svy_rake()` returns a plain numeric vector the same length and in the same
#' order as the rows of `data`, so it is designed to be assigned straight to a
#' column:
#'
#' ```r
#' df <- df |> dplyr::mutate(WEIGHT = svy_rake(df, targets, base_weight = "BASE_WT"))
#' ```
#'
#' @param data A data frame or tibble containing the target variables and the
#'   base weight column.
#' @param targets A named list of population targets. Names must match columns
#'   in `data`. Each element may be a data frame with a level column and a
#'   population column (`Freq`, `prop`, `COUNT` or `N`), or a named numeric
#'   vector such as `c(male = 49, female = 51)`. Values may be percentages,
#'   proportions or counts; they are rescaled internally, so they do not need
#'   to sum to any particular number.
#'
#'   When `.by` is supplied, `targets` must instead be a named list of such
#'   lists, with one entry per group (see Grouping).
#' @param base_weight The name of a numeric column in `data` holding the
#'   starting weights. Required, with no default. A numeric constant is not
#'   accepted: if every case should start at 1, create that column first so
#'   that the starting point is visible in the data.
#' @param .by Optional. Columns identifying groups to rake separately, using
#'   tidyselect (e.g. `.by = state` or `.by = c(state, wave)`). Each group is
#'   raked independently to its own targets.
#' @param maxit Maximum number of calibration iterations.
#' @param epsilon Convergence tolerance passed to [survey::calibrate()].
#'
#' @return A numeric vector of weights with `nrow(data)` elements, in the same
#'   order as `data`. Weights sum to the number of cases; when `.by` is used
#'   they sum to the group's case count within each group.
#'
#' @section Grouping:
#' When `.by` is supplied, every group must have its own entry in `targets`,
#' named for the group value. Targets are never recycled across groups: if two
#' groups share the same targets you repeat them, so that the call site always
#' shows what each group was raked to.
#'
#' ```r
#' targets_by_state <- list(
#'   CA = list(age_group = c(...), sex_group = c(...)),
#'   TX = list(age_group = c(...), sex_group = c(...))
#' )
#' df$WEIGHT <- svy_rake(df, targets_by_state, base_weight = "BASE_WT", .by = state)
#' ```
#'
#' With several `.by` columns the group name is the column values joined with
#' `"|"`, for example `"CA|2024"` for `.by = c(state, year)`.
#'
#' @seealso [svy_check()] to validate data against targets before raking,
#'   [svy_trim()] to trim the result, [svy_diagnostics()] to evaluate it.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#'
#' # base_weight must be a column, so create one for an unweighted sample
#' survey_df$BASE_WT <- 1
#' w <- svy_rake(survey_df, target_list, base_weight = "BASE_WT")
#' sum(w)   # 2000
#'
#' @export
svy_rake <- function(data,
                     targets,
                     base_weight,
                     .by = NULL,
                     maxit = 100L,
                     epsilon = 1e-10) {

  check_data(data)
  check_required(targets, "targets")
  base_weight <- check_base_weight(data, if (missing(base_weight)) NULL else base_weight)

  by_cols <- eval_by(data, rlang::enquo(.by))

  # --- Ungrouped ---------------------------------------------------------
  if (length(by_cols) == 0) {
    if (is_grouped_targets(targets)) {
      cli::cli_abort(
        c("{.arg targets} looks like one target list per group, but {.arg .by} was not supplied.",
          "i" = "Pass {.arg .by} to rake by group, or supply a single target list."),
        class = "surveyr_error_targets"
      )
    }
    return(rake_block(
      data, as_targets(targets), base_weight,
      maxit = maxit, epsilon = epsilon
    ))
  }

  # --- Grouped -----------------------------------------------------------
  keys <- by_keys(data, by_cols)
  check_grouped_targets(targets, keys, by_cols)
  idx <- by_split(keys)

  out <- rep(NA_real_, nrow(data))
  for (g in names(idx)) {
    rows <- idx[[g]]
    out[rows] <- rake_block(
      data[rows, , drop = FALSE],
      as_targets(targets[[g]]),
      base_weight,
      maxit = maxit, epsilon = epsilon,
      group_label = g
    )
  }

  out
}
