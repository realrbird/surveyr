#' Rake survey weights to population targets
#'
#' Rakes weights so that the weighted sample distribution of each target
#' variable matches its population distribution. Raking (iterative
#' proportional fitting) is performed by [survey::rake()]. If raking does not
#' converge within `maxit` iterations an error is thrown; weights are never
#' returned unconverged.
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
#'   base weight column. Every target variable must be a factor (not character
#'   and not a `haven_labelled` vector), with no missing values, and every
#'   level of it must have at least one case and a target.
#' @param targets A named list of population targets. Names must match columns
#'   in `data`. Each element may be a data frame with a level column and a
#'   population column (`Freq`, `prop`, `COUNT` or `N`), or a named numeric
#'   vector such as `c(male = 49, female = 51)`. Values may be percentages,
#'   proportions or counts; they are rescaled internally, so they do not need
#'   to sum to any particular number. Every value must be greater than zero.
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
#' @param maxit Maximum number of raking iterations.
#' @param epsilon Convergence tolerance passed to [survey::rake()]. Values
#'   below 1 are a proportion of the total weight: raking stops when no cell of
#'   the cross-classification moves by more than `epsilon * sum(weights)`.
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
#' `"|"`, for example `"CA|2024"` for `.by = c(state, year)`. Values of the
#' `.by` columns may not themselves contain `"|"`.
#'
#' Within a group, a factor level that has no cases in that group and is not
#' in that group's targets is ignored, since it belongs to other groups (for
#' example, the counties of other states). A level that is in the group's
#' targets but has no cases is an error.
#'
#' @seealso [svy_check()] to validate data against targets before raking,
#'   [svy_trim()] to trim the result, [svy_diagnostics()] to evaluate it;
#'   `vignette("surveyr")` for the full workflow and `vignette("by-group")`
#'   for raking within groups.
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
#' @family weighting functions
#' @export
svy_rake <- function(data,
                     targets,
                     base_weight,
                     .by = NULL,
                     maxit = 100L,
                     epsilon = 1e-8) {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")
  base_weight <- check_base_weight(data, if (missing(base_weight)) NULL else base_weight)
  check_solver(maxit, epsilon)

  by_cols <- eval_by(data, rlang::enquo(.by))
  call <- rlang::current_env()

  rake_by(
    data, targets, by_cols, data[[base_weight]],
    fun = function(d, tg, bw, grouped, group_label) {
      rake_block(d, tg, bw, maxit = maxit, epsilon = epsilon,
                 grouped = grouped, group_label = group_label, call = call)
    }
  )
}
