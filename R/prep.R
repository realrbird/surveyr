#' Collapse factor levels in the data and the targets together
#'
#' Merges levels of one raking variable, applying the same mapping to the data
#' and to that variable's targets so the two stay aligned. Target values for
#' merged levels are summed.
#'
#' @param data A data frame or tibble.
#' @param targets A target list, in any form [svy_rake()] accepts.
#' @param var_name The name of the variable to collapse. Must be a factor in
#'   `data` and an element of `targets`.
#' @param mapping A named list. Each name is a new level and each element is a
#'   character vector of the existing levels it replaces, e.g.
#'   `list("18-54" = c("18-30", "31-54"))`. Levels not mentioned are kept.
#'
#' @return A list with `data` (with `var_name` collapsed) and `targets` (with
#'   that variable's target replaced by a tibble holding the collapsed levels
#'   and their `Freq`, as percentages). Other targets are returned unchanged.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' out <- svy_collapse(survey_df, target_list, "age_group",
#'                     list("18-54" = c("18-30", "31-54")))
#' levels(out$data$age_group)
#' out$targets$age_group
#'
#' @family data and target preparation
#' @export
svy_collapse <- function(data, targets, var_name, mapping) {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")
  check_required(if (missing(mapping)) NULL else mapping, "mapping")
  var_name <- check_target_var(data, targets, var_name)

  x <- data[[var_name]]
  map <- collapse_map(levels(x), mapping)
  new_levels <- unique(unname(map))

  data[[var_name]] <- factor(unname(map[as.character(x)]), levels = new_levels)

  tg <- as_target_one(targets[[var_name]], var_name)
  unknown <- setdiff(tg$level, names(map))
  if (length(unknown) > 0) {
    cli::cli_abort(
      c("Target level{?s} {.val {unknown}} {?is/are} not {?a level/levels} of {.val {var_name}} in {.arg data}.",
        "i" = "Fix the target or the data with {.fn svy_check} before collapsing."),
      class = "surveyr_error_targets"
    )
  }
  collapsed <- tapply(tg$prop, factor(unname(map[tg$level]), levels = new_levels), sum)
  collapsed <- collapsed[!is.na(collapsed)]

  targets[[var_name]] <- target_table(var_name, names(collapsed), as.numeric(collapsed))
  list(data = data, targets = targets)
}

#' Add a missing-value level to the data and the targets
#'
#' For each target variable with missing values in `data`, recodes `NA` to a
#' new level (`missing_level`) and gives that level a target equal to its
#' unweighted share of the sample. The other target levels are scaled down by
#' the same share, so the variable is raked only among the non-missing cases
#' and the missing group keeps its sample share.
#'
#' Both the data and the targets are returned, because raking needs the new
#' level in both: changing only the targets would leave `NA` in the data.
#'
#' @param data A data frame or tibble.
#' @param targets A target list, in any form [svy_rake()] accepts.
#' @param missing_level The name of the new level. Must not already be a level
#'   of any affected variable.
#'
#' @return A list with `data` and `targets`. Variables with no missing values
#'   are returned unchanged. Each changed target is a tibble holding the levels
#'   and their `Freq`, as percentages.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' df <- survey_df
#' df$region[1:100] <- NA
#' out <- svy_reproportion_targets(df, target_list)
#' out$targets$region
#' table(out$data$region)
#'
#' @family data and target preparation
#' @export
svy_reproportion_targets <- function(data, targets, missing_level = "Missing") {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")
  if (!is.character(missing_level) || length(missing_level) != 1L ||
      is.na(missing_level) || !nzchar(missing_level)) {
    cli::cli_abort("{.arg missing_level} must be a single non-empty string.",
                   class = "surveyr_error_type")
  }

  canon <- as_targets(targets)

  for (v in names(canon)) {
    check_target_var(data, targets, v)
    x <- data[[v]]
    if (!anyNA(x)) next

    if (missing_level %in% levels(x) || missing_level %in% canon[[v]]$level) {
      cli::cli_abort(
        c("{.val {missing_level}} is already a level of {.val {v}}.",
          "i" = "Choose a different {.arg missing_level}."),
        class = "surveyr_error_value"
      )
    }

    share <- mean(is.na(x))
    tg <- canon[[v]]

    x <- factor(x, levels = c(levels(x), missing_level))
    x[is.na(x)] <- missing_level
    data[[v]] <- x

    targets[[v]] <- target_table(
      v,
      c(tg$level, missing_level),
      c(tg$prop * (1 - share), share)
    )
  }

  list(data = data, targets = targets)
}

#' Combine factors into one joint factor
#'
#' Builds a factor whose levels are every combination of the levels of `vars`,
#' for raking to a joint (interlocking) target such as age by sex. The first
#' variable varies fastest in the level order: `18-30/male`, `31-54/male`, ...,
#' `18-30/female`, ...
#'
#' Every combination is a level, including ones with no cases. Raking to the
#' result requires every combination to have cases, so collapse empty cells
#' with [svy_collapse()] first if needed.
#'
#' @param data A data frame or tibble.
#' @param vars A character vector of at least two factor column names.
#' @param sep The separator placed between level names.
#'
#' @return A factor with `nrow(data)` elements. A case missing on any of
#'   `vars` is `NA`.
#'
#' @examples
#' data(survey_df)
#' survey_df$age_sex <- svy_create_joint_var(survey_df, c("age_group", "sex_group"))
#' levels(survey_df$age_sex)
#'
#' @family data and target preparation
#' @export
svy_create_joint_var <- function(data, vars, sep = "/") {

  check_data(data)
  check_columns(data, vars)
  if (length(vars) < 2) {
    cli::cli_abort("{.arg vars} must name at least two columns.",
                   class = "surveyr_error_value")
  }
  if (!is.character(sep) || length(sep) != 1L || is.na(sep)) {
    cli::cli_abort("{.arg sep} must be a single string.", class = "surveyr_error_type")
  }
  bad <- vars[!vapply(data[vars], is.factor, logical(1))]
  if (length(bad) > 0) {
    cli::cli_abort(
      c("All of {.arg vars} must be factors.",
        "x" = "Not factors: {.val {bad}}."),
      class = "surveyr_error_type"
    )
  }

  grid <- expand.grid(lapply(data[vars], levels), stringsAsFactors = FALSE,
                      KEEP.OUT.ATTRS = FALSE)
  joint_levels <- do.call(paste, c(unname(as.list(grid)), sep = sep))
  if (anyDuplicated(joint_levels)) {
    cli::cli_abort(
      c("Combining these levels with {.val {sep}} produces duplicate names.",
        "i" = "Choose a {.arg sep} that does not appear in any level."),
      class = "surveyr_error_value"
    )
  }

  values <- do.call(paste, c(unname(lapply(data[vars], as.character)), sep = sep))
  any_na <- Reduce(`|`, lapply(data[vars], is.na))
  values[any_na] <- NA_character_

  factor(values, levels = joint_levels)
}

# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' Check a single variable is a factor in data and present in targets
#' @keywords internal
#' @noRd
check_target_var <- function(data, targets, var_name, call = rlang::caller_env()) {
  if (!is.character(var_name) || length(var_name) != 1L || is.na(var_name)) {
    cli::cli_abort("{.arg var_name} must be a single column name.",
                   class = "surveyr_error_type", call = call)
  }
  if (!is.list(targets) || !var_name %in% names(targets)) {
    cli::cli_abort("{.val {var_name}} is not in {.arg targets}.",
                   class = "surveyr_error_targets", call = call)
  }
  check_columns(data, var_name, call = call)
  prob <- factor_type_problem(data[[var_name]], var_name)
  if (!is.null(prob)) {
    cli::cli_abort(prob, class = "surveyr_error_type", call = call)
  }
  invisible(var_name)
}

#' Turn a collapse mapping into a named vector: old level -> new level
#' @keywords internal
#' @noRd
collapse_map <- function(old_levels, mapping, call = rlang::caller_env()) {
  if (!is.list(mapping) || length(mapping) == 0 || is.null(names(mapping)) ||
      any(is.na(names(mapping)) | names(mapping) == "")) {
    cli::cli_abort(
      c("{.arg mapping} must be a named list.",
        "i" = 'For example {.code list("18-54" = c("18-30", "31-54"))}.'),
      class = "surveyr_error_type", call = call
    )
  }
  used <- unlist(mapping, use.names = FALSE)
  if (!is.character(used)) {
    cli::cli_abort("Every element of {.arg mapping} must be a character vector of levels.",
                   class = "surveyr_error_type", call = call)
  }
  unknown <- setdiff(used, old_levels)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c("{.arg mapping} names level{?s} that do not exist: {.val {unknown}}.",
        "i" = "Existing levels: {.val {old_levels}}."),
      class = "surveyr_error_value", call = call
    )
  }
  if (anyDuplicated(used)) {
    cli::cli_abort(
      "Level{?s} {.val {unique(used[duplicated(used)])}} appear{?s/} in more than one group of {.arg mapping}.",
      class = "surveyr_error_value", call = call
    )
  }
  map <- stats::setNames(old_levels, old_levels)
  for (new in names(mapping)) map[mapping[[new]]] <- new
  map
}

#' Build a target table in the user-facing form: level column + Freq
#' @keywords internal
#' @noRd
target_table <- function(var, levels, prop) {
  out <- tibble::tibble(
    level = factor(levels, levels = levels),
    Freq = prop / sum(prop) * 100
  )
  names(out)[1] <- var
  out
}
