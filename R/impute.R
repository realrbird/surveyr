#' Impute missing values into new columns
#'
#' Runs a single imputation with [mice::mice()] over `vars_to_impute` and
#' `vars_to_keep`, then adds imputed copies of `vars_to_keep` to the data as
#' **new** columns. The original columns, including every column in
#' `vars_to_impute`, are left exactly as they were.
#'
#' `vars_to_impute` and `vars_to_keep` together make up the imputation model:
#' every one of them is used to predict the others, and any of them with
#' missing values is imputed. Only `vars_to_keep` are returned.
#'
#' Requires the mice package. `method = "rf"` (random forest, which replaces
#' the `"ranger"` method the old pewmethods-based version used) also needs the
#' ranger package.
#'
#' @param data A data frame or tibble.
#' @param vars_to_impute A character vector of column names to include in the
#'   imputation model.
#' @param vars_to_keep A character vector of column names whose imputed
#'   versions are added to the data. They are included in the model too.
#' @param method The [mice::mice()] imputation method, e.g. `"rf"`, `"pmm"`,
#'   `"cart"`. Required, with no default. A single method is used for every
#'   variable with missing values; complete variables are not imputed.
#' @param seed A single integer seed. Required, with no default, so imputations
#'   are reproducible. Your own random number stream is restored afterwards.
#' @param pre_fix Prefix for the new column names, used when `new_names` is
#'   `NULL`.
#' @param new_names Optional character vector of names for the new columns, the
#'   same length and order as `vars_to_keep`. Overrides `pre_fix`.
#' @param ... Further arguments passed to [mice::mice()], such as `maxit`, or
#'   `ntree` for `method = "rf"`.
#'
#' @details
#' Every column in the model must be a factor, numeric or logical. Character
#' columns and `haven_labelled` vectors must be converted to factors first, so
#' that you decide how their levels are defined.
#'
#' @return `data` with one new column per element of `vars_to_keep`, holding
#'   the imputed values. An error is thrown if any of them still has missing
#'   values after imputation.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("mice", quietly = TRUE) &&
#'     requireNamespace("ranger", quietly = TRUE)) {
#'   data(survey_df)
#'   df <- survey_df
#'   df$region[sample(nrow(df), 100)] <- NA
#'   out <- svy_impute(df, c("age_group", "sex_group"), "region",
#'                     method = "rf", seed = 1)
#'   table(is.na(out$region), is.na(out$imp_region))
#' }
#' }
#'
#' @family data and target preparation
#' @export
svy_impute <- function(data,
                       vars_to_impute,
                       vars_to_keep,
                       method,
                       seed,
                       pre_fix = "imp_",
                       new_names = NULL,
                       ...) {

  check_data(data)
  check_columns(data, vars_to_impute)
  check_columns(data, vars_to_keep)
  check_required(if (missing(method)) NULL else method, "method",
                 hint = 'For example {.code method = "rf"} (random forest) or {.code method = "pmm"}.')
  check_required(if (missing(seed)) NULL else seed, "seed",
                 hint = "For example {.code seed = 1234}.")

  if (!is.character(method) || length(method) != 1L || is.na(method) || !nzchar(method)) {
    cli::cli_abort("{.arg method} must be a single method name, such as {.val rf}.",
                   class = "surveyr_error_type")
  }
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || seed != round(seed)) {
    cli::cli_abort("{.arg seed} must be a single whole number.",
                   class = "surveyr_error_type")
  }

  # --- names of the new columns ---------------------------------------
  if (is.null(new_names)) {
    if (!is.character(pre_fix) || length(pre_fix) != 1L || is.na(pre_fix)) {
      cli::cli_abort("{.arg pre_fix} must be a single string.", class = "surveyr_error_type")
    }
    out_names <- paste0(pre_fix, vars_to_keep)
  } else {
    if (!is.character(new_names) || length(new_names) != length(vars_to_keep) ||
        anyNA(new_names) || any(new_names == "")) {
      cli::cli_abort(
        c("{.arg new_names} must be a character vector with one name per element of {.arg vars_to_keep}.",
          "x" = "{.arg vars_to_keep} has {length(vars_to_keep)} element{?s}, {.arg new_names} has {length(new_names)}."),
        class = "surveyr_error_value"
      )
    }
    out_names <- new_names
  }
  if (anyDuplicated(out_names)) {
    cli::cli_abort("The new column names must be unique: {.val {unique(out_names[duplicated(out_names)])}}.",
                   class = "surveyr_error_value")
  }
  clash <- intersect(out_names, names(data))
  if (length(clash) > 0) {
    cli::cli_abort(
      c("The new column{?s} {.val {clash}} already exist{?s/} in {.arg data}.",
        "i" = "Choose a different {.arg pre_fix} or {.arg new_names}."),
      class = "surveyr_error_value"
    )
  }

  # --- column types -------------------------------------------------------
  model_vars <- unique(c(vars_to_impute, vars_to_keep))
  bad <- model_vars[!vapply(data[model_vars], function(x) {
    !inherits(x, "haven_labelled") && (is.factor(x) || is.numeric(x) || is.logical(x))
  }, logical(1))]
  if (length(bad) > 0) {
    cli::cli_abort(
      c("Every imputation variable must be a factor, numeric or logical.",
        "x" = "Not usable: {.val {bad}}.",
        "i" = "Convert character columns with {.fn factor} and labelled columns with {.fn haven::as_factor}."),
      class = "surveyr_error_type"
    )
  }

  if (!requireNamespace("mice", quietly = TRUE)) {
    cli::cli_abort(
      c("The {.pkg mice} package is required for {.fn svy_impute}.",
        "i" = 'Install it with {.code install.packages("mice")}.'),
      class = "surveyr_error_dependency"
    )
  }
  if (identical(method, "rf") && !requireNamespace("ranger", quietly = TRUE)) {
    cli::cli_abort(
      c("{.code method = \"rf\"} needs the {.pkg ranger} package.",
        "i" = 'Install it with {.code install.packages("ranger")}.'),
      class = "surveyr_error_dependency"
    )
  }

  # mice() calls set.seed(); put the caller's random stream back afterwards.
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  }, add = TRUE)

  model_data <- as.data.frame(data[model_vars])
  imp <- tryCatch(
    mice::mice(model_data, m = 1, method = method, seed = seed,
               printFlag = FALSE, ...),
    error = function(e) {
      cli::cli_abort(
        c("Imputation failed.", "x" = conditionMessage(e)),
        class = "surveyr_error_impute"
      )
    }
  )
  completed <- mice::complete(imp, 1)

  still_na <- vars_to_keep[vapply(completed[vars_to_keep], anyNA, logical(1))]
  if (length(still_na) > 0) {
    cli::cli_abort(
      c("Imputation left missing values in {.val {still_na}}.",
        "i" = "mice may have dropped a constant or collinear predictor; see {.code mice::mice()$loggedEvents}."),
      class = "surveyr_error_impute"
    )
  }

  for (i in seq_along(vars_to_keep)) {
    data[[out_names[i]]] <- completed[[vars_to_keep[i]]]
  }
  data
}
