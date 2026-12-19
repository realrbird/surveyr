#' Full diagnostics for a set of weights
#'
#' Bundles [svy_stats()], [svy_tiles()] and [svy_comps()] into one object.
#'
#' The result is a list of three tidy tibbles -- `stats`, `tiles` and `comps`
#' -- which saves cleanly with [saveRDS()], and which [svy_flatten()] turns
#' into a single long tibble and [svy_write_xlsx()] turns into a workbook.
#'
#' Groups appear as *rows* within each component rather than as another level
#' of nesting. That is deliberate: a list nested by group is what makes
#' spreadsheet export painful, whereas a tibble with a leading `group` column
#' is one step from a worksheet and just as easy to filter in R.
#'
#' @param data A data frame or tibble.
#' @param targets A target list, in any form [svy_rake()] accepts. With `.by`,
#'   one target list per group.
#' @param weights A numeric vector of weights, `nrow(data)` long.
#' @param conf_level Confidence level for the margin of error. Required.
#' @param p Proportion the margin of error is computed at. Required.
#' @param probs Quantile probabilities. Required.
#' @param .by Optional grouping columns, using tidyselect.
#' @param label Optional label identifying this set of weights. Carried into
#'   the flattened output so several diagnostics can be stacked and told apart.
#'
#' @return An object of class `surveyr_diagnostics`: a list with elements
#'   `stats`, `tiles` and `comps`, each a tibble.
#'
#' @seealso [svy_flatten()], [svy_write_xlsx()], [svy_compare()];
#'   `vignette("diagnostics")` walks through every diagnostic.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#'
#' d <- svy_diagnostics(
#'   survey_df, target_list, weights = survey_df$WEIGHT,
#'   conf_level = 0.95, p = 0.5, probs = c(0, 0.25, 0.5, 0.75, 1)
#' )
#' d
#' d$stats
#'
#' @family diagnostics
#' @export
svy_diagnostics <- function(data,
                            targets,
                            weights,
                            conf_level,
                            p,
                            probs,
                            .by = NULL,
                            label = NULL) {

  check_data(data)
  check_required(if (missing(weights)) NULL else weights, "weights",
                 hint = "Supply the weight vector to evaluate.")
  check_weight_vector(weights)

  if (length(weights) != nrow(data)) {
    cli::cli_abort(
      c("{.arg weights} must have one element per row of {.arg data}.",
        "x" = "{.arg data} has {nrow(data)} row{?s}, {.arg weights} has {length(weights)}."),
      class = "surveyr_error_value"
    )
  }

  by_quo <- rlang::enquo(.by)
  by_cols <- eval_by(data, by_quo)
  by_vec <- if (length(by_cols) == 0) NULL else by_keys(data, by_cols)

  out <- list(
    stats = svy_stats(weights, conf_level = conf_level, p = p, .by = by_vec),
    tiles = svy_tiles(weights, probs = probs, .by = by_vec),
    comps = svy_comps(data, targets, weights = weights, .by = !!by_quo)
  )

  if (!is.null(label)) {
    out <- lapply(out, function(d) {
      d$label <- label
      d[c("label", setdiff(names(d), "label"))]
    })
  }

  structure(out, class = "surveyr_diagnostics", label = label)
}

#' @export
print.surveyr_diagnostics <- function(x, ...) {
  lab <- attr(x, "label")
  cli::cli_h1(if (is.null(lab)) "Weight diagnostics" else paste("Weight diagnostics:", lab))

  cli::cli_h2("Stats")
  print(x$stats, n = Inf)

  cli::cli_h2("Quantiles")
  print(x$tiles, n = Inf)

  cli::cli_h2("Target alignment")
  print(x$comps, n = Inf)

  invisible(x)
}


#' Flatten diagnostics into a single long tibble
#'
#' Stacks the components of one or more [svy_diagnostics()] results into one
#' tibble with a `component` column. Useful for writing to a single sheet, or
#' for filtering across several weights at once.
#'
#' @param ... One or more `surveyr_diagnostics` objects. Names, if given, are
#'   used as the `label`.
#'
#' @return A tibble with columns `label`, `component`, `group` and the union of
#'   the component columns, with `NA` where a column does not apply.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#'
#' d <- svy_diagnostics(
#'   survey_df, target_list, weights = survey_df$WEIGHT,
#'   conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1)
#' )
#' svy_flatten(base = d)
#'
#' @family diagnostics
#' @export
svy_flatten <- function(...) {

  dots <- list(...)
  if (length(dots) == 0) {
    cli::cli_abort("Supply at least one {.cls surveyr_diagnostics} object.",
                   class = "surveyr_error_missing_arg")
  }

  bad <- !vapply(dots, inherits, logical(1), "surveyr_diagnostics")
  if (any(bad)) {
    cli::cli_abort(
      c("All inputs must be {.cls surveyr_diagnostics} objects.",
        "x" = "Input {which(bad)[1]} is {.cls {class(dots[[which(bad)[1]]])[1]}}."),
      class = "surveyr_error_type"
    )
  }

  nms <- names(dots)
  labels <- vapply(seq_along(dots), function(i) {
    if (!is.null(nms) && !is.na(nms[i]) && nzchar(nms[i])) return(nms[i])
    lab <- attr(dots[[i]], "label")
    if (!is.null(lab)) lab else paste0("weights_", i)
  }, character(1))

  pieces <- list()
  for (i in seq_along(dots)) {
    for (comp in names(dots[[i]])) {
      d <- dots[[i]][[comp]]
      d$label <- labels[i]
      d$component <- comp
      pieces[[length(pieces) + 1L]] <- d
    }
  }

  all_cols <- unique(unlist(lapply(pieces, names)))
  lead <- c("label", "component", "group")
  all_cols <- c(lead, setdiff(all_cols, lead))

  pieces <- lapply(pieces, function(d) {
    for (cl in setdiff(all_cols, names(d))) d[[cl]] <- NA
    d[all_cols]
  })

  do.call(rbind, pieces)
}


#' Write diagnostics to an Excel workbook
#'
#' Writes one worksheet per component, so a stakeholder gets `stats`, `tiles`
#' and `comps` as separate tabs rather than a nested list they cannot open.
#'
#' Requires the `writexl` package.
#'
#' @param ... One or more [svy_diagnostics()] results. Names are used as
#'   labels, as in [svy_flatten()].
#' @param path Path to the `.xlsx` file to write.
#' @param flat If `TRUE`, write a single `diagnostics` sheet from
#'   [svy_flatten()] instead of one sheet per component.
#'
#' @return `path`, invisibly.
#'
#' @examplesIf requireNamespace("writexl", quietly = TRUE)
#' data(survey_df)
#' data(target_list)
#' d <- svy_diagnostics(survey_df, target_list, weights = survey_df$WEIGHT,
#'                      conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1))
#' path <- tempfile(fileext = ".xlsx")
#' svy_write_xlsx(final = d, path = path)
#' file.exists(path)
#' unlink(path)
#'
#' @family diagnostics
#' @export
svy_write_xlsx <- function(..., path, flat = FALSE) {

  if (!requireNamespace("writexl", quietly = TRUE)) {
    cli::cli_abort(
      c("The {.pkg writexl} package is required to write Excel files.",
        "i" = 'Install it with {.code install.packages("writexl")}.'),
      class = "surveyr_error_dependency"
    )
  }
  check_required(if (missing(path)) NULL else path, "path",
                 hint = "Where should the workbook be written?")

  flat_tbl <- svy_flatten(...)

  sheets <- if (isTRUE(flat)) {
    list(diagnostics = flat_tbl)
  } else {
    split(flat_tbl, flat_tbl$component)
  }

  # Drop all-NA columns per sheet so each tab shows only relevant fields.
  sheets <- lapply(sheets, function(d) {
    keep <- vapply(d, function(cl) !all(is.na(cl)), logical(1))
    d[, keep, drop = FALSE]
  })

  writexl::write_xlsx(sheets, path = path)
  invisible(path)
}


#' Compare diagnostics across several sets of weights
#'
#' Runs [svy_diagnostics()] for each named weight vector against the same data
#' and targets, and returns the flattened comparison.
#'
#' @param data A data frame or tibble.
#' @param targets A target list.
#' @param weights A **named** list of numeric weight vectors, each
#'   `nrow(data)` long.
#' @param conf_level,p,probs As in [svy_diagnostics()]. All required.
#' @param .by Optional grouping columns, using tidyselect.
#'
#' @return A tibble as returned by [svy_flatten()], with one `label` per
#'   weight vector.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' survey_df$BASE_WT <- 1
#' raked <- svy_rake(survey_df, target_list, base_weight = "BASE_WT")
#'
#' svy_compare(
#'   survey_df, target_list,
#'   weights = list(base = survey_df$WEIGHT, raked = raked),
#'   conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1)
#' )
#'
#' @family diagnostics
#' @export
svy_compare <- function(data, targets, weights, conf_level, p, probs, .by = NULL) {

  check_data(data)
  check_required(if (missing(weights)) NULL else weights, "weights",
                 hint = "Supply a named list of weight vectors.")

  if (!is.list(weights) || is.null(names(weights)) ||
      any(names(weights) == "" | is.na(names(weights)))) {
    cli::cli_abort(
      c("{.arg weights} must be a named list of weight vectors.",
        "i" = 'For example {.code list(base = w1, raked = w2)}.'),
      class = "surveyr_error_type"
    )
  }

  by_quo <- rlang::enquo(.by)

  diags <- lapply(names(weights), function(nm) {
    svy_diagnostics(
      data, targets, weights = weights[[nm]],
      conf_level = conf_level, p = p, probs = probs,
      .by = !!by_quo, label = nm
    )
  })
  names(diags) <- names(weights)

  do.call(svy_flatten, diags)
}
