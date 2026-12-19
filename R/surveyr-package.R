#' surveyr: survey weighting, raking and diagnostics
#'
#' surveyr produces and checks survey weights: it validates targets before
#' raking, rakes (optionally within groups), trims or optimizes the weights to
#' a maximum design effect or weight ratio, and reports diagnostics for one or
#' several sets of weights, ready to export to Excel.
#'
#' Start with `vignette("surveyr")`. The other articles cover preparing
#' targets (`vignette("targets")`), trimming (`vignette("trimming")`),
#' weighting an opt-in online sample (`vignette("nonprob")`), diagnostics
#' (`vignette("diagnostics")`) and raking within groups
#' (`vignette("by-group")`).
#'
#' @section Conventions:
#' * **Required choices have no defaults.** Arguments that change what the
#'   weights mean (`base_weight`, the trim rules, `rescale`, `conf_level`, `p`,
#'   `probs`, `population`, the imputation `method` and `seed`) must always be
#'   supplied, so that every call shows the choices behind it.
#' * **Base weights are columns.** `base_weight` is the name of a numeric column
#'   with no missing, zero or negative values. For an unweighted sample, add a
#'   column of 1s first.
#' * **Raking variables are factors.** Every target variable must be a factor
#'   whose levels each have cases and a positive target.
#' * **Weights in, weights out.** Raking and trimming functions return a plain
#'   numeric vector in the same row order as the input, ready to assign to a
#'   column.
#' * **Two kinds of `.by`.** Functions that take `data` (`svy_rake()`,
#'   `svy_rake_trim()`, `svy_rake_optimize()`, `svy_check()`, `svy_comps()`,
#'   `svy_diagnostics()`, `svy_compare()`) take `.by` as column names, using
#'   tidyselect: `.by = state` or `.by = c(state, wave)`. Functions that take a
#'   weight vector (`svy_trim()`, `svy_trim_points()`, `svy_normalize()`,
#'   `svy_project()`, `svy_stats()`, `svy_tiles()`) take `.by` as a vector of
#'   group labels the same length as the weights, such as `df$state`.
#' * **Errors carry classes** such as `surveyr_error_rake`,
#'   `surveyr_error_targets` and `surveyr_error_converge`, so they can be
#'   caught with [tryCatch()].
#'
"_PACKAGE"

#' @importFrom stats setNames
NULL
