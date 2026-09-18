#' Trim extreme survey weights
#'
#' Caps weights at quantile thresholds, absolute values, or both, to limit the
#' influence of extreme cases. Operates on a weight vector and returns a weight
#' vector -- trimming needs nothing from the rest of the data.
#'
#' Both the cut points and whether to rescale are explicit, with no defaults:
#' these are the two choices that determine what the trimmed weights mean, and
#' they are the two things a client will ask about.
#'
#' @param weights A numeric vector of weights.
#' @param lower_quantile,upper_quantile Quantile cut points in `[0, 1]`, e.g.
#'   `0.01` and `0.99`. Use `NULL` for no quantile cap on that side.
#' @param min_weight,max_weight Absolute caps. Use `NULL` for none. When both a
#'   quantile and an absolute cap are given for a side, the tighter of the two
#'   is applied, and [svy_trim_points()] will tell you which one bound.
#' @param rescale Logical, required. If `TRUE`, trimmed weights are rescaled so
#'   they sum to the same total as the input, which preserves the effective
#'   sample size scale but pushes some weights slightly back past the cap. If
#'   `FALSE`, the caps hold exactly and the sum changes.
#' @param .by Optional vector of group labels the same length as `weights`.
#'   When supplied, cut points are computed and applied within each group, and
#'   rescaling preserves each group's own total.
#'
#' @return A numeric vector of trimmed weights, the same length and order as
#'   `weights`.
#'
#' @seealso [svy_trim_points()] to see the cut points that would be applied
#'   without applying them.
#'
#' @examples
#' data(survey_df)
#'
#' # Quantile trimming, caps hold exactly
#' w1 <- svy_trim(survey_df$WEIGHT, 0.01, 0.99, rescale = FALSE)
#'
#' # Same cut points, rescaled to preserve the original total
#' w2 <- svy_trim(survey_df$WEIGHT, 0.01, 0.99, rescale = TRUE)
#' sum(w2) - sum(survey_df$WEIGHT)   # ~0
#'
#' # Absolute caps instead
#' w3 <- svy_trim(survey_df$WEIGHT, min_weight = 30, max_weight = 60, rescale = FALSE)
#'
#' @export
svy_trim <- function(weights,
                     lower_quantile = NULL,
                     upper_quantile = NULL,
                     min_weight = NULL,
                     max_weight = NULL,
                     rescale,
                     .by = NULL) {

  check_weight_vector(weights)
  check_required(if (missing(rescale)) NULL else rescale, "rescale",
                 hint = "Use {.code rescale = TRUE} to preserve the total, {.code rescale = FALSE} to hold the caps exactly.")

  if (!is.logical(rescale) || length(rescale) != 1L || is.na(rescale)) {
    cli::cli_abort("{.arg rescale} must be {.val TRUE} or {.val FALSE}.",
                   class = "surveyr_error_type")
  }

  pts <- resolve_trim_args(lower_quantile, upper_quantile, min_weight, max_weight)

  if (is.null(.by)) {
    return(trim_block(weights, pts, rescale))
  }

  if (length(.by) != length(weights)) {
    cli::cli_abort(
      c("{.arg .by} must be the same length as {.arg weights}.",
        "x" = "{.arg weights} has {length(weights)} element{?s}, {.arg .by} has {length(.by)}."),
      class = "surveyr_error_value"
    )
  }
  if (anyNA(.by)) {
    cli::cli_abort("{.arg .by} contains missing values.", class = "surveyr_error_missing")
  }

  out <- rep(NA_real_, length(weights))
  idx <- by_split(as.character(.by))
  for (g in names(idx)) {
    rows <- idx[[g]]
    out[rows] <- trim_block(weights[rows], pts, rescale)
  }
  out
}

#' Report the cut points trimming would apply
#'
#' Returns the thresholds [svy_trim()] would use, and which rule produced each
#' one, without trimming anything. Useful when a stakeholder asks what the trim
#' points were.
#'
#' @inheritParams svy_trim
#' @return A tibble with one row per group (one row if `.by` is `NULL`) and
#'   columns `group`, `lower`, `upper`, `lower_rule`, `upper_rule`,
#'   `n_trimmed_low` and `n_trimmed_high`.
#'
#' @examples
#' data(survey_df)
#' svy_trim_points(survey_df$WEIGHT, 0.01, 0.99, max_weight = 60)
#'
#' @export
svy_trim_points <- function(weights,
                            lower_quantile = NULL,
                            upper_quantile = NULL,
                            min_weight = NULL,
                            max_weight = NULL,
                            .by = NULL) {

  check_weight_vector(weights)
  pts <- resolve_trim_args(lower_quantile, upper_quantile, min_weight, max_weight)

  groups <- if (is.null(.by)) list(all = seq_along(weights)) else by_split(as.character(.by))

  rows <- lapply(names(groups), function(g) {
    w <- weights[groups[[g]]]
    b <- trim_bounds(w, pts)
    tibble::tibble(
      group          = g,
      lower          = b$lower,
      upper          = b$upper,
      lower_rule     = b$lower_rule,
      upper_rule     = b$upper_rule,
      n_trimmed_low  = sum(w < b$lower),
      n_trimmed_high = sum(w > b$upper)
    )
  })

  out <- do.call(rbind, rows)
  if (is.null(.by)) out$group <- NA_character_
  out
}

# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' Validate the four cap arguments and bundle them
#' @keywords internal
#' @noRd
resolve_trim_args <- function(lower_quantile, upper_quantile,
                              min_weight, max_weight,
                              call = rlang::caller_env()) {

  if (is.null(lower_quantile) && is.null(upper_quantile) &&
      is.null(min_weight) && is.null(max_weight)) {
    cli::cli_abort(
      c("No trimming rule was given.",
        "i" = "Supply at least one of {.arg lower_quantile}, {.arg upper_quantile}, {.arg min_weight} or {.arg max_weight}."),
      class = "surveyr_error_missing_arg", call = call
    )
  }

  if (!is.null(lower_quantile)) check_proportion(lower_quantile, call = call)
  if (!is.null(upper_quantile)) check_proportion(upper_quantile, call = call)

  if (!is.null(lower_quantile) && !is.null(upper_quantile) &&
      lower_quantile >= upper_quantile) {
    cli::cli_abort(
      c("{.arg lower_quantile} must be less than {.arg upper_quantile}.",
        "x" = "Got {lower_quantile} and {upper_quantile}."),
      class = "surveyr_error_value", call = call
    )
  }

  for (nm in c("min_weight", "max_weight")) {
    v <- get(nm)
    if (!is.null(v) && (!is.numeric(v) || length(v) != 1L || is.na(v) || v < 0)) {
      cli::cli_abort("{.arg {nm}} must be a single non-negative number.",
                     class = "surveyr_error_value", call = call)
    }
  }

  if (!is.null(min_weight) && !is.null(max_weight) && min_weight >= max_weight) {
    cli::cli_abort(
      c("{.arg min_weight} must be less than {.arg max_weight}.",
        "x" = "Got {min_weight} and {max_weight}."),
      class = "surveyr_error_value", call = call
    )
  }

  list(lq = lower_quantile, uq = upper_quantile,
       minw = min_weight, maxw = max_weight)
}

#' Work out the actual bounds for one block of weights
#' @keywords internal
#' @noRd
trim_bounds <- function(w, pts) {

  lower <- -Inf; lower_rule <- NA_character_
  upper <-  Inf; upper_rule <- NA_character_

  if (!is.null(pts$lq)) {
    lower <- unname(stats::quantile(w, pts$lq, names = FALSE))
    lower_rule <- sprintf("quantile(%g)", pts$lq)
  }
  if (!is.null(pts$minw) && pts$minw > lower) {
    lower <- pts$minw
    lower_rule <- "min_weight"
  }

  if (!is.null(pts$uq)) {
    upper <- unname(stats::quantile(w, pts$uq, names = FALSE))
    upper_rule <- sprintf("quantile(%g)", pts$uq)
  }
  if (!is.null(pts$maxw) && pts$maxw < upper) {
    upper <- pts$maxw
    upper_rule <- "max_weight"
  }

  list(lower = lower, upper = upper,
       lower_rule = lower_rule, upper_rule = upper_rule)
}

#' Trim one block of weights
#' @keywords internal
#' @noRd
trim_block <- function(w, pts, rescale) {

  b <- trim_bounds(w, pts)

  out <- w
  out[out < b$lower] <- b$lower
  out[out > b$upper] <- b$upper

  if (isTRUE(rescale)) {
    s <- sum(out)
    if (s > 0) out <- out * (sum(w) / s)
  }

  out
}
