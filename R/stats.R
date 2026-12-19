#' Weight summary statistics
#'
#' Computes design effect, effective sample size, margin of error and the
#' spread of the weights. Returns one row per group.
#'
#' @param weights A numeric vector of weights.
#' @param conf_level Confidence level for the margin of error. Required, with
#'   no default.
#' @param p Proportion the margin of error is computed at. Required, with no
#'   default. `0.5` is the conventional worst case, which is what the old
#'   `svy_stats()` assumed without saying so.
#' @param .by Optional vector of group labels, the same length as `weights`.
#'
#' @return A tibble with one row per group and columns `group`, `n`, `mean`,
#'   `sd`, `min`, `max`, `wt_ratio`, `deff`, `ess` and `moe`. `group` is `NA`
#'   when `.by` is not used.
#'
#' @details
#' The design effect is Kish's: `n * sum(w^2) / sum(w)^2`. Effective sample
#' size is `n / deff`. The margin of error is
#' `z * sqrt(p * (1 - p) / ess) * 100`, expressed in percentage points.
#'
#' @examples
#' data(survey_df)
#' svy_stats(survey_df$WEIGHT, conf_level = 0.95, p = 0.5)
#'
#' @family diagnostics
#' @export
svy_stats <- function(weights, conf_level, p, .by = NULL) {

  check_weight_vector(weights)
  check_required(if (missing(conf_level)) NULL else conf_level, "conf_level",
                 hint = "For example {.code conf_level = 0.95}.")
  check_required(if (missing(p)) NULL else p, "p",
                 hint = "For example {.code p = 0.5}, the conventional worst case.")

  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || conf_level <= 0 || conf_level >= 1) {
    cli::cli_abort("{.arg conf_level} must be a single number strictly between 0 and 1.",
                   class = "surveyr_error_value")
  }
  check_proportion(p)

  groups <- resolve_groups(weights, .by)

  rows <- lapply(names(groups), function(g) {
    w <- weights[groups[[g]]]
    stats_one(w, conf_level = conf_level, p = p, group = g)
  })

  out <- do.call(rbind, rows)
  if (is.null(.by)) out$group <- NA_character_
  out
}

#' @keywords internal
#' @noRd
stats_one <- function(w, conf_level, p, group) {
  n <- length(w)
  sum_w <- sum(w)
  deff <- n * sum(w^2) / sum_w^2
  ess <- n / deff
  z <- stats::qnorm(1 - (1 - conf_level) / 2)

  tibble::tibble(
    group    = group,
    n        = n,
    mean     = mean(w),
    sd       = stats::sd(w),
    min      = min(w),
    max      = max(w),
    wt_ratio = if (min(w) > 0) max(w) / min(w) else NA_real_,
    deff     = deff,
    ess      = ess,
    moe      = z * sqrt(p * (1 - p) / ess) * 100
  )
}


#' Weight quantiles
#'
#' @param weights A numeric vector of weights.
#' @param probs Quantile probabilities. Required, with no default.
#' @param .by Optional vector of group labels, the same length as `weights`.
#'
#' @return A tibble with columns `group`, `tile` and `value`, one row per
#'   group and probability.
#'
#' @examples
#' data(survey_df)
#' svy_tiles(survey_df$WEIGHT, probs = c(0, 0.25, 0.5, 0.75, 1))
#'
#' @family diagnostics
#' @export
svy_tiles <- function(weights, probs, .by = NULL) {

  check_weight_vector(weights)
  check_required(if (missing(probs)) NULL else probs, "probs",
                 hint = "For example {.code probs = c(0, 0.01, 0.25, 0.5, 0.75, 0.99, 1)}.")

  if (!is.numeric(probs) || length(probs) == 0 || anyNA(probs) ||
      any(probs < 0) || any(probs > 1)) {
    cli::cli_abort("{.arg probs} must be numeric values between 0 and 1.",
                   class = "surveyr_error_value")
  }
  probs <- sort(unique(probs))

  groups <- resolve_groups(weights, .by)

  rows <- lapply(names(groups), function(g) {
    w <- weights[groups[[g]]]
    tibble::tibble(
      group = g,
      tile  = paste0(format(probs * 100, trim = TRUE), "%"),
      value = unname(stats::quantile(w, probs = probs, names = FALSE))
    )
  })

  out <- do.call(rbind, rows)
  if (is.null(.by)) out$group <- NA_character_
  out
}


#' Compare weighted and unweighted distributions against targets
#'
#' Every target variable must be a factor in `data`, every level that has
#' cases must have a target, and every target level must be a level of the
#' factor. Anything else is an error rather than a silently re-based
#' percentage. Levels with no cases are allowed and show as 0%. Missing values
#' are excluded from the percentages; use [svy_check()] to find them before
#' raking.
#'
#' @param data A data frame or tibble.
#' @param targets A target list, in any form [svy_rake()] accepts. With `.by`,
#'   one target list per group.
#' @param weights Optional numeric vector of weights, `nrow(data)` long. When
#'   omitted, only the unweighted distribution is compared.
#' @param .by Optional grouping columns, using tidyselect.
#'
#' @return A tibble with columns `group`, `variable`, `level`,
#'   `target_pct`, `unwt_pct`, `target_unwt_diff` and, when `weights` is given,
#'   `wt_pct` and `target_wt_diff`.
#'
#' @examples
#' data(survey_df)
#' data(target_list)
#' svy_comps(survey_df, target_list, weights = survey_df$WEIGHT)
#'
#' @family diagnostics
#' @export
svy_comps <- function(data, targets, weights = NULL, .by = NULL) {

  check_data(data)
  check_required(if (missing(targets)) NULL else targets, "targets")

  if (!is.null(weights)) {
    check_weight_vector(weights)
    if (length(weights) != nrow(data)) {
      cli::cli_abort(
        c("{.arg weights} must have one element per row of {.arg data}.",
          "x" = "{.arg data} has {nrow(data)} row{?s}, {.arg weights} has {length(weights)}."),
        class = "surveyr_error_value"
      )
    }
  }

  by_cols <- eval_by(data, rlang::enquo(.by))

  call <- rlang::current_env()

  if (length(by_cols) == 0) {
    out <- comps_block(data, as_targets(targets), weights, group = NA_character_, call = call)
    return(out)
  }

  keys <- by_keys(data, by_cols)
  check_grouped_targets(targets, keys, by_cols)
  idx <- by_split(keys)

  rows <- lapply(names(idx), function(g) {
    r <- idx[[g]]
    comps_block(
      data[r, , drop = FALSE],
      as_targets(targets[[g]]),
      if (is.null(weights)) NULL else weights[r],
      group = g, call = call
    )
  })
  do.call(rbind, rows)
}

#' @keywords internal
#' @noRd
comps_block <- function(data, targets, weights, group,
                        call = rlang::caller_env()) {

  where <- if (is.na(group)) "" else sprintf(" in group '%s'", group)
  problems <- character(0)
  for (v in names(targets)) {
    if (!v %in% names(data)) {
      problems <- c(problems, sprintf("Target variable '%s' is not a column in the data.", v))
      next
    }
    type_err <- factor_type_problem(data[[v]], v)
    if (!is.null(type_err)) {
      problems <- c(problems, type_err)
      next
    }
    present <- unique(as.character(data[[v]][!is.na(data[[v]])]))
    untargeted <- setdiff(present, targets[[v]]$level)
    if (length(untargeted) > 0) {
      problems <- c(problems, sprintf(
        "Variable '%s': level(s) %s have cases but no target.", v, quote_vals(untargeted)))
    }
    unknown <- setdiff(targets[[v]]$level, levels(data[[v]]))
    if (length(unknown) > 0) {
      problems <- c(problems, sprintf(
        "Variable '%s': target level(s) %s are not levels of the factor in the data.",
        v, quote_vals(unknown)))
    }
  }
  if (length(problems) > 0) {
    cli::cli_abort(
      c(paste0("Cannot compare against targets{where}."),
        stats::setNames(problems, rep("x", length(problems)))),
      class = "surveyr_error_targets", call = call
    )
  }

  rows <- lapply(names(targets), function(v) {

    tg <- targets[[v]]
    col <- as.character(data[[v]])
    lv <- tg$level

    # Unweighted percentages, over non-missing cases.
    ok <- !is.na(col)
    unwt_n <- vapply(lv, function(l) sum(col[ok] == l), numeric(1))
    unwt_pct <- if (sum(unwt_n) > 0) unwt_n / sum(unwt_n) * 100 else rep(NA_real_, length(lv))

    out <- tibble::tibble(
      group            = group,
      variable         = v,
      level            = lv,
      target_pct       = tg$prop * 100,
      unwt_pct         = as.numeric(unwt_pct),
      target_unwt_diff = tg$prop * 100 - as.numeric(unwt_pct)
    )

    if (!is.null(weights)) {
      wt_n <- vapply(lv, function(l) sum(weights[ok][col[ok] == l]), numeric(1))
      wt_pct <- if (sum(wt_n) > 0) wt_n / sum(wt_n) * 100 else rep(NA_real_, length(lv))
      out$wt_pct <- as.numeric(wt_pct)
      out$target_wt_diff <- tg$prop * 100 - as.numeric(wt_pct)
    }

    out
  })

  do.call(rbind, rows)
}


# ---------------------------------------------------------------------------
# internals
# ---------------------------------------------------------------------------

#' Resolve a `.by` vector to a named list of row indices
#'
#' Returns a single "all" group when `.by` is NULL, so callers can use one
#' code path either way.
#' @keywords internal
#' @noRd
resolve_groups <- function(weights, by, call = rlang::caller_env()) {
  if (is.null(by)) {
    return(list(all = seq_along(weights)))
  }
  check_by_vector(by, weights, call = call)
  by_split(as.character(by))
}
