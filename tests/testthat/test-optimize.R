hard <- make_hard_fixture()
hd <- hard$data
ht <- hard$targets

stats_of <- function(w) svy_stats(w, conf_level = 0.95, p = 0.5)
max_gap <- function(data, targets, w) {
  max(abs(svy_comps(data, targets, weights = w)$target_wt_diff))
}
expect_valid_weights <- function(w, n) {
  expect_type(w, "double")
  expect_length(w, n)
  expect_true(all(is.finite(w)))
  expect_true(all(w > 0))
  expect_equal(sum(w), n)
}

test_that("the fixture really cannot be raked exactly within max_deff = 2", {
  w0 <- svy_rake(hd, ht, base_weight = "initial_weight")
  expect_gt(stats_of(w0)$deff, 3)
})

# --- argument checks --------------------------------------------------------

test_that("svy_rake_optimize validates its arguments", {
  df <- survey_df
  df$bw <- 1
  expect_error(svy_rake_optimize(df, target_list, base_weight = "bw"),
               class = "surveyr_error_missing_arg")
  expect_error(svy_rake_optimize(df, target_list, max_deff = 2),
               class = "surveyr_error_missing_arg")
  expect_error(svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 0.5),
               class = "surveyr_error_value")
  expect_error(svy_rake_optimize(df, target_list, base_weight = "bw", max_wt_ratio = 0.5),
               class = "surveyr_error_value")
  expect_error(svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 2,
                                 min_weight = 1.2), class = "surveyr_error_value")
  expect_error(svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 2,
                                 max_weight_min = 1), class = "surveyr_error_value")
  expect_error(svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 2,
                                 step = 0), class = "surveyr_error_value")
  # tol is still accepted for compatibility
  expect_no_error(svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 5,
                                    tol = 1e-3))
})

# --- an already-feasible rake -----------------------------------------------

test_that("a plain rake that meets the limits is returned with exact alignment", {
  df <- survey_df
  df$bw <- df$WEIGHT
  w0 <- svy_rake(df, target_list, base_weight = "bw")
  w <- svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 5)
  expect_equal(w, w0)
  expect_lt(max_gap(df, target_list, w), 1e-5)
})

# --- the limits are the only requirement ------------------------------------

test_that("max_deff only: the limit holds and target gaps are allowed", {
  w <- svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 2)
  expect_valid_weights(w, nrow(hd))
  expect_lte(stats_of(w)$deff, 2)
  # exact raking was impossible, so the result is approximate, not an error
  expect_gt(max_gap(hd, ht, w), 0.01)
})

test_that("max_wt_ratio only: the limit holds", {
  w <- svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_wt_ratio = 15)
  expect_valid_weights(w, nrow(hd))
  expect_lte(stats_of(w)$wt_ratio, 15)
})

test_that("both limits: each holds independently", {
  w <- svy_rake_optimize(hd, ht, base_weight = "initial_weight",
                         max_deff = 2.2, max_wt_ratio = 12)
  s <- stats_of(w)
  expect_lte(s$deff, 2.2)
  expect_lte(s$wt_ratio, 12)
})

test_that("the loosest working cap is chosen, as in the legacy version", {
  ctl <- surveyr:::check_optimize_args(2, NULL, NULL, 5, 1.5, 0.1)
  res <- surveyr:::optimize_search(hd, surveyr:::as_targets(ht), hd$initial_weight, ctl,
                                   max_iter = 10, maxit = 100, epsilon = 1e-8)
  cand <- res$candidates
  # every cap tried before the chosen one failed; the chosen one passed
  expect_true(all(!cand$feasible[-nrow(cand)]))
  expect_true(cand$feasible[nrow(cand)])
  expect_equal(diff(cand$upper[-1]), rep(-0.1, nrow(cand) - 2), tolerance = 1e-8)
})

test_that("min_weight is applied as a lower cap", {
  w <- svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 2,
                         min_weight = 0.2)
  expect_gte(min(w), 0.2 - 1e-8)
  expect_lte(stats_of(w)$deff, 2)
})

test_that("row order is preserved", {
  w <- svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 2)
  set.seed(5)
  perm <- sample(nrow(hd))
  w2 <- svy_rake_optimize(hd[perm, ], ht, base_weight = "initial_weight", max_deff = 2)
  expect_equal(w2, w[perm], tolerance = 1e-6)
})

test_that("grouped optimisation meets the limit within each group", {
  df <- hd
  df$grp <- factor(rep(c("A", "B"), length.out = nrow(df)))
  tg <- list(A = ht, B = ht)
  w <- svy_rake_optimize(df, tg, base_weight = "initial_weight", max_deff = 2, .by = grp)
  expect_true(all(is.finite(w) & w > 0))
  for (g in c("A", "B")) {
    i <- df$grp == g
    expect_equal(sum(w[i]), sum(i))
    expect_lte(stats_of(w[i])$deff, 2)
  }
})

test_that("an impossible limit is an error", {
  expect_error(
    svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 1.001),
    class = "surveyr_error_optimize"
  )
})

# --- internals --------------------------------------------------------------

test_that("legacy_trim matches survey::trimWeights(strict = FALSE)", {
  set.seed(8)
  w <- rlnorm(300, sdlog = 1)
  w <- w / mean(w)
  des <- survey::svydesign(ids = ~1, weights = ~w, data = data.frame(w = w))
  for (b in list(c(NA, 3), c(0.2, 3), c(0.3, 2))) {
    lo <- if (is.na(b[1])) min(w) else b[1]
    ref <- weights(survey::trimWeights(des, lower = lo, upper = b[2], strict = FALSE))
    expect_equal(surveyr:::legacy_trim(w, b[1], b[2]), as.numeric(ref))
  }
})

test_that("the fast raker matches svy_rake", {
  tg <- surveyr:::as_targets(ht)
  fr <- surveyr:::make_fast_raker(hd, tg, maxit = 100, epsilon = 1e-8)
  w0 <- svy_rake(hd, ht, base_weight = "initial_weight")
  expect_equal(fr(hd$initial_weight), w0, tolerance = 1e-5)
})
