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

# --- 0.1.0.9002: the accelerated engine must not decide the outcome ---------

red <- make_redundant_fixture()
rd <- red$data
rt <- red$targets
# The arguments of the failing production call.
prod_args <- list(maxit = 1000L, epsilon = 1e-6, max_iter = 10L,
                  max_weight_start = 5, max_weight_min = 1.1, step = 0.1)
optimize_red <- function(...) {
  do.call(svy_rake_optimize,
          c(list(rd, rt, base_weight = "initial_weight"), utils::modifyList(prod_args, list(...))))
}
search <- function(data, targets, ctl, ...) {
  surveyr:::optimize_search(data, surveyr:::as_targets(targets), data$initial_weight, ctl,
                            max_iter = 10L, maxit = 1000L, epsilon = 1e-6, ...)
}
reference <- readRDS(test_path("fixtures", "optimize-0.1.0.9001.rds"))

test_that("overlapping targets make the calibration model matrix rank-deficient", {
  tg <- surveyr:::as_targets(rt)
  f <- surveyr:::make_fast_raker(rd, tg, maxit = 1000L, epsilon = 1e-6)
  expect_null(f(rd$initial_weight))
  expect_match(surveyr:::fast_raker_problem(f), "rank-deficient")

  # survey::calibrate() itself fails on these targets: the education margin
  # and the summed age-by-education margin differ by rounding only, which is
  # too much for its convergence test.
  des <- survey::svydesign(ids = ~1, weights = ~initial_weight, data = rd)
  mm <- stats::model.matrix(~ edu + age + sex + reg_age + age_edu, rd)
  expect_lt(qr(mm)$rank, ncol(mm))
  pop <- c(1, unlist(lapply(tg, function(t) t$prop[-1]))) * sum(rd$initial_weight)
  expect_error(suppressWarnings(
    survey::calibrate(des, ~ edu + age + sex + reg_age + age_edu,
                      population = stats::setNames(pop, colnames(mm)),
                      calfun = "raking", maxit = 50, epsilon = 1e-6)
  ))
})

test_that("overlapping targets: the standard rake works and the optimizer succeeds", {
  w0 <- svy_rake(rd, rt, base_weight = "initial_weight", maxit = 1000L, epsilon = 1e-6)
  expect_valid_weights(w0, nrow(rd))
  expect_gt(stats_of(w0)$deff, 2)

  w <- optimize_red(max_deff = 2)
  expect_valid_weights(w, nrow(rd))
  expect_lte(stats_of(w)$deff, 2)
  # every target variable is still in play: none was dropped
  comps <- svy_comps(rd, rt, weights = w)
  expect_setequal(unique(comps$variable), names(rt))
})

test_that("overlapping targets: the standard engine is used and recorded", {
  ctl <- surveyr:::check_optimize_args(2, NULL, NULL, 5, 1.1, 0.1)
  res <- search(rd, rt, ctl)
  cand <- res$candidates
  expect_identical(cand$engine[-1], rep("standard", nrow(cand) - 1))
  expect_true(all(cand$fallback[-1]))
  expect_match(cand$engine_note[nrow(cand)], "rank-deficient")
  expect_true(cand$feasible[nrow(cand)])
  # the reported statistics are those of the returned weights
  s <- stats_of(res$weights)
  expect_equal(cand$deff[nrow(cand)], s$deff)
  expect_equal(cand$wt_ratio[nrow(cand)], s$wt_ratio)
  expect_equal(cand$max_wt[nrow(cand)], max(res$weights))
})

test_that("overlapping targets: weight ratio only, both limits, min_weight", {
  w <- optimize_red(max_wt_ratio = 20)
  expect_valid_weights(w, nrow(rd))
  expect_lte(stats_of(w)$wt_ratio, 20)

  w <- optimize_red(max_deff = 1.8, max_wt_ratio = 25)
  expect_valid_weights(w, nrow(rd))
  expect_lte(stats_of(w)$deff, 1.8)
  expect_lte(stats_of(w)$wt_ratio, 25)

  w <- optimize_red(max_deff = 2, min_weight = 0.15)
  expect_valid_weights(w, nrow(rd))
  expect_gte(min(w), 0.15 - 1e-8)
  expect_lte(stats_of(w)$deff, 2)
})

test_that("overlapping targets: grouped optimisation and row order", {
  df <- rd
  df$grp <- factor(rep(c("A", "B"), length.out = nrow(df)))
  w <- svy_rake_optimize(df, list(A = rt, B = rt), base_weight = "initial_weight",
                         max_deff = 2, .by = grp, maxit = 1000L, epsilon = 1e-6,
                         max_weight_min = 1.1)
  for (g in c("A", "B")) {
    i <- df$grp == g
    expect_valid_weights(w[i], sum(i))
    expect_lte(stats_of(w[i])$deff, 2)
  }

  w1 <- optimize_red(max_deff = 2)
  set.seed(9)
  perm <- sample(nrow(rd))
  w2 <- svy_rake_optimize(rd[perm, ], rt, base_weight = "initial_weight", max_deff = 2,
                          maxit = 1000L, epsilon = 1e-6, max_weight_min = 1.1)
  expect_equal(w2, w1[perm], tolerance = 1e-6)
})

test_that("sparse categories: approximate weights within max_deff = 2", {
  sp <- make_sparse_fixture()
  expect_lt(min(table(sp$data$reg)), 15)
  w0 <- svy_rake(sp$data, sp$targets, base_weight = "initial_weight")
  expect_gt(stats_of(w0)$deff, 2)

  w <- svy_rake_optimize(sp$data, sp$targets, base_weight = "initial_weight", max_deff = 2)
  expect_valid_weights(w, nrow(sp$data))
  expect_lte(stats_of(w)$deff, 2)
  expect_gt(max_gap(sp$data, sp$targets, w), 0.01)
})

# A full-rank fixture on which the accelerated engine works, and its result.
sp <- make_sparse_fixture()
sp_ctl <- surveyr:::check_optimize_args(2, NULL, NULL, 5, 1.5, 0.1)
search_sp <- function() {
  surveyr:::optimize_search(sp$data, surveyr:::as_targets(sp$targets),
                            sp$data$initial_weight, sp_ctl,
                            max_iter = 10, maxit = 100, epsilon = 1e-8)
}
sp_fast <- search_sp()

test_that("the accelerated engine is used where it works", {
  cand <- sp_fast$candidates
  expect_identical(unique(cand$engine[-1]), "fast")
  expect_false(any(cand$fallback))
  expect_true(all(is.na(cand$engine_note)))
})

test_that("a failing accelerated engine falls back to standard raking", {
  local_mocked_bindings(make_fast_raker = failing_fast_raker(0L))
  res <- search_sp()
  cand <- res$candidates
  expect_true(all(cand$fallback[-1]))
  expect_identical(unique(cand$engine[-1]), "standard")
  expect_match(cand$engine_note[2], "simulated failure")
  expect_valid_weights(res$weights, nrow(sp$data))
  expect_lte(stats_of(res$weights)$deff, 2)
  # the standard engine reaches the same cap and the same weights
  expect_identical(cand$upper, sp_fast$candidates$upper)
  expect_equal(res$weights, sp_fast$weights, tolerance = 1e-5)
})

test_that("an accelerated-engine failure in a later pass falls back mid-candidate", {
  # Pass 1 of each cap reuses the plain rake, so each cap makes 9 calls. The
  # 13th call, the fourth re-rake of the second cap, fails.
  local_mocked_bindings(make_fast_raker = failing_fast_raker(12L))
  res <- search_sp()
  cand <- res$candidates
  expect_identical(cand$engine[2:4], c("fast", "fast+standard", "standard"))
  expect_identical(cand$fallback[2:4], c(FALSE, TRUE, TRUE))
  expect_true(all(cand$passes[-1] == 10L))
  expect_equal(res$weights, sp_fast$weights, tolerance = 1e-5)
})

test_that("results match 0.1.0.9001 where the accelerated engine worked", {
  expect_equal(svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 2),
               reference$deff2, tolerance = 1e-5)
  expect_equal(svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_wt_ratio = 15),
               reference$ratio15, tolerance = 1e-5)
  expect_equal(svy_rake_optimize(hd, ht, base_weight = "initial_weight",
                                 max_deff = 2.2, max_wt_ratio = 12),
               reference$both, tolerance = 1e-5)
  expect_equal(svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 2,
                                 min_weight = 0.2),
               reference$minw, tolerance = 1e-5)
})

test_that("a genuine failure on the grid is reported as a limits failure", {
  err <- expect_error(
    svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 1.001),
    class = "surveyr_error_optimize_limits"
  )
  expect_s3_class(err, "surveyr_error_optimize")
  expect_match(conditionMessage(err), "Lowest design effect reached")
  cand <- err$candidates
  expect_true(all(cand$rake_ok & !cand$feasible))
  expect_true(all(is.finite(cand$deff)))
})

test_that("a failure of both raking engines is a numerical failure, not a limits failure", {
  local_mocked_bindings(make_fast_raker = failing_fast_raker(0L))
  real_rake <- surveyr:::rake_block
  n_calls <- 0L
  local_mocked_bindings(rake_block = function(...) {
    n_calls <<- n_calls + 1L
    if (n_calls == 1L) return(real_rake(...)) # the plain rake
    cli::cli_abort("Raking did not converge.", class = "surveyr_error_converge")
  })
  err <- expect_error(
    svy_rake_optimize(hd, ht, base_weight = "initial_weight", max_deff = 2),
    class = "surveyr_error_optimize_numerical"
  )
  expect_s3_class(err, "surveyr_error_optimize")
  expect_match(conditionMessage(err), "No candidate weights could be produced")
  expect_no_match(conditionMessage(err), "Lowest design effect")
  cand <- err$candidates[-1, ]
  expect_true(all(!cand$rake_ok))
  expect_true(all(is.na(cand$deff)))
  expect_match(cand$reason, "standard raking failed")
  # every cap on the grid below the plain rake's largest weight was tried
  expect_equal(cand$upper, seq(5, 1.5, by = -0.1), tolerance = 1e-8)
})

test_that("the fast raker reports non-convergence instead of failing silently", {
  tg <- surveyr:::as_targets(ht)
  f <- surveyr:::make_fast_raker(hd, tg, maxit = 1L, epsilon = 1e-12)
  expect_null(f(hd$initial_weight))
  expect_match(surveyr:::fast_raker_problem(f), "did not converge")
  f <- surveyr:::make_fast_raker(hd, tg, maxit = 100L, epsilon = 1e-8)
  expect_false(is.null(f(hd$initial_weight)))
  expect_null(surveyr:::fast_raker_problem(f))
})

test_that("legacy trimming can leave weights above the cap; the actual weights are judged", {
  set.seed(8)
  w <- rlnorm(300, sdlog = 1)
  w <- w / mean(w)
  t <- surveyr:::legacy_trim(w, NA, 2)
  expect_equal(sum(t), sum(w))
  expect_gt(max(t), 2)
  expect_match(surveyr:::legacy_trim_problem(c(3, 4), NA, 2), "none can absorb")
})
