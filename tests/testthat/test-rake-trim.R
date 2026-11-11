rt_df <- function() {
  df <- survey_df
  df$bw <- df$WEIGHT
  df
}

test_that("svy_rake_trim requires base_weight and a trim rule", {
  df <- rt_df()
  expect_error(svy_rake_trim(df, target_list, max_weight = 2),
               class = "surveyr_error_missing_arg")
  expect_error(svy_rake_trim(df, target_list, base_weight = "bw"),
               class = "surveyr_error_missing_arg")
  expect_error(svy_rake_trim(df, target_list, base_weight = 1, max_weight = 2),
               class = "surveyr_error_type")
})

test_that("svy_rake_trim hits targets and respects the caps", {
  df <- rt_df()
  w <- svy_rake_trim(df, target_list, base_weight = "bw",
                     min_weight = 0.75, max_weight = 1.25)
  expect_length(w, nrow(df))
  expect_equal(sum(w), nrow(df))
  expect_gte(min(w), 0.75 * (1 - 1e-4))
  expect_lte(max(w), 1.25 * (1 + 1e-4))
  cp <- svy_comps(df, target_list, weights = w)
  expect_lt(max(abs(cp$target_wt_diff)), 1e-5)
})

test_that("quantile caps are fixed from the first rake", {
  df <- rt_df()
  w0 <- svy_rake(df, target_list, base_weight = "bw")
  q <- unname(quantile(w0, c(0.05, 0.95)))
  w <- svy_rake_trim(df, target_list, base_weight = "bw",
                     lower_quantile = 0.05, upper_quantile = 0.95)
  expect_gte(min(w), q[1] * (1 - 1e-4))
  expect_lte(max(w), q[2] * (1 + 1e-4))
})

test_that("impossible caps are an error", {
  expect_error(
    svy_rake_trim(rt_df(), target_list, base_weight = "bw", max_weight = 1.01),
    class = "surveyr_error_converge"
  )
})

test_that("svy_rake_trim works by group and preserves order", {
  set.seed(12)
  df <- rt_df()
  df$state <- factor(sample(c("CA", "TX"), nrow(df), TRUE))
  tg <- list(
    CA = list(age_group = c("18-30" = 25, "31-54" = 40, "55+" = 35)),
    TX = list(age_group = c("18-30" = 30, "31-54" = 40, "55+" = 30))
  )
  w <- svy_rake_trim(df, tg, base_weight = "bw", max_weight = 3.5, .by = state)
  expect_false(anyNA(w))
  expect_lte(max(w), 3.5 * (1 + 1e-4))

  perm <- sample(nrow(df))
  w2 <- svy_rake_trim(df[perm, ], tg, base_weight = "bw", max_weight = 3.5, .by = state)
  expect_equal(w2, w[perm], tolerance = 1e-8)
})

test_that("svy_rake_optimize needs a constraint", {
  expect_error(svy_rake_optimize(rt_df(), target_list, base_weight = "bw"),
               class = "surveyr_error_missing_arg")
  expect_error(svy_rake_optimize(rt_df(), target_list, base_weight = "bw", max_deff = 0.5),
               class = "surveyr_error_value")
})

test_that("svy_rake_optimize returns plain raking when it already passes", {
  df <- rt_df()
  w0 <- svy_rake(df, target_list, base_weight = "bw")
  w <- svy_rake_optimize(df, target_list, base_weight = "bw", max_deff = 5)
  expect_equal(w, w0)
})

test_that("svy_rake_optimize meets a binding constraint and still hits targets", {
  df <- rt_df()
  w0 <- svy_rake(df, target_list, base_weight = "bw")
  limit <- 0.85 * max(w0) / min(w0)
  w <- svy_rake_optimize(df, target_list, base_weight = "bw", max_wt_ratio = limit)
  expect_lte(max(w) / min(w), limit)
  cp <- svy_comps(df, target_list, weights = w)
  expect_lt(max(abs(cp$target_wt_diff)), 1e-5)
})

test_that("svy_rake_optimize errors when the constraint cannot be met", {
  expect_error(
    svy_rake_optimize(rt_df(), target_list, base_weight = "bw", max_deff = 1),
    class = "surveyr_error_optimize"
  )
})
