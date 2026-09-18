test_that("rescale has no default and must be supplied", {
  w <- survey_df$WEIGHT
  expect_error(svy_trim(w, 0.01, 0.99), class = "surveyr_error_missing_arg")
  expect_error(svy_trim(w, 0.01, 0.99, rescale = NA), class = "surveyr_error_type")
  expect_error(svy_trim(w, 0.01, 0.99, rescale = "yes"), class = "surveyr_error_type")
})

test_that("at least one trimming rule is required", {
  expect_error(svy_trim(survey_df$WEIGHT, rescale = FALSE),
               class = "surveyr_error_missing_arg")
})

test_that("svy_trim takes a vector and returns one of the same length", {
  w <- survey_df$WEIGHT
  out <- svy_trim(w, 0.01, 0.99, rescale = FALSE)
  expect_type(out, "double")
  expect_length(out, length(w))
})

test_that("rescale = FALSE holds the caps exactly", {
  w <- survey_df$WEIGHT
  q <- unname(quantile(w, c(0.01, 0.99)))
  out <- svy_trim(w, 0.01, 0.99, rescale = FALSE)
  expect_gte(min(out), q[1] - 1e-9)
  expect_lte(max(out), q[2] + 1e-9)
})

test_that("rescale = TRUE preserves the total", {
  w <- survey_df$WEIGHT
  out <- svy_trim(w, 0.01, 0.99, rescale = TRUE)
  expect_equal(sum(out), sum(w), tolerance = 1e-8)
})

test_that("one-sided trimming leaves the other side alone", {
  w <- survey_df$WEIGHT
  hi <- svy_trim(w, upper_quantile = 0.95, rescale = FALSE)
  expect_equal(min(hi), min(w))
  expect_lt(max(hi), max(w))

  lo <- svy_trim(w, lower_quantile = 0.05, rescale = FALSE)
  expect_equal(max(lo), max(w))
  expect_gt(min(lo), min(w))
})

test_that("absolute caps work and the tighter rule wins", {
  w <- survey_df$WEIGHT
  out <- svy_trim(w, min_weight = 40, max_weight = 55, rescale = FALSE)
  expect_gte(min(out), 40)
  expect_lte(max(out), 55)

  pts <- svy_trim_points(w, 0.01, 0.99, max_weight = 55)
  expect_equal(pts$upper, 55)
  expect_equal(pts$upper_rule, "max_weight")
  expect_equal(pts$lower_rule, "quantile(0.01)")
})

test_that("invalid quantiles and caps are rejected", {
  w <- survey_df$WEIGHT
  expect_error(svy_trim(w, 0.99, 0.01, rescale = FALSE), class = "surveyr_error_value")
  expect_error(svy_trim(w, -0.1, 0.99, rescale = FALSE), class = "surveyr_error_value")
  expect_error(svy_trim(w, 0.01, 1.5, rescale = FALSE), class = "surveyr_error_value")
  expect_error(svy_trim(w, min_weight = 60, max_weight = 40, rescale = FALSE),
               class = "surveyr_error_value")
})

test_that("weights are validated", {
  expect_error(svy_trim(c("a", "b"), 0.01, 0.99, rescale = FALSE),
               class = "surveyr_error_type")
  expect_error(svy_trim(c(1, NA, 3), 0.01, 0.99, rescale = FALSE),
               class = "surveyr_error_missing")
  expect_error(svy_trim(c(1, -1, 3), 0.01, 0.99, rescale = FALSE),
               class = "surveyr_error_value")
})

test_that("grouped trimming works within group", {
  w <- survey_df$WEIGHT
  set.seed(3)
  g <- sample(c("A", "B"), length(w), TRUE)

  out <- svy_trim(w, 0.05, 0.95, rescale = TRUE, .by = g)
  expect_length(out, length(w))
  for (s in c("A", "B")) {
    expect_equal(sum(out[g == s]), sum(w[g == s]), tolerance = 1e-8)
  }

  # cut points differ by group and are reported per group
  pts <- svy_trim_points(w, 0.05, 0.95, .by = g)
  expect_equal(nrow(pts), 2)
  expect_setequal(pts$group, c("A", "B"))
})

test_that("grouped trimming preserves order", {
  w <- survey_df$WEIGHT
  set.seed(4)
  g <- sample(c("A", "B", "C"), length(w), TRUE)
  out <- svy_trim(w, 0.05, 0.95, rescale = FALSE, .by = g)

  perm <- sample(length(w))
  out_shuffled <- svy_trim(w[perm], 0.05, 0.95, rescale = FALSE, .by = g[perm])
  expect_equal(out_shuffled, out[perm], tolerance = 1e-10)
})

test_that(".by must match the length of weights", {
  expect_error(svy_trim(survey_df$WEIGHT, 0.01, 0.99, rescale = FALSE, .by = c("A", "B")),
               class = "surveyr_error_value")
})
