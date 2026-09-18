test_that("svy_normalize scales to the sample size", {
  w <- c(2, 4, 6, 8)
  expect_equal(sum(svy_normalize(w)), length(w))
  expect_equal(svy_normalize(w), w / sum(w) * length(w))
  # already-normalized weights are left alone
  expect_equal(svy_normalize(rep(1, 10)), rep(1, 10))
})

test_that("svy_normalize works within groups", {
  w <- c(2, 4, 6, 8)
  g <- c("A", "A", "B", "B")
  out <- svy_normalize(w, .by = g)
  expect_equal(as.numeric(tapply(out, g, sum)), c(2, 2))
  expect_equal(sum(out), length(w))
})

test_that("svy_project scales to a population", {
  w <- c(1, 1, 1, 1)
  expect_equal(sum(svy_project(w, 1000)), 1000)
  # relative weights are preserved
  w2 <- c(1, 2, 3, 4)
  expect_equal(svy_project(w2, 100) / sum(svy_project(w2, 100)), w2 / sum(w2))
})

test_that("svy_project projects each group to its own population", {
  w <- rep(1, 6)
  g <- c("A", "A", "A", "B", "B", "C")
  p <- c(A = 600, B = 400, C = 200)
  out <- svy_project(w, p, .by = g)
  expect_equal(as.numeric(tapply(out, g, sum)), c(600, 400, 200))
  expect_equal(sum(out), 1200)
})

test_that("svy_project accepts a list of populations", {
  w <- rep(1, 4)
  g <- c("A", "A", "B", "B")
  expect_equal(
    svy_project(w, list(A = 100, B = 200), .by = g),
    svy_project(w, c(A = 100, B = 200), .by = g)
  )
})

test_that("every group must have a population", {
  w <- rep(1, 4)
  g <- c("A", "A", "B", "B")
  expect_error(svy_project(w, c(A = 100), .by = g), class = "surveyr_error_value")
  expect_error(svy_project(w, c(100, 200), .by = g), class = "surveyr_error_value")
  expect_error(svy_project(w, c(A = 100, B = 0), .by = g), class = "surveyr_error_value")
  expect_error(svy_project(w, c(A = 100, B = -5), .by = g), class = "surveyr_error_value")
})

test_that("a multi-element population without .by is rejected with a hint", {
  expect_error(svy_project(rep(1, 4), c(A = 100, B = 200)), class = "surveyr_error_value")
})

test_that("extra populations warn", {
  w <- rep(1, 4)
  g <- c("A", "A", "B", "B")
  expect_warning(svy_project(w, c(A = 100, B = 200, Z = 300), .by = g),
                 class = "surveyr_warning_population")
})

test_that("population is required", {
  expect_error(svy_project(rep(1, 4)), class = "surveyr_error_missing_arg")
})

test_that("scaling preserves order", {
  set.seed(5)
  w <- runif(200, 0.5, 2)
  g <- sample(c("A", "B", "C"), 200, TRUE)
  p <- c(A = 1000, B = 2000, C = 3000)

  out <- svy_project(w, p, .by = g)
  perm <- sample(200)
  out_shuffled <- svy_project(w[perm], p, .by = g[perm])
  expect_equal(out_shuffled, out[perm], tolerance = 1e-12)

  nout <- svy_normalize(w, .by = g)
  expect_equal(svy_normalize(w[perm], .by = g[perm]), nout[perm], tolerance = 1e-12)
})


test_that("the group-wise workflow yields a weight valid at any aggregation", {
  set.seed(21)
  df <- survey_df
  df$BASE_WT <- 1
  df$state <- factor(sample(c("CA", "TX"), nrow(df), TRUE, c(0.6, 0.4)))

  tg <- list(
    CA = list(age_group = c("18-30" = 25, "31-54" = 40, "55+" = 35)),
    TX = list(age_group = c("18-30" = 30, "31-54" = 40, "55+" = 30))
  )
  pops <- c(CA = 39e6, TX = 30e6)

  rake_wt  <- svy_rake(df, tg, base_weight = "BASE_WT", .by = state)
  final_wt <- svy_project(rake_wt, pops, .by = df$state)

  # each group hits its population
  expect_equal(as.numeric(tapply(final_wt, df$state, sum))[order(c("CA", "TX"))],
               as.numeric(pops), tolerance = 1e-6)

  # total is the sum of populations
  expect_equal(sum(final_wt), sum(pops), tolerance = 1e-6)

  # within a group, targets still hold
  for (s in names(tg)) {
    i <- df$state == s
    got <- tapply(final_wt[i], droplevels(df$age_group[i]), sum) / sum(final_wt[i]) * 100
    expect_equal(as.numeric(got), as.numeric(tg[[s]]$age_group[names(got)]),
                 tolerance = 1e-6)
  }

  # across groups, the distribution is the population-weighted blend
  blend <- sapply(levels(df$age_group), function(l) sum(final_wt[df$age_group == l]))
  blend <- blend / sum(final_wt) * 100
  expected <- (tg$CA$age_group * pops[["CA"]] + tg$TX$age_group * pops[["TX"]]) / sum(pops)
  expect_equal(as.numeric(blend), as.numeric(expected), tolerance = 1e-6)
})
