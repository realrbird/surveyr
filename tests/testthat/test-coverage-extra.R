# Extra tests for input validation and printing, added to raise coverage of
# exported functions. They only check existing behaviour.

df_bw <- function() {
  df <- survey_df
  df$bw <- 1
  df
}

# --- svy_check() ------------------------------------------------------------

test_that("svy_check() reports thin cells as warnings", {
  res <- svy_check(df_bw(), target_list, base_weight = "bw", min_cell = 500)
  expect_true(any(res$severity == "warning"))
  expect_true(attr(res, "ok"))
})

test_that("svy_check() reports targets it cannot read", {
  res <- svy_check(df_bw(), list(region = "not a target"), base_weight = "bw")
  expect_true(any(res$severity == "error"))
  expect_false(attr(res, "ok"))
})

test_that("svy_check() reports grouped targets that do not match the groups", {
  tg <- list(Northeast = target_list[c("age_group", "sex_group")])
  res <- svy_check(df_bw(), tg, base_weight = "bw", .by = region)
  expect_false(attr(res, "ok"))
})

test_that("svy_check() reports a bad target in one group", {
  regions <- levels(survey_df$region)
  tg <- setNames(lapply(regions, function(r)
    target_list[c("age_group", "sex_group")]), regions)
  tg$West <- list(age_group = "bad")
  res <- svy_check(df_bw(), tg, base_weight = "bw", .by = region)
  expect_true(any(res$group == "West" & res$severity == "error"))
})

test_that("svy_check() reports grouped thin cells", {
  regions <- levels(survey_df$region)
  tg <- setNames(lapply(regions, function(r)
    target_list[c("age_group", "sex_group")]), regions)
  res <- svy_check(df_bw(), tg, base_weight = "bw", .by = region,
                   min_cell = 300)
  expect_true(any(res$severity == "warning"))
})

test_that("svy_check() prints errors and warnings", {
  bad <- df_bw()
  bad$region[1:3] <- NA
  res <- svy_check(bad, target_list, base_weight = "bw", min_cell = 500)
  expect_true(any(res$severity == "error"))
  expect_true(any(res$severity == "warning"))
  expect_no_error(cli::cli_fmt(print(res)))

  ok_warn <- svy_check(df_bw(), target_list, base_weight = "bw", min_cell = 500)
  expect_no_error(cli::cli_fmt(print(ok_warn)))
})

# --- svy_normalize() and svy_project() --------------------------------------

test_that("svy_normalize() and svy_project() reject zero totals", {
  expect_error(svy_normalize(c(0, 0)), class = "surveyr_error_value")
  expect_error(svy_normalize(c(0, 0, 1), .by = c("a", "a", "b")),
               class = "surveyr_error_value")
  expect_error(svy_project(c(0, 0), 100), class = "surveyr_error_value")
  expect_error(svy_project(c(0, 0, 1), c(a = 10, b = 10), .by = c("a", "a", "b")),
               class = "surveyr_error_value")
})

test_that("a bad .by vector is rejected", {
  expect_error(svy_normalize(c(1, 2), .by = "a"), class = "surveyr_error_value")
  expect_error(svy_normalize(c(1, 2), .by = c("a", NA)),
               class = "surveyr_error_missing")
})

test_that("svy_project() rejects a non-numeric population", {
  expect_error(svy_project(c(1, 1), c(a = "10", b = "10"), .by = c("a", "b")),
               class = "surveyr_error_type")
})

# --- svy_rake_trim() --------------------------------------------------------

test_that("svy_rake_trim() validates max_iter and tol", {
  expect_error(svy_rake_trim(df_bw(), target_list, base_weight = "bw",
                             max_weight = 2, max_iter = 0),
               class = "surveyr_error_value")
  expect_error(svy_rake_trim(df_bw(), target_list, base_weight = "bw",
                             max_weight = 2, tol = -1),
               class = "surveyr_error_value")
})

test_that("svy_rake_trim() rejects a lower cap above the upper cap", {
  expect_error(svy_rake_trim(df_bw(), target_list, base_weight = "bw",
                             min_weight = 2, max_weight = 1),
               class = "surveyr_error_value")
})

# --- svy_impute() -----------------------------------------------------------

test_that("svy_impute() validates its arguments", {
  df <- survey_df
  expect_error(svy_impute(df, "age_group", "region", method = 1, seed = 1),
               class = "surveyr_error_type")
  expect_error(svy_impute(df, "age_group", "region", method = "pmm", seed = 1,
                          pre_fix = NA_character_),
               class = "surveyr_error_type")
  expect_error(svy_impute(df, "age_group", c("region", "sex_group"),
                          method = "pmm", seed = 1,
                          new_names = c("x", "x")),
               class = "surveyr_error_value")
})
