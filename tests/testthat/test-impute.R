impute_df <- function() {
  set.seed(2)
  df <- survey_df
  df$region[sample(nrow(df), 150)] <- NA
  df$age_group[sample(nrow(df), 50)] <- NA
  df
}

test_that("svy_impute requires method and seed", {
  df <- impute_df()
  expect_error(svy_impute(df, "age_group", "region", seed = 1),
               class = "surveyr_error_missing_arg")
  expect_error(svy_impute(df, "age_group", "region", method = "rf"),
               class = "surveyr_error_missing_arg")
  expect_error(svy_impute(df, "age_group", "region", method = "rf", seed = 1.5),
               class = "surveyr_error_type")
})

test_that("svy_impute adds new columns and leaves the originals alone", {
  skip_if_not_installed("mice")
  skip_if_not_installed("ranger")
  df <- impute_df()
  out <- svy_impute(df, c("age_group", "sex_group"), "region", method = "rf", seed = 1)

  expect_identical(out[names(df)], df)          # nothing original changed
  expect_true("imp_region" %in% names(out))
  expect_false("imp_age_group" %in% names(out)) # only vars_to_keep are added
  expect_false(anyNA(out$imp_region))
  expect_s3_class(out$imp_region, "factor")
  ok <- !is.na(df$region)
  expect_equal(out$imp_region[ok], df$region[ok])
})

test_that("svy_impute supports a prefix and explicit names", {
  skip_if_not_installed("mice")
  skip_if_not_installed("ranger")
  df <- impute_df()
  out <- svy_impute(df, "sex_group", c("region", "age_group"), method = "rf", seed = 1,
                    pre_fix = "i_")
  expect_true(all(c("i_region", "i_age_group") %in% names(out)))

  out2 <- svy_impute(df, "sex_group", c("region", "age_group"), method = "rf", seed = 1,
                     new_names = c("REGION_IMP", "AGE_IMP"))
  expect_true(all(c("REGION_IMP", "AGE_IMP") %in% names(out2)))
  expect_equal(out2$REGION_IMP, out$i_region)

  expect_error(svy_impute(df, "sex_group", c("region", "age_group"), method = "rf",
                          seed = 1, new_names = "only_one"),
               class = "surveyr_error_value")
  expect_error(svy_impute(df, "sex_group", "region", method = "rf", seed = 1,
                          new_names = "WEIGHT"),
               class = "surveyr_error_value")
})

test_that("svy_impute is reproducible and restores the random stream", {
  skip_if_not_installed("mice")
  skip_if_not_installed("ranger")
  df <- impute_df()
  set.seed(99)
  before <- runif(1)
  set.seed(99)
  a <- svy_impute(df, "sex_group", "region", method = "rf", seed = 7)
  after <- runif(1)
  b <- svy_impute(df, "sex_group", "region", method = "rf", seed = 7)
  expect_equal(a$imp_region, b$imp_region)
  expect_equal(before, after)
})

test_that("svy_impute rejects character and labelled columns", {
  df <- impute_df()
  df$ch <- as.character(df$sex_group)
  expect_error(svy_impute(df, "ch", "region", method = "rf", seed = 1),
               class = "surveyr_error_type")
})

test_that("svy_mode and svy_unique", {
  expect_equal(svy_mode(c(1, 2, 2, 3, NA)), 2)
  expect_equal(svy_mode(c("b", "a", "b", "a")), "a")
  expect_true(is.na(svy_mode(c(NA_real_, NA_real_))))
  expect_message(svy_mode(c(1, NA), print_output = TRUE), "Missing cases: 1")
  expect_silent(svy_mode(c(1, NA)))

  expect_equal(svy_unique(c(3, 1, NA, 3, 2)), c(1, 2, 3))
  expect_equal(svy_unique(c(3, 1, NA, 3, 2), na_rm = FALSE), c(1, 2, 3, NA))
  expect_equal(svy_unique(c(3, 1, 3), sort = FALSE), c(3, 1))
})
