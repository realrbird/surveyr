test_that("clean data passes", {
  res <- svy_check(survey_df, target_list)
  expect_s3_class(res, "surveyr_check")
  expect_equal(nrow(res), 0)
  expect_true(attr(res, "ok"))
})

test_that("unmatched levels are reported, not thrown", {
  bad <- survey_df
  levels(bad$region)[1] <- "NE"
  res <- svy_check(bad, target_list)
  expect_gt(nrow(res), 0)
  expect_true(any(res$severity == "error"))
  expect_false(attr(res, "ok"))
})

test_that("missing values are reported", {
  bad <- survey_df
  bad$region[1] <- NA
  res <- svy_check(bad, target_list)
  expect_true(any(grepl("missing", res$message)))
})

test_that("thin cells are a warning, not an error", {
  df <- rbind(
    survey_df[survey_df$age_group != "18-30", ],
    survey_df[survey_df$age_group == "18-30", ][1:3, ]
  )
  res <- svy_check(df, target_list, min_cell = 10)
  expect_true(any(res$severity == "warning"))
  expect_true(all(res$severity[grepl("fewer than", res$message)] == "warning"))
})

test_that("base_weight is checked when supplied", {
  res <- svy_check(survey_df, target_list, base_weight = "nope")
  expect_true(any(res$severity == "error"))
})

test_that("grouped checking reports per group", {
  set.seed(9)
  df <- survey_df
  df$state <- factor(sample(c("CA", "TX"), nrow(df), TRUE))
  tg <- list(
    CA = list(sex_group = c(male = 49, female = 51)),
    TX = list(sex_group = c(male = 50, female = 50))
  )
  expect_equal(nrow(svy_check(df, tg, .by = state)), 0)

  tg_bad <- tg
  tg_bad$TX <- list(sex_group = c(male = 50, other = 50))
  res <- svy_check(df, tg_bad, .by = state)
  expect_true(any(res$group == "TX", na.rm = TRUE))
})
