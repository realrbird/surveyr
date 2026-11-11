check_df <- function() {
  df <- survey_df
  df$bw <- 1
  df
}

test_that("clean data passes", {
  res <- svy_check(check_df(), target_list, base_weight = "bw")
  expect_s3_class(res, "surveyr_check")
  expect_equal(nrow(res), 0)
  expect_true(attr(res, "ok"))
})

test_that("base_weight is required", {
  expect_error(svy_check(check_df(), target_list), class = "surveyr_error_missing_arg")
})

test_that("a bad base_weight is reported", {
  res <- svy_check(check_df(), target_list, base_weight = "nope")
  expect_true(any(res$severity == "error"))
  expect_false(attr(res, "ok"))
})

test_that("unmatched levels are reported, not thrown", {
  bad <- check_df()
  levels(bad$region)[1] <- "NE"
  res <- svy_check(bad, target_list, base_weight = "bw")
  expect_gt(nrow(res), 0)
  expect_true(any(res$severity == "error"))
  expect_false(attr(res, "ok"))
})

test_that("missing values are reported", {
  bad <- check_df()
  bad$region[1] <- NA
  res <- svy_check(bad, target_list, base_weight = "bw")
  expect_true(any(grepl("missing", res$message)))
})

test_that("an empty factor level is an error", {
  bad <- check_df()
  bad$sex_group <- factor(bad$sex_group, levels = c("male", "female", "refused"))
  res <- svy_check(bad, list(sex_group = c(male = 49, female = 51)), base_weight = "bw")
  expect_true(any(res$severity == "error" & grepl("0 cases", res$message)))

  # even when the empty level has a target
  res2 <- svy_check(bad, list(sex_group = c(male = 49, female = 50, refused = 1)),
                    base_weight = "bw")
  expect_true(any(res2$severity == "error" & grepl("0 cases", res2$message)))
})

test_that("non-factor target variables are errors", {
  bad <- check_df()
  bad$sex_group <- as.character(bad$sex_group)
  res <- svy_check(bad, target_list, base_weight = "bw")
  expect_true(any(res$severity == "error" & grepl("must be a factor", res$message)))

  bad$sex_group <- structure(as.integer(survey_df$sex_group),
                             labels = c(male = 1L, female = 2L),
                             class = c("haven_labelled", "vctrs_vctr", "integer"))
  res <- svy_check(bad, target_list, base_weight = "bw")
  expect_true(any(grepl("labelled", res$message)))
})

test_that("zero targets are errors", {
  res <- svy_check(check_df(), list(sex_group = c(male = 0, female = 100)),
                   base_weight = "bw")
  expect_true(any(res$severity == "error" & grepl("zero", res$message)))
})

test_that("thin cells are a warning, not an error", {
  df <- rbind(
    survey_df[survey_df$age_group != "18-30", ],
    survey_df[survey_df$age_group == "18-30", ][1:3, ]
  )
  df$bw <- 1
  res <- svy_check(df, target_list, base_weight = "bw", min_cell = 10)
  expect_true(any(res$severity == "warning"))
  expect_true(all(res$severity[grepl("fewer than", res$message)] == "warning"))
  expect_true(attr(res, "ok"))
})

test_that("grouped checking reports per group", {
  set.seed(9)
  df <- check_df()
  df$state <- factor(sample(c("CA", "TX"), nrow(df), TRUE))
  tg <- list(
    CA = list(sex_group = c(male = 49, female = 51)),
    TX = list(sex_group = c(male = 50, female = 50))
  )
  expect_equal(nrow(svy_check(df, tg, base_weight = "bw", .by = state)), 0)

  tg_bad <- tg
  tg_bad$TX <- list(sex_group = c(male = 50, other = 50))
  res <- svy_check(df, tg_bad, base_weight = "bw", .by = state)
  expect_true(any(res$group == "TX", na.rm = TRUE))
})

test_that("the print method runs", {
  expect_snapshot(print(svy_check(check_df(), target_list, base_weight = "bw")))
  bad <- check_df()
  bad$region[1] <- NA
  expect_snapshot(print(svy_check(bad, target_list, base_weight = "bw")))
})
