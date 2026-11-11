# --- svy_count / svy_counts ------------------------------------------------

test_that("svy_count counts and percentages", {
  out <- svy_count(survey_df, "region")
  expect_equal(out$n, as.numeric(table(survey_df$region)))
  expect_equal(sum(out$Freq), 100)
  expect_equal(levels(out$region), levels(survey_df$region))
})

test_that("svy_count sums a weight column given by name", {
  out <- svy_count(survey_df, "sex_group", wt = "WEIGHT")
  expect_equal(out$n, as.numeric(tapply(survey_df$WEIGHT, survey_df$sex_group, sum)))
  expect_error(svy_count(survey_df, "sex_group", wt = "nope"),
               class = "surveyr_error_missing_col")
})

test_that("svy_count keeps empty levels unless .drop = TRUE", {
  df <- survey_df
  df$age_group <- factor(df$age_group, levels = c(levels(df$age_group), "99+"))
  expect_equal(nrow(svy_count(df, "age_group")), 4)
  expect_equal(svy_count(df, "age_group")$n[4], 0)
  expect_equal(nrow(svy_count(df, "age_group", .drop = TRUE)), 3)
  expect_equal(nrow(svy_count(df, c("age_group", "sex_group"))), 8)
})

test_that("svy_count handles NA by na_rm", {
  df <- survey_df
  df$region[1:10] <- NA
  expect_equal(sum(svy_count(df, "region")$n), nrow(df) - 10)
  out <- svy_count(df, "region", na_rm = FALSE)
  expect_equal(nrow(out), 5)
  expect_true(is.na(out$region[5]))
  expect_equal(out$n[5], 10)
})

test_that("svy_count output can be used as a target", {
  df <- survey_df
  df$bw <- 1
  w <- svy_rake(df, list(region = svy_count(df, "region")), base_weight = "bw")
  expect_equal(w, rep(1, nrow(df)), tolerance = 1e-8)
})

test_that("svy_counts maps over sets and names them", {
  out <- svy_counts(survey_df, list("age_group", c("sex_group", "region")))
  expect_named(out, c("age_group", "sex_group_region"))
  out2 <- svy_counts(survey_df, list(a = "age_group"), wt = "WEIGHT")
  expect_named(out2, "a")
  expect_equal(sum(out2$a$n), sum(survey_df$WEIGHT))
  expect_error(svy_counts(survey_df, "age_group"), class = "surveyr_error_type")
})

# --- svy_collapse ----------------------------------------------------------

test_that("svy_collapse merges levels in data and targets", {
  out <- svy_collapse(survey_df, target_list, "age_group",
                      list("18-54" = c("18-30", "31-54")))
  expect_equal(levels(out$data$age_group), c("18-54", "55+"))
  expect_equal(sum(out$data$age_group == "18-54"),
               sum(survey_df$age_group %in% c("18-30", "31-54")))
  expect_equal(out$targets$age_group$Freq, c(30, 70))
  expect_identical(out$targets$sex_group, target_list$sex_group)

  df <- out$data
  df$bw <- 1
  expect_equal(nrow(svy_check(df, out$targets, base_weight = "bw")), 0)
})

test_that("svy_collapse validates the mapping", {
  expect_error(svy_collapse(survey_df, target_list, "age_group", list("x" = "nope")),
               class = "surveyr_error_value")
  expect_error(svy_collapse(survey_df, target_list, "age_group",
                            list(a = "18-30", b = "18-30")),
               class = "surveyr_error_value")
  expect_error(svy_collapse(survey_df, target_list, "age_group", list("18-30")),
               class = "surveyr_error_type")
  expect_error(svy_collapse(survey_df, target_list, "nope", list(a = "x")),
               class = "surveyr_error_targets")
})

# --- svy_reproportion_targets ----------------------------------------------

test_that("svy_reproportion_targets adds the missing level to data and targets", {
  df <- survey_df
  df$region[1:100] <- NA
  out <- svy_reproportion_targets(df, target_list)

  expect_false(anyNA(out$data$region))
  expect_equal(sum(out$data$region == "Missing"), 100)
  tg <- out$targets$region
  expect_equal(tg$Freq[tg$region == "Missing"], 5)
  expect_equal(sum(tg$Freq), 100)
  expect_equal(tg$Freq[1], 18 * 0.95)

  # unaffected variables are untouched
  expect_identical(out$targets$age_group, target_list$age_group)

  # and the result rakes
  d <- out$data
  d$bw <- 1
  w <- svy_rake(d, out$targets, base_weight = "bw")
  expect_equal(sum(w[d$region == "Missing"]) / sum(w), 0.05, tolerance = 1e-6)
})

test_that("svy_reproportion_targets refuses an existing level name", {
  df <- survey_df
  df$region[1] <- NA
  expect_error(svy_reproportion_targets(df, target_list, missing_level = "South"),
               class = "surveyr_error_value")
})

# --- svy_create_joint_var --------------------------------------------------

test_that("svy_create_joint_var builds every combination, first varying fastest", {
  j <- svy_create_joint_var(survey_df, c("age_group", "sex_group"))
  expect_s3_class(j, "factor")
  expect_equal(levels(j), c("18-30/male", "31-54/male", "55+/male",
                            "18-30/female", "31-54/female", "55+/female"))
  expect_equal(as.character(j[1]),
               paste(survey_df$age_group[1], survey_df$sex_group[1], sep = "/"))
})

test_that("svy_create_joint_var propagates NA and validates input", {
  df <- survey_df
  df$age_group[1] <- NA
  expect_true(is.na(svy_create_joint_var(df, c("age_group", "sex_group"))[1]))
  expect_error(svy_create_joint_var(df, "age_group"), class = "surveyr_error_value")
  df$ch <- "a"
  expect_error(svy_create_joint_var(df, c("age_group", "ch")), class = "surveyr_error_type")
})
