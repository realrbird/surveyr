test_that("base_weight is required and must name a column", {
  df <- survey_df
  expect_error(svy_rake(df, target_list), class = "surveyr_error_missing_arg")
  expect_error(svy_rake(df, target_list, base_weight = 1), class = "surveyr_error_type")
  expect_error(svy_rake(df, target_list, base_weight = "nope"), class = "surveyr_error_missing_col")
})

test_that("base weight column must be usable", {
  df <- survey_df
  df$bw <- 1
  df$bw[5] <- NA
  expect_error(svy_rake(df, target_list, base_weight = "bw"), class = "surveyr_error_missing")

  df$bw <- 1
  df$bw[5] <- 0
  expect_error(svy_rake(df, target_list, base_weight = "bw"), class = "surveyr_error_value")

  df$bw <- "a"
  expect_error(svy_rake(df, target_list, base_weight = "bw"), class = "surveyr_error_type")
})

test_that("ungrouped raking returns a vector that hits the targets", {
  df <- survey_df
  df$bw <- 1
  w <- svy_rake(df, target_list, base_weight = "bw")

  expect_type(w, "double")
  expect_null(dim(w))
  expect_length(w, nrow(df))
  expect_equal(sum(w), nrow(df))

  for (v in names(target_list)) {
    got <- as.numeric(tapply(w, df[[v]], sum) / sum(w) * 100)
    expect_equal(got, target_list[[v]]$Freq, tolerance = 1e-6)
  }
})

test_that("raking respects a non-constant base weight", {
  df <- survey_df
  w <- svy_rake(df, target_list, base_weight = "WEIGHT")
  expect_equal(sum(w), nrow(df))
  # weights should still track the base weight to some degree
  expect_gt(cor(w, df$WEIGHT), 0.5)
})

test_that("target forms are interchangeable", {
  df <- survey_df
  df$bw <- 1
  w_freq <- svy_rake(df, target_list, base_weight = "bw")

  tg_vec <- list(
    age_group = c("18-30" = 10, "31-54" = 20, "55+" = 70),
    sex_group = c(male = 49, female = 51),
    region    = c(Northeast = 18, Midwest = 22, South = 38, West = 22)
  )
  expect_equal(svy_rake(df, tg_vec, base_weight = "bw"), w_freq, tolerance = 1e-10)

  tg_count <- lapply(target_list, function(d) d[, c(1, 2)])
  expect_equal(svy_rake(df, tg_count, base_weight = "bw"), w_freq, tolerance = 1e-10)

  tg_prop <- lapply(names(target_list), function(v) {
    d <- target_list[[v]]
    tibble::tibble(level = as.character(d[[v]]), prop = d$Freq / 100)
  })
  names(tg_prop) <- names(target_list)
  expect_equal(svy_rake(df, tg_prop, base_weight = "bw"), w_freq, tolerance = 1e-10)
})

test_that("bad targets are rejected", {
  df <- survey_df
  df$bw <- 1
  expect_error(svy_rake(df, list(), base_weight = "bw"))
  expect_error(svy_rake(df, list(tibble::tibble(a = 1)), base_weight = "bw"), class = "surveyr_error_targets")

  # a level in the data with no target
  bad <- target_list
  bad$region <- bad$region[1:3, ]
  expect_error(svy_rake(df, bad, base_weight = "bw"), class = "surveyr_error_rake")

  # a target variable missing from the data
  bad2 <- target_list
  names(bad2)[1] <- "not_a_column"
  expect_error(svy_rake(df, bad2, base_weight = "bw"), class = "surveyr_error_rake")
})

test_that("NA in a target variable is rejected", {
  df <- survey_df
  df$bw <- 1
  df$region[1] <- NA
  expect_error(svy_rake(df, target_list, base_weight = "bw"), class = "surveyr_error_rake")
})


# --- grouping --------------------------------------------------------------

make_grouped <- function() {
  set.seed(101)
  df <- survey_df
  df$bw <- 1
  df$state <- factor(sample(c("CA", "TX", "NY"), nrow(df), TRUE))
  tg <- list(
    CA = list(age_group = c("18-30" = 25, "31-54" = 40, "55+" = 35), sex_group = c(male = 49, female = 51)),
    TX = list(age_group = c("18-30" = 30, "31-54" = 40, "55+" = 30), sex_group = c(male = 50, female = 50)),
    NY = list(age_group = c("18-30" = 20, "31-54" = 35, "55+" = 45), sex_group = c(male = 48, female = 52))
  )
  list(df = df, tg = tg)
}

test_that("grouped raking hits each group's own targets", {
  g <- make_grouped()
  w <- svy_rake(g$df, g$tg, base_weight = "bw", .by = state)

  expect_length(w, nrow(g$df))
  expect_false(anyNA(w))
  expect_equal(sum(w), nrow(g$df))

  for (s in names(g$tg)) {
    i <- g$df$state == s
    expect_equal(sum(w[i]), sum(i))
    for (v in names(g$tg[[s]])) {
      got <- tapply(w[i], droplevels(g$df[[v]][i]), sum) / sum(w[i]) * 100
      expect_equal(as.numeric(got), as.numeric(g$tg[[s]][[v]][names(got)]), tolerance = 1e-5)
    }
  }
})

test_that("grouped raking preserves row order", {
  g <- make_grouped()
  w <- svy_rake(g$df, g$tg, base_weight = "bw", .by = state)

  set.seed(7)
  perm <- sample(nrow(g$df))
  w_shuffled <- svy_rake(g$df[perm, ], g$tg, base_weight = "bw", .by = state)

  expect_equal(w_shuffled, w[perm], tolerance = 1e-10)
})

test_that("every group must have targets", {
  g <- make_grouped()
  expect_error(
    svy_rake(g$df, g$tg[c("CA", "TX")], base_weight = "bw", .by = state),
    class = "surveyr_error_targets"
  )
})

test_that("extra target groups warn but do not stop", {
  g <- make_grouped()
  tg <- g$tg
  tg$ZZ <- tg$CA
  expect_warning(
    svy_rake(g$df, tg, base_weight = "bw", .by = state),
    class = "surveyr_warning_targets"
  )
})

test_that("grouped targets without .by is an error, and vice versa", {
  g <- make_grouped()
  expect_error(svy_rake(g$df, g$tg, base_weight = "bw"), class = "surveyr_error_targets")
  expect_error(svy_rake(g$df, target_list, base_weight = "bw", .by = state),
               class = "surveyr_error_targets")
})

test_that("NA in a grouping column is rejected", {
  g <- make_grouped()
  g$df$state[1] <- NA
  expect_error(svy_rake(g$df, g$tg, base_weight = "bw", .by = state),
               class = "surveyr_error_missing")
})

test_that("multi-column .by builds keys joined with |", {
  g <- make_grouped()
  g$df$wave <- rep(c(1, 2), length.out = nrow(g$df))
  tg <- list()
  for (s in c("CA", "TX", "NY")) {
    for (wv in 1:2) tg[[paste0(s, "|", wv)]] <- g$tg[[s]]
  }
  w <- svy_rake(g$df, tg, base_weight = "bw", .by = c(state, wave))
  expect_length(w, nrow(g$df))
  expect_false(anyNA(w))
  expect_equal(sum(w), nrow(g$df))
})


# --- validation rules ------------------------------------------------------

test_that("a target of zero is rejected", {
  df <- survey_df
  df$bw <- 1
  expect_error(
    svy_rake(df, list(sex_group = c(male = 0, female = 100)), base_weight = "bw"),
    class = "surveyr_error_targets"
  )
})

test_that("an empty factor level is rejected, with or without a target", {
  df <- survey_df
  df$bw <- 1
  df$sex_group <- factor(df$sex_group, levels = c("male", "female", "refused"))
  expect_error(
    svy_rake(df, list(sex_group = c(male = 49, female = 51)), base_weight = "bw"),
    "0 cases", class = "surveyr_error_rake"
  )
  expect_error(
    svy_rake(df, list(sex_group = c(male = 49, female = 50, refused = 1)), base_weight = "bw"),
    "0 cases", class = "surveyr_error_rake"
  )
})

test_that("target variables must be factors", {
  df <- survey_df
  df$bw <- 1
  df$sex_group <- as.character(df$sex_group)
  expect_error(svy_rake(df, target_list, base_weight = "bw"),
               "must be a factor", class = "surveyr_error_rake")

  df$sex_group <- as.integer(survey_df$sex_group)
  expect_error(svy_rake(df, list(sex_group = c(`1` = 49, `2` = 51)), base_weight = "bw"),
               "must be a factor", class = "surveyr_error_rake")

  df$sex_group <- structure(as.integer(survey_df$sex_group),
                            labels = c(male = 1L, female = 2L),
                            class = c("haven_labelled", "vctrs_vctr", "integer"))
  expect_error(svy_rake(df, target_list, base_weight = "bw"),
               "labelled", class = "surveyr_error_rake")
})

test_that("non-convergence is an error", {
  df <- survey_df
  df$bw <- 1
  expect_error(svy_rake(df, target_list, base_weight = "bw", maxit = 1),
               class = "surveyr_error_converge")
})

test_that("solver controls are validated", {
  df <- survey_df
  df$bw <- 1
  expect_error(svy_rake(df, target_list, base_weight = "bw", maxit = 0),
               class = "surveyr_error_value")
  expect_error(svy_rake(df, target_list, base_weight = "bw", epsilon = -1),
               class = "surveyr_error_value")
})

test_that("non-syntactic variable names work", {
  df <- survey_df
  df$bw <- 1
  df$`sex group` <- df$sex_group
  w <- svy_rake(df, list(`sex group` = c(male = 49, female = 51)), base_weight = "bw")
  expect_equal(as.numeric(tapply(w, df$sex_group, sum) / sum(w) * 100), c(49, 51),
               tolerance = 1e-6)
})

test_that("in a grouped rake, other groups' empty levels are ignored", {
  set.seed(11)
  df <- survey_df
  df$bw <- 1
  df$state <- factor(sample(c("CA", "TX"), nrow(df), TRUE))
  # county levels are nested in state: each state has only its own counties
  df$county <- factor(
    ifelse(df$state == "CA",
           sample(c("LA", "SF"), nrow(df), TRUE),
           sample(c("Harris", "Dallas"), nrow(df), TRUE)),
    levels = c("LA", "SF", "Harris", "Dallas")
  )
  tg <- list(
    CA = list(county = c(LA = 70, SF = 30)),
    TX = list(county = c(Harris = 60, Dallas = 40))
  )
  w <- svy_rake(df, tg, base_weight = "bw", .by = state)
  expect_false(anyNA(w))
  i <- df$state == "CA"
  expect_equal(sum(w[i & df$county == "LA"]) / sum(w[i]) * 100, 70, tolerance = 1e-6)

  # but a level in the group's targets with no cases in the group is an error
  tg$CA <- list(county = c(LA = 60, SF = 30, Harris = 10))
  expect_error(svy_rake(df, tg, base_weight = "bw", .by = state),
               "0 cases", class = "surveyr_error_rake")
})

test_that("multi-column .by rejects values containing the separator", {
  df <- survey_df
  df$bw <- 1
  df$a <- rep(c("x|y", "z"), length.out = nrow(df))
  df$b <- rep(c(1, 2), length.out = nrow(df))
  tg <- list(sex_group = c(male = 49, female = 51))
  expect_error(svy_rake(df, list(), base_weight = "bw", .by = c(a, b)),
               class = "surveyr_error_by")
})
