raked_weights <- function() {
  df <- survey_df
  df$BASE_WT <- 1
  svy_rake(df, target_list, base_weight = "BASE_WT")
}

# --- svy_stats -------------------------------------------------------------

test_that("svy_stats requires conf_level and p", {
  w <- survey_df$WEIGHT
  expect_error(svy_stats(w), class = "surveyr_error_missing_arg")
  expect_error(svy_stats(w, conf_level = 0.95), class = "surveyr_error_missing_arg")
  expect_error(svy_stats(w, conf_level = 1.5, p = 0.5), class = "surveyr_error_value")
  expect_error(svy_stats(w, conf_level = 0.95, p = 2), class = "surveyr_error_value")
})

test_that("svy_stats computes Kish deff and ess", {
  w <- raked_weights()
  s <- svy_stats(w, conf_level = 0.95, p = 0.5)

  expect_equal(nrow(s), 1)
  expect_equal(s$n, length(w))
  expect_equal(s$deff, length(w) * sum(w^2) / sum(w)^2)
  expect_equal(s$ess, s$n / s$deff)
  expect_equal(s$wt_ratio, max(w) / min(w))

  # constant weights have deff exactly 1
  s1 <- svy_stats(rep(1, 100), conf_level = 0.95, p = 0.5)
  expect_equal(s1$deff, 1)
  expect_equal(s1$ess, 100)
  expect_equal(s1$wt_ratio, 1)
})

test_that("p actually affects the margin of error", {
  w <- raked_weights()
  m50 <- svy_stats(w, conf_level = 0.95, p = 0.5)$moe
  m10 <- svy_stats(w, conf_level = 0.95, p = 0.1)$moe
  expect_gt(m50, m10)

  # p = 0.5 matches the formula the old package hardcoded
  s <- svy_stats(w, conf_level = 0.95, p = 0.5)
  expect_equal(s$moe, qnorm(0.975) * 0.5 / sqrt(s$ess) * 100)
})

test_that("svy_stats works by group", {
  w <- raked_weights()
  g <- rep(c("A", "B"), length.out = length(w))
  s <- svy_stats(w, conf_level = 0.95, p = 0.5, .by = g)
  expect_equal(nrow(s), 2)
  expect_setequal(s$group, c("A", "B"))
  expect_equal(sum(s$n), length(w))
})

# --- svy_tiles -------------------------------------------------------------

test_that("svy_tiles requires probs and validates them", {
  w <- survey_df$WEIGHT
  expect_error(svy_tiles(w), class = "surveyr_error_missing_arg")
  expect_error(svy_tiles(w, probs = c(-1, 0.5)), class = "surveyr_error_value")
  expect_error(svy_tiles(w, probs = c(0.5, 2)), class = "surveyr_error_value")
})

test_that("svy_tiles returns the requested quantiles", {
  w <- survey_df$WEIGHT
  t <- svy_tiles(w, probs = c(0, 0.5, 1))
  expect_equal(nrow(t), 3)
  expect_equal(t$value, unname(quantile(w, c(0, 0.5, 1), names = FALSE)))
  expect_equal(t$tile, c("0%", "50%", "100%"))
})

test_that("svy_tiles works by group", {
  w <- survey_df$WEIGHT
  g <- rep(c("A", "B"), length.out = length(w))
  t <- svy_tiles(w, probs = c(0, 1), .by = g)
  expect_equal(nrow(t), 4)
})

# --- svy_comps -------------------------------------------------------------

test_that("svy_comps compares unweighted and weighted against targets", {
  w <- raked_weights()
  cp <- svy_comps(survey_df, target_list, weights = w)

  expect_true(all(c("variable", "level", "target_pct", "unwt_pct",
                    "target_unwt_diff", "wt_pct", "target_wt_diff") %in% names(cp)))
  expect_equal(nrow(cp), sum(vapply(target_list, nrow, integer(1))))

  # raked weights should sit on target
  expect_lt(max(abs(cp$target_wt_diff)), 1e-6)

  # percentages sum to 100 within each variable
  for (v in unique(cp$variable)) {
    expect_equal(sum(cp$wt_pct[cp$variable == v]), 100, tolerance = 1e-8)
    expect_equal(sum(cp$unwt_pct[cp$variable == v]), 100, tolerance = 1e-8)
  }
})

test_that("svy_comps works without weights", {
  cp <- svy_comps(survey_df, target_list)
  expect_false("wt_pct" %in% names(cp))
  expect_true("unwt_pct" %in% names(cp))
})

test_that("svy_comps rejects a mismatched weight length", {
  expect_error(svy_comps(survey_df, target_list, weights = c(1, 2, 3)),
               class = "surveyr_error_value")
})

# --- svy_diagnostics -------------------------------------------------------

test_that("svy_diagnostics bundles the three components", {
  w <- raked_weights()
  d <- svy_diagnostics(survey_df, target_list, weights = w,
                       conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1))
  expect_s3_class(d, "surveyr_diagnostics")
  expect_named(d, c("stats", "tiles", "comps"))
  expect_true(all(vapply(d, inherits, logical(1), "tbl_df")))
})

test_that("diagnostics survive a saveRDS round trip", {
  w <- raked_weights()
  d <- svy_diagnostics(survey_df, target_list, weights = w,
                       conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1))
  f <- tempfile(fileext = ".rds")
  saveRDS(d, f)
  expect_identical(readRDS(f), d)
})

test_that("svy_diagnostics requires weights of the right length", {
  expect_error(
    svy_diagnostics(survey_df, target_list, weights = c(1, 2),
                    conf_level = 0.95, p = 0.5, probs = c(0, 1)),
    class = "surveyr_error_value"
  )
})

test_that("grouped diagnostics put groups in rows, not extra nesting", {
  set.seed(31)
  df <- survey_df
  df$BASE_WT <- 1
  df$state <- factor(sample(c("CA", "TX"), nrow(df), TRUE))
  tg <- list(
    CA = list(sex_group = c(male = 49, female = 51)),
    TX = list(sex_group = c(male = 50, female = 50))
  )
  w <- svy_rake(df, tg, base_weight = "BASE_WT", .by = state)
  d <- svy_diagnostics(df, tg, weights = w, conf_level = 0.95, p = 0.5,
                       probs = c(0, 1), .by = state)

  expect_named(d, c("stats", "tiles", "comps"))   # still three, not nested by group
  expect_equal(nrow(d$stats), 2)
  expect_setequal(d$stats$group, c("CA", "TX"))
  expect_setequal(d$comps$group, c("CA", "TX"))
  expect_lt(max(abs(d$comps$target_wt_diff)), 1e-6)
})

# --- flatten / export ------------------------------------------------------

test_that("svy_flatten stacks components with a label", {
  w <- raked_weights()
  d <- svy_diagnostics(survey_df, target_list, weights = w,
                       conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1))
  fl <- svy_flatten(raked = d)

  expect_true(all(c("label", "component", "group") %in% names(fl)))
  expect_setequal(unique(fl$component), c("stats", "tiles", "comps"))
  expect_equal(unique(fl$label), "raked")
  expect_equal(nrow(fl), nrow(d$stats) + nrow(d$tiles) + nrow(d$comps))
})

test_that("svy_flatten rejects non-diagnostics input", {
  expect_error(svy_flatten(tibble::tibble(a = 1)), class = "surveyr_error_type")
  expect_error(svy_flatten(), class = "surveyr_error_missing_arg")
})

test_that("svy_compare labels each weight vector", {
  w <- raked_weights()
  cmp <- svy_compare(survey_df, target_list,
                     weights = list(base = survey_df$WEIGHT, raked = w),
                     conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1))
  expect_setequal(unique(cmp$label), c("base", "raked"))

  st <- cmp[cmp$component == "stats", ]
  expect_equal(nrow(st), 2)
  # raking should improve the effective sample size here
  expect_gt(st$ess[st$label == "raked"], st$ess[st$label == "base"])
})

test_that("svy_compare requires a named list", {
  expect_error(
    svy_compare(survey_df, target_list, weights = list(survey_df$WEIGHT),
                conf_level = 0.95, p = 0.5, probs = c(0, 1)),
    class = "surveyr_error_type"
  )
})

test_that("svy_write_xlsx writes one sheet per component", {
  skip_if_not_installed("writexl")
  w <- raked_weights()
  d <- svy_diagnostics(survey_df, target_list, weights = w,
                       conf_level = 0.95, p = 0.5, probs = c(0, 0.5, 1))
  path <- tempfile(fileext = ".xlsx")
  expect_equal(svy_write_xlsx(final = d, path = path), path)
  expect_true(file.exists(path))
  expect_gt(file.size(path), 0)
})

test_that("svy_comps rejects data levels with no target instead of re-basing", {
  expect_error(
    svy_comps(survey_df, list(region = c(Northeast = 50, South = 50))),
    "no target", class = "surveyr_error_targets"
  )
})

test_that("svy_comps requires factors", {
  df <- survey_df
  df$region <- as.character(df$region)
  expect_error(svy_comps(df, target_list), "must be a factor",
               class = "surveyr_error_targets")
})

test_that("svy_comps shows empty levels as 0%", {
  df <- survey_df
  df$sex_group <- factor(df$sex_group, levels = c("male", "female", "refused"))
  cp <- svy_comps(df, list(sex_group = c(male = 49, female = 50, refused = 1)))
  expect_equal(cp$unwt_pct[cp$level == "refused"], 0)
})
