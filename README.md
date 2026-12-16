<!-- README.md is generated from README.Rmd. Please edit that file -->

# surveyr

`surveyr` is a toolkit for producing and checking survey weights: raking to
population targets (optionally by group), trimming, preparing targets, imputing,
and diagnosing the result. Raking is done with `survey::rake()`.

## Installation

```r
# install.packages("pak")
pak::pkg_install("realrbird/surveyr")
```

The version from before the 0.1.0 rewrite is kept under a tag, and can be
installed alongside the new one in its own library folder. It depends on
pewmethods, which is not on CRAN, so install that from GitHub at the same time:

```r
dir.create("~/lib-surveyr-old", showWarnings = FALSE)
pak::pkg_install(
  c("pewresearch/pewmethods", "realrbird/surveyr@v0.0.0.9000-legacy"),
  lib = "~/lib-surveyr-old"
)

# in a fresh R session, before loading anything else:
.libPaths(c("~/lib-surveyr-old", .libPaths()))
library(surveyr)
```

See `NEWS.md` for what changed between the two.

## Ground rules

* **No hidden defaults for real choices.** `base_weight`, trim caps, `rescale`,
  `conf_level`, `p`, `probs`, `population`, and the imputation `method` and
  `seed` must always be given.
* **`base_weight` is a column name.** For an unweighted sample, add a column of
  1s first: `df$BASE_WT <- 1`.
* **Raking variables are factors.** Every level must have cases and a positive
  target. `svy_check()` reports any problem before you rake.
* **Weights in, weights out.** Raking and trimming return a plain numeric vector
  in row order, ready to assign to a column.
* **Errors, not silent fallbacks.** Non-convergence, empty cells, zero targets
  and mismatched levels all stop with a clear message.

## Workflow

```r
library(surveyr)
library(dplyr)

df <- survey_df |> mutate(BASE_WT = 1)

# 1. Check
svy_check(df, target_list, base_weight = "BASE_WT")

# 2. Rake, or rake and trim together
df <- df |>
  mutate(
    RAKE_WT = svy_rake(df, target_list, base_weight = "BASE_WT"),
    TRIM_WT = svy_rake_trim(df, target_list, base_weight = "BASE_WT",
                            min_weight = 0.3, max_weight = 3)
  )

# 3. Diagnose and compare
svy_compare(df, target_list,
            weights = list(raked = df$RAKE_WT, trimmed = df$TRIM_WT),
            conf_level = 0.95, p = 0.5, probs = c(0, 0.01, 0.5, 0.99, 1))
```

Raking by group, with each group projected to its own population:

```r
pops <- c(CA = 39e6, TX = 30e6)

df <- df |>
  mutate(
    RAKE_WT  = svy_rake(df, targets_by_state, base_weight = "BASE_WT", .by = state),
    FINAL_WT = svy_project(RAKE_WT, pops, .by = state)
  )
```

## Functions

**Weighting**

* `svy_rake()`: rake to population targets, optionally by group.
* `svy_rake_trim()`: rake and trim repeatedly until the targets and the caps
  both hold.
* `svy_rake_optimize()`: trim as little as needed to meet a maximum design
  effect and/or weight ratio; targets are matched as closely as that allows,
  not exactly.
* `svy_trim()`, `svy_trim_points()`: trim a weight vector, or report the caps
  that would apply.
* `svy_normalize()`, `svy_project()`: rescale to sample size or to population
  totals.

**Preparing data and targets**

* `svy_check()`: report every problem that would stop raking.
* `svy_count()`, `svy_counts()`: counts and percentages, usable as targets.
* `svy_collapse()`: merge levels in the data and the targets together.
* `svy_reproportion_targets()`: give missing values their own level and target.
* `svy_create_joint_var()`: combine factors for interlocking targets.
* `svy_impute()`: impute with mice into new columns, leaving originals intact.
* `svy_mode()`, `svy_unique()`: small vector helpers.

**Diagnostics**

* `svy_stats()`: design effect, effective sample size, margin of error.
* `svy_tiles()`: weight quantiles.
* `svy_comps()`: weighted and unweighted distributions against targets.
* `svy_diagnostics()`, `svy_compare()`: all of the above for one or several
  weights.
* `svy_flatten()`, `svy_write_xlsx()`: stack diagnostics, or write them to Excel.

## Getting help

Please file bugs with a minimal reproducible example on
[GitHub](https://github.com/realrbird/surveyr/issues).
