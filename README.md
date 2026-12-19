
<!-- README.md is generated from README.Rmd. Please edit that file -->

# surveyr <a href="https://realrbird.github.io/surveyr/"><img src="man/figures/logo.svg" align="right" height="120" alt="surveyr website" /></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/realrbird/surveyr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/realrbird/surveyr/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/realrbird/surveyr/graph/badge.svg)](https://app.codecov.io/gh/realrbird/surveyr)
[![pkgdown](https://github.com/realrbird/surveyr/actions/workflows/pkgdown.yaml/badge.svg)](https://realrbird.github.io/surveyr/)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License:
MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/realrbird/surveyr/blob/master/LICENSE.md)
<!-- badges: end -->

**surveyr turns a raw sample and a set of population targets into
production-ready survey weights, with the checks and diagnostics a
methods review asks for.** It checks targets before raking, rakes and
trims to caps together, searches for the least trimming that meets a
design-effect or weight-ratio limit, rakes within groups and projects to
population totals, and compares several sets of weights in one call,
ready to export to Excel.

## Installation

``` r
# install.packages("pak")
pak::pkg_install("realrbird/surveyr")
```

## Workflow

The example below runs on the data bundled with the package:
`survey_df`, a synthetic sample of 2,000 respondents, and `target_list`,
its population targets.

``` r
library(surveyr)
library(dplyr)

df <- survey_df |> mutate(BASE_WT = 1)

# 1. Check: report every problem that would stop raking
svy_check(df, target_list, base_weight = "BASE_WT")

# 2. Rake, or rake and trim together
df <- df |>
  mutate(
    RAKE_WT = svy_rake(df, target_list, base_weight = "BASE_WT"),
    TRIM_WT = svy_rake_trim(df, target_list, base_weight = "BASE_WT",
                            min_weight = 0.9, max_weight = 1.08)
  )

# 3. Diagnose and compare
cmp <- svy_compare(df, target_list,
                   weights = list(raked = df$RAKE_WT, trimmed = df$TRIM_WT),
                   conf_level = 0.95, p = 0.5,
                   probs = c(0, 0.01, 0.5, 0.99, 1))
cmp |>
  filter(component == "stats") |>
  select(label, n, deff, ess, moe, wt_ratio)
#> # A tibble: 2 x 6
#>   label       n  deff   ess   moe wt_ratio
#>   <chr>   <int> <dbl> <dbl> <dbl>    <dbl>
#> 1 raked    2000  1.00 1994.  2.19     1.26
#> 2 trimmed  2000  1.00 1994.  2.19     1.20
```

Raking within groups, with each group projected to its own population:

``` r
# one target list per region; here every region shares the national targets
regions <- levels(df$region)
targets_by_region <- setNames(
  lapply(regions, function(r) list(age_group = target_list$age_group,
                                   sex_group = target_list$sex_group)),
  regions
)
pops <- c(Northeast = 57e6, Midwest = 69e6, South = 128e6, West = 79e6)

df <- df |>
  mutate(
    RAKE_WT  = svy_rake(df, targets_by_region, base_weight = "BASE_WT",
                        .by = region),
    FINAL_WT = svy_project(RAKE_WT, pops, .by = region)
  )

df |>
  summarise(population = sum(FINAL_WT), .by = region)
#> # A tibble: 4 x 2
#>   region    population
#>   <fct>          <dbl>
#> 1 Midwest     69000000
#> 2 Northeast   57000000
#> 3 South      128000000
#> 4 West        79000000
```

## Learn more

- [Get
  started](https://realrbird.github.io/surveyr/articles/surveyr.html):
  check, rake, trim, diagnose and export, end to end.
- [Weighting an opt-in online
  sample](https://realrbird.github.io/surveyr/articles/nonprob.html): a
  simulation showing how much bias weighting removes, and what it costs
  in effective sample size.
- [Trimming and the bias/variance
  trade-off](https://realrbird.github.io/surveyr/articles/trimming.html).
- [Preparing
  targets](https://realrbird.github.io/surveyr/articles/targets.html),
  [Diagnosing
  weights](https://realrbird.github.io/surveyr/articles/diagnostics.html)
  and [Raking within
  groups](https://realrbird.github.io/surveyr/articles/by-group.html).

## Why another weighting package?

[survey](https://CRAN.R-project.org/package=survey) is the foundation,
and surveyr uses `survey::rake()` for the raking itself.
[srvyr](https://CRAN.R-project.org/package=srvyr) brings tidy syntax to
*analysis* of weighted data, and
[autumn](https://CRAN.R-project.org/package=autumn) and
[anesrake](https://CRAN.R-project.org/package=anesrake) provide raking
algorithms. surveyr covers the workflow around the rake that each of
those leaves to the analyst:

- **Targets checked before raking.** `svy_check()` reports mismatched
  levels, missing values, empty and thin cells in one pass, with helpers
  to collapse levels, build interlocking targets and handle missing
  data.
- **Trimming that keeps its promises.** `svy_rake_trim()` iterates until
  the weights hit every target *and* respect the caps, or stops with an
  error.
- **Limits instead of caps.** `svy_rake_optimize()` finds the least
  trimming that meets a maximum design effect or weight ratio.
- **Groups as a first-class idea.** `.by` rakes within states, markets
  or waves, and `svy_project()` puts the groups on a common population
  scale.
- **Diagnostics for several weights at once.** `svy_compare()` puts
  design effect, effective sample size, quantiles and target alignment
  for each candidate side by side, and `svy_write_xlsx()` hands them to
  stakeholders.
- **No hidden defaults.** Choices that change what the weights mean
  (`base_weight`, trim caps, `rescale`, `conf_level`, `p`) must be
  stated, so every call documents itself.

## Ground rules

- **No hidden defaults for real choices.** `base_weight`, trim caps,
  `rescale`, `conf_level`, `p`, `probs`, `population`, and the
  imputation `method` and `seed` must always be given.
- **`base_weight` is a column name.** For an unweighted sample, add a
  column of 1s first: `df$BASE_WT <- 1`.
- **Raking variables are factors.** Every level must have cases and a
  positive target. `svy_check()` reports any problem before you rake.
- **Weights in, weights out.** Raking and trimming return a plain
  numeric vector in row order, ready to assign to a column.
- **Errors, not silent fallbacks.** Non-convergence, empty cells, zero
  targets and mismatched levels all stop with a clear message.

## Functions

**Weighting**

- `svy_rake()`: rake to population targets, optionally by group.
- `svy_rake_trim()`: rake and trim repeatedly until the targets and the
  caps both hold.
- `svy_rake_optimize()`: trim as little as needed to meet a maximum
  design effect and/or weight ratio; targets are matched as closely as
  that allows, not exactly.
- `svy_trim()`, `svy_trim_points()`: trim a weight vector, or report the
  caps that would apply.
- `svy_normalize()`, `svy_project()`: rescale to sample size or to
  population totals.

**Preparing data and targets**

- `svy_check()`: report every problem that would stop raking.
- `svy_count()`, `svy_counts()`: counts and percentages, usable as
  targets.
- `svy_collapse()`: merge levels in the data and the targets together.
- `svy_reproportion_targets()`: give missing values their own level and
  target.
- `svy_create_joint_var()`: combine factors for interlocking targets.
- `svy_impute()`: impute with mice into new columns, leaving originals
  intact.
- `svy_mode()`, `svy_unique()`: small vector helpers.

**Diagnostics**

- `svy_stats()`: design effect, effective sample size, margin of error.
- `svy_tiles()`: weight quantiles.
- `svy_comps()`: weighted and unweighted distributions against targets.
- `svy_diagnostics()`, `svy_compare()`: all of the above for one or
  several weights.
- `svy_flatten()`, `svy_write_xlsx()`: stack diagnostics, or write them
  to Excel.

## Citation

    To cite package 'surveyr' in publications use:

      Bird R (2026). surveyr: Survey Weighting, Raking and Diagnostics. R
      package version 0.1.0.9002. https://realrbird.github.io/surveyr/

Use `citation("surveyr")` for a BibTeX entry.

## Getting help

Please file bugs with a minimal reproducible example on
[GitHub](https://github.com/realrbird/surveyr/issues). See
[CONTRIBUTING.md](.github/CONTRIBUTING.md) for how to contribute, and
note that this project is released with a [Code of
Conduct](.github/CODE_OF_CONDUCT.md).

## Legacy version

The version from before the 0.1.0 rewrite is kept under a tag, and can
be installed alongside the new one in its own library folder. It depends
on pewmethods, which is not on CRAN, so install that from GitHub at the
same time:

``` r
dir.create("~/lib-surveyr-old", showWarnings = FALSE)
pak::pkg_install(
  c("pewresearch/pewmethods", "realrbird/surveyr@v0.0.0.9000-legacy"),
  lib = "~/lib-surveyr-old"
)

# in a fresh R session, before loading anything else:
.libPaths(c("~/lib-surveyr-old", .libPaths()))
library(surveyr)
```

See [NEWS.md](NEWS.md) for what changed between the two.
