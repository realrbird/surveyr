# surveyr 0.1.0.9002

## `svy_rake_optimize()` no longer fails when the accelerated raking engine does

`svy_rake_optimize()` could stop with "No upper cap from 5 down to 1.1 met
max_deff/max_wt_ratio" on data that `svy_rake()` rakes without trouble, such
as a production dataset with overlapping education and age-by-education
margins.

**Cause.** The re-rakes inside the optimizer used `survey::calibrate()` with
`calfun = "raking"`. When target variables overlap (an education margin and
an age-by-education margin, say), its model matrix is rank-deficient, and when
the overlapping margins were rounded separately they agree only to rounding.
`survey::calibrate()` must hit every total, including the redundant ones, to
within `epsilon`, so it never converged and returned an error. The optimizer
turned that error into a skipped cap, skipped every cap, and then reported
that no cap met the limits, although no weights had been produced or checked.
`survey::rake()`, which `svy_rake()` uses, is not affected.

**Fix.**

* The first rake-and-trim pass at every cap reuses the plain rake (done with
  `survey::rake()`, as before) instead of raking the same weights again.
* Later passes use the accelerated engine only where it is reliable. It is
  not used when its model matrix is rank-deficient, and a rake from it is
  rejected if it errors, does not converge, gives non-positive or non-finite
  weights, or misses any target margin by more than a small tolerance. The
  pass is then re-raked with `survey::rake()`, as `svy_rake()` uses it, from
  the same weights, and `survey::rake()` is used for the rest of that block.
* Every target variable is kept. No target is dropped or relaxed, and the
  limits and cap grid are used exactly as given.

**Results.** Where the accelerated engine worked before, the weights are the
same to within 1e-6 (the first pass now comes from `survey::rake()` rather than
`survey::calibrate()`, which converge to the same solution). Data with
overlapping targets now gets weights instead of an error; it is raked with
`survey::rake()`, which is slower with many target variables.

**Errors.** A failed search now says which kind of failure it was:

* `surveyr_error_optimize_limits`: weights were produced on the cap grid but
  none met the limits. The message gives the lowest design effect reached.
* `surveyr_error_optimize_numerical`: raking or trimming failed at every cap,
  so the limits were never checked. The message gives the reasons.

Both still have class `surveyr_error_optimize`. The error's `candidates` field
lists every cap tried, including failed ones, with the passes completed, the
engine used, whether the fallback was needed, whether raking and trimming
succeeded, the minimum and maximum weight, design effect, weight ratio,
whether the limits were met, and the reason for rejection.

The return value is unchanged (a numeric vector), nothing is printed, and
`svy_rake()` and `svy_rake_trim()` are unchanged.

# surveyr 0.1.0.9001

## `svy_rake_optimize()` works like the legacy optimizer again

In 0.1.0.9000, `svy_rake_optimize()` only accepted weights that hit every
target exactly *and* met `max_deff`/`max_wt_ratio`, so it failed whenever exact
raking could not meet the limits (for example, a plain rake with a design
effect of 5 and `max_deff = 2`). It now ports the legacy (0.0.0.9000) method:

* The limits (`max_deff`, `max_wt_ratio`) are the only requirement. The
  weights do not have to hit the targets; whatever differences remain are
  accepted. Check them with `svy_comps()`.
* If the plain rake already meets the limits it is returned unchanged.
* Otherwise an upper cap is tightened from `max_weight_start` (5) down to
  `max_weight_min` (1.5) in steps of `step` (0.1). At each cap the weights are
  raked and trimmed `max_iter` (10) times, trimming as
  `survey::trimWeights(strict = FALSE)` does, and the first cap whose weights
  meet the limits is returned.
* On test data this reproduces the legacy weights to within 1e-5, in about
  half the time.

Argument changes, all backwards compatible:

* New optional `min_weight`, `max_weight_start`, `max_weight_min` and `step`,
  matching the legacy arguments.
* `max_iter` now means passes per cap, and defaults to 10 (was 50).
* `tol` is no longer used, but is still accepted.

Differences from the legacy version: `base_weight` must be a column name;
when no cap meets the limits it is an error rather than a warning; nothing is
printed.

`svy_rake()` and `svy_rake_trim()` are unchanged and still hit every target
exactly.

# surveyr 0.1.0.9000

A rewrite. Most functions changed their arguments, so code written for
0.0.0.9000 needs updating. The old version stays installable from the
`v0.0.0.9000-legacy` tag:

```r
pak::pkg_install(
  c("pewresearch/pewmethods", "realrbird/surveyr@v0.0.0.9000-legacy"),
  lib = "~/lib-surveyr-old"
)
.libPaths(c("~/lib-surveyr-old", .libPaths()))   # in a fresh R session
library(surveyr)
```

## Migration

| 0.0.0.9000 | 0.1.0.9000 |
|---|---|
| `svy_rake(df, targets, base_weight = 1)` | `svy_rake(data, targets, base_weight = "COL")`. `base_weight` is required and must be a column; add a column of 1s for an unweighted sample. |
| `svy_rake(..., print_output = TRUE)` | No printing. Call `svy_diagnostics()` on the result. |
| `svy_trim(df, wt_var, 0.01, 0.99)` | `svy_trim(weights, 0.01, 0.99, rescale = TRUE)`. Takes a vector; `rescale` is required. |
| `svy_trim_vector(w, ..., normalize = )` | `svy_trim(w, ..., rescale = )`. |
| `svy_rake_with_trim(df, targets, base_weight = 1, max_iter = 10, ...)` | `svy_rake_trim(data, targets, base_weight = "COL", ...)`. Repeats until the caps and targets both hold, instead of a fixed number of passes. Quantile caps are fixed from the first rake. |
| `svy_rake_optimize(df, targets, max_deff, ..., step, max_weight_start)` | `svy_rake_optimize(data, targets, base_weight = "COL", max_deff = , max_wt_ratio = )`. Same method as legacy (see 0.1.0.9001). |
| `svy_check(data, target_list, verbose)` returned `TRUE`/`FALSE` | `svy_check(data, targets, base_weight = "COL")` returns a tibble of problems with an `ok` attribute. |
| `svy_stats(wt_vec, conf_level = 0.95)` | `svy_stats(weights, conf_level = 0.95, p = 0.5)`. Both required. |
| `svy_tiles(wt_vec, probs = ...)` | `svy_tiles(weights, probs = )`. `probs` required. |
| `svy_comps(data, targets, wt_var = "COL")` | `svy_comps(data, targets, weights = data$COL)`. |
| `svy_diagnostics(data, targets, wt_var, print)` | `svy_diagnostics(data, targets, weights, conf_level, p, probs)`. Returns an object with a print method. |
| `svy_compare(data, targets, wt_vars = c("A", "B"))` | `svy_compare(data, targets, weights = list(A = data$A, B = data$B), conf_level, p, probs)`. |
| `svy_compare_tiles()`, `svy_compare_stats()`, `svy_compare_comps()` | Use `svy_compare()` and filter by `component`. |
| `svy_contrast(list(dataset_name =, data =, wt_var =, target_list =), ...)` | `svy_flatten(wave1 = svy_diagnostics(...), wave2 = svy_diagnostics(...))`. No input needs to be named `target_list`. |
| `svy_projection(wt_vec, population)` | `svy_project(weights, population)`, with `.by` for group populations. |
| `svy_normalize(wt_vec)` | `svy_normalize(weights)`, with `.by`. |
| `svy_count(data, vars, wt = COL, ...)` | `svy_count(data, vars, wt = "COL")`. `wt` is a column name; `...` is gone. |
| `svy_counts(data, var_list, wt, ...)` | Same, and the `...`/`wt` forwarding bugs are fixed. Unnamed sets are named after their variables. |
| `svy_collapse(data, targets, var_name, mapping)` | Same arguments. Accepts any target form; the collapsed target is returned with a `Freq` column. |
| `svy_reproportion_target(data, target, var_name)` | Removed. Use `svy_reproportion_targets()`. |
| `svy_reproportion_targets(data, targets)` returned targets only | Returns `list(data, targets)`: the data's `NA`s are recoded to the new level too, so the result can be raked. |
| `svy_create_joint_var(data, vars, sep)` | Same. |
| `svy_impute(data, vars_to_impute, vars_to_keep, pre_fix, convert_to_fct, method = "ranger", seed = NA, correlation_threshold)` | `svy_impute(data, vars_to_impute, vars_to_keep, method = "rf", seed = 1, pre_fix, new_names)`. Uses mice directly. `method` and `seed` are required. Imputed values will differ from the old `"ranger"` method. Inputs must be factors, numeric or logical. |
| `svy_mode(x, print_output = TRUE)` | `print_output` now defaults to `FALSE`. |

## Behaviour changes

* Raking uses `survey::rake()` instead of `pewmethods::rake_survey()`. It is an
  error, not a warning, when raking does not converge.
* Targets accept any of: a data frame with a level column and `Freq`, `prop`,
  `COUNT` or `N`; or a named numeric vector. Values are rescaled, so
  percentages, proportions and counts all work. Every value must be positive.
* Raking variables must be factors (not character or `haven_labelled`), with no
  missing values, and every level must have cases and a target.
* `svy_comps()` errors when the data has levels with no target, instead of
  silently leaving those cases out of the percentages.
* Raked weights sum to the number of cases (within each group with `.by`).
* `.by` grouping is available throughout; see `?surveyr`.
* Dependencies: `pewmethods`, `dplyr`, `purrr`, `forcats`, `haven` and `crayon`
  are no longer required.
