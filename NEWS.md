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
| `svy_rake_optimize(df, targets, max_deff, ..., step, max_weight_start)` | `svy_rake_optimize(data, targets, base_weight = "COL", max_deff = , max_wt_ratio = )`. Searches by bisection; `step` and the start/minimum caps are gone. |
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
