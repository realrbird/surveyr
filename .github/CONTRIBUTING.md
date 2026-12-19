# Contributing to surveyr

Thanks for taking the time to contribute. This short guide explains how.

## Fixing typos

Small fixes to documentation can be made directly in the GitHub web
interface. Edit the roxygen comments in the `.R` file under `R/`, not the
`.Rd` file under `man/`.

## Bigger changes

If you want to make a bigger change, please open an issue first and make sure
someone agrees it is needed. If you have found a bug, please file an issue
that shows the bug with a minimal [reprex](https://reprex.tidyverse.org).

## Pull request process

1. Fork the repository and clone it, then install the development
   dependencies with `devtools::install_dev_deps()`, and make sure
   `devtools::check()` passes before you start.
2. Create a branch for your change.
3. Make your change, add tests with [testthat](https://testthat.r-lib.org),
   and document it with [roxygen2](https://roxygen2.r-lib.org) (Markdown
   syntax). Run `devtools::document()` and `devtools::check()`.
4. Add a bullet to the top of `NEWS.md` describing the change.
5. Open a pull request.

## Design principles

New functions should follow the conventions in `?surveyr`: choices that change
what the weights mean have no defaults, base weights are columns, weighting
functions return plain numeric vectors in row order, and problems raise
classed errors rather than silent fallbacks.

## Code of Conduct

Please note that the surveyr project is released with a
[Contributor Code of Conduct](CODE_OF_CONDUCT.md). By contributing to this
project you agree to abide by its terms.
