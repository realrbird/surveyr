## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes for the reviewer

* Raking is described by Deming and Stephan (1940) and, in practice, by
  Battaglia, Hoaglin and Frankel (2009); both are cited with DOIs in the
  Description.
* Examples run on bundled synthetic data in well under 5 seconds each. The
  example for `svy_impute()` is wrapped in `\donttest{}` because the random
  forest imputation takes a few seconds.
* `svy_write_xlsx()` writes only to `tempfile()` in examples and vignettes.

## Test environments

* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel,
  release, oldrel-1)
