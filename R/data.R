#' Sample Survey Data
#'
#' A synthetic dataset resembling survey data, for examples and tests.
#'
#' @format A tibble with 2000 rows and 4 variables:
#' \describe{
#'   \item{age_group}{Factor: `18-30`, `31-54`, `55+`.}
#'   \item{sex_group}{Factor: `male`, `female`.}
#'   \item{region}{Factor: `Northeast`, `Midwest`, `South`, `West`.}
#'   \item{WEIGHT}{Numeric. An initial survey weight summing to about 100,000.}
#' }
#' @source Synthetic data generated for the `surveyr` package.
"survey_df"

#' Population Target List
#'
#' Population targets matching [survey_df], in the named-list form
#' [svy_rake()] accepts.
#'
#' @format A named list with one element per target variable. Each element is a
#'   tibble with the level column (named for the variable), `COUNT` and `Freq`.
#' @source Synthetic data generated for the `surveyr` package.
"target_list"
