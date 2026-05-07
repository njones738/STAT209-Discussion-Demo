#' somePackageName: synthetic-company simulator and Shiny dashboard
#'
#' Pairs a tunable hierarchical company-data simulator
#' ([simulate_companies()]) with an interactive `bslib` Shiny dashboard
#' ([create_dashboard()]) for positioning a single company against a
#' simulated population.
#'
#' Performance-critical helpers (percentile rank, ID generation) ship as
#' Rcpp wrappers when the package is built with a C++ toolchain, and as
#' pure-R reference implementations as a graceful fallback otherwise.
#' Switch via the `use_rcpp` argument on `simulate_companies()` and
#' `create_dashboard()` (default `FALSE`) or via
#' `options(somePackageName.cpp_available = TRUE/FALSE)`.
#'
#' @keywords internal
#' @useDynLib somePackageName, .registration = TRUE
#' @importFrom Rcpp sourceCpp
"_PACKAGE"
