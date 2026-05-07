#' Fast percentile rank (one population, one or many query values)
#'
#' For each element of `value`, returns the fraction of `x` less than or
#' equal to that element. NAs in `x` are dropped; NAs in `value` map to
#' `NA_real_`. Backed by an Rcpp implementation that picks between two
#' strategies based on `length(value)` vs. `log2(length(x))`: a
#' mean-of-comparisons single-pass scan when `m < log2(n)`, and a
#' sort + binary-search amortisation when `m >= log2(n)`. The dashboard
#' calls this with `m = 11` per render, which lands in the
#' mean-of-comparisons branch at every population size we ship.
#'
#' @param x Numeric vector — the reference population.
#' @param value Numeric vector or scalar — the query value(s).
#' @return Numeric vector of length `length(value)`, each entry in
#'   `[0, 1]` or `NA_real_`.
#' @seealso [bulk_percentile_rank()] for the case where `value[j]` is
#'   queried against a different population `x_list[[j]]`.
#' @examples
#' set.seed(1)
#' x <- rnorm(1000)
#' percentile_rank(x, c(-2, 0, 2))
#'
#' @export
percentile_rank <- function(x, value) {
  if (!is.numeric(x))     stop("`x` must be numeric.",     call. = FALSE)
  if (!is.numeric(value)) stop("`value` must be numeric.", call. = FALSE)
  x <- as.numeric(x); value <- as.numeric(value)
  if (.cpp_available()) {
    .percentile_rank_cpp(x, value)
  } else {
    .percentile_rank_R(x, value)
  }
}

#' Bulk percentile rank — one query per population
#'
#' Given a list of populations `x_list` and a same-length vector of query
#' values, returns the percentile of each query within its corresponding
#' population. Equivalent to
#' `mapply(percentile_rank, x_list, value)` but allocates much less.
#'
#' @param x_list List of numeric vectors (one population per element).
#' @param value Numeric vector with `length(value) == length(x_list)`.
#' @return Numeric vector of length `length(value)`.
#' @examples
#' set.seed(1)
#' bulk_percentile_rank(
#'   x_list = list(rnorm(500), rnorm(500), rnorm(500)),
#'   value  = c(-1, 0, 1)
#' )
#'
#' @export
bulk_percentile_rank <- function(x_list, value) {
  if (!is.list(x_list))   stop("`x_list` must be a list of numeric vectors.", call. = FALSE)
  if (!is.numeric(value)) stop("`value` must be numeric.", call. = FALSE)
  if (length(x_list) != length(value)) {
    stop("`x_list` and `value` must have equal length.", call. = FALSE)
  }
  x_list <- lapply(x_list, as.numeric)
  value  <- as.numeric(value)
  if (.cpp_available()) {
    .bulk_percentile_rank_cpp(x_list, value)
  } else {
    .bulk_percentile_rank_R(x_list, value)
  }
}

# ---------------------------------------------------------------------------
# Slow R reference - the oracle for Test_NumericalCorrectness.md.
# Internal helper, leading-dot, not exported.
# ---------------------------------------------------------------------------

.percentile_rank_R <- function(x, value) {                                                # nolint
  vapply(value,
         function(v) { mean(x[!is.na(x)] <= v) },                                         # nolint
         numeric(1)
        )                                                                                 # nolint
}

.bulk_percentile_rank_R <- function(x_list, value) {
  vapply(seq_along(value), function(j) {
    .percentile_rank_R(x_list[[j]], value[j])
  }, numeric(1))
}
