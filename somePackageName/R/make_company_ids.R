#' Generate random fixed-length numeric company IDs
#'
#' Returns a character vector of length `n`, each element a `digits`-long
#' string of digits `'0'..'9'` drawn uniformly at random. RNG state is
#' taken from R, so `set.seed()` controls the output. Used internally by
#' [simulate_companies()] to label companies.
#'
#' @param n Non-negative integer. Number of IDs to generate.
#' @param digits Positive integer. Length of each ID. Defaults to 16.
#' @return Character vector of length `n`.
#' @examples
#' set.seed(1)
#' make_company_ids(3)
#' set.seed(1)
#' make_company_ids(3, digits = 8)
#'
#' @export
make_company_ids <- function(n, digits = 16L) {
  n <- as.integer(n)
  digits <- as.integer(digits)
  if (length(n) != 1L || is.na(n) || n < 0L) {
    stop("`n` must be a non-negative scalar integer.", call. = FALSE)
  }
  if (length(digits) != 1L || is.na(digits) || digits < 1L) {
    stop("`digits` must be a positive scalar integer.", call. = FALSE)
  }
  if (.cpp_available()) {
    .make_company_ids_cpp(n, digits)
  } else {
    .make_company_ids_R(n, digits)
  }
}

# ---------------------------------------------------------------------------
# Slow R reference - oracle for Test_NumericalCorrectness.md.
#
# IMPORTANT: this implementation deliberately mirrors src/make_company_ids.cpp
# digit-by-digit:
#
#   for each company i:
#     for each digit d in 0..(digits-1):
#       u <- unif_rand()
#       k <- floor(u * 10), clamped to [0, 9]
#       buf[d] <- '0' + k
#
# In R that's `runif(n * digits)` (which calls unif_rand() in the same order
# the C++ side does), reshaped row-major into n rows of `digits` columns.
#
# Why not the older sample(0:9, ...) loop? Because R's sample() consumes RNG
# draws via R_unif_index(), which is *not* bit-equivalent to the C++ side's
# unif_rand() * 10 mapping. With the old loop, set.seed(1) produced different
# company_ids depending on `use_rcpp`, which cascaded into different industry
# assignments, sizes, salaries - every column. The fix (Finding C, 2026-05-04)
# is to align the two algorithms on the unif_rand() * 10 path so set.seed()
# reproduces bit-for-bit across modes.
# ---------------------------------------------------------------------------

.make_company_ids_R <- function(n, digits = 16L) {
  if (n <= 0L) return(character(0))
  u <- stats::runif(n * digits)
  k <- as.integer(floor(u * 10))
  # Paranoia clamps - mirror the C++ guards. unif_rand() returns [0, 1) so
  # floor(u * 10) is already in [0, 9]; these only fire on pathological NaN.
  k[k > 9L] <- 9L
  k[k < 0L] <- 0L
  m <- matrix(k, nrow = n, ncol = digits, byrow = TRUE)
  apply(m, 1L, function(row) paste0(row, collapse = ""))
}
