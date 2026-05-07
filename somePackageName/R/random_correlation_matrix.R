#' Reshape a flat numeric vector into a valid `k x k` correlation matrix
#'
#' Given a length-`k^2` numeric vector, reshape it into a `k x k` matrix `X`
#' and return the symmetric correlation matrix derived from `X^T X` by
#' normalizing each row/column to unit diagonal. Used internally by
#' [simulate_companies()] to seed the industry-level covariance.
#'
#' @param k Positive integer. Dimension of the resulting matrix.
#' @param covariance_vector Numeric vector of length `k^2`. Reshaped
#'   column-wise into a `k x k` matrix before computing the correlation.
#' @param seed Optional integer. When supplied, calls `set.seed(seed)` for
#'   reproducibility (currently unused inside this function but kept for
#'   API symmetry with [simulate_companies()]).
#'
#' @return A `k x k` numeric matrix that is symmetric, has 1s on the
#'   diagonal, and is positive semi-definite.
#'
#' @examples
#' set.seed(1)
#' M <- random_correlation_matrix(4, rnorm(16))
#' isSymmetric(M)
#' diag(M)
#'
#' @export
random_correlation_matrix <- function(k, covariance_vector, seed = NULL) {

  if (!is.null(seed)) set.seed(seed)

  k <- as.integer(k)
  if (length(k) != 1L || is.na(k) || k < 1L) {
    stop("`k` must be a positive integer (got length ",
         length(k), ").", call. = FALSE)
  }

  expected_len <- as.integer(k * k)
  if (length(covariance_vector) != expected_len) {
    stop("`covariance_vector` must have length k^2 = ",
         expected_len, " (got ", length(covariance_vector), ").",
         call. = FALSE)
  }
  if (!is.numeric(covariance_vector) ||
      any(!is.finite(covariance_vector))) {
    stop("`covariance_vector` must be a finite numeric vector.",
         call. = FALSE)
  }

  X <- matrix(as.numeric(covariance_vector), nrow = k, ncol = k)
  S <- crossprod(X)
  d <- sqrt(diag(S))

  if (any(!is.finite(d)) || any(d <= 0)) {
    stop("Reshaped X^T X has a non-positive diagonal entry; cannot ",
         "normalize to a correlation matrix. Try a different ",
         "covariance_vector.", call. = FALSE)
  }

  D <- diag(1 / d, nrow = k)
  out <- D %*% S %*% D

  0.5 * (out + t(out))
}
