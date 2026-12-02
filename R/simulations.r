#' Simulate multivariate normal
#'
#' Simulate from a multivariate normal distribution.
#'
#' @param n Number of simulation replicates.
#'
#' @param mu Mean vector.
#'
#' @param cov Symmetric positive definite variance-covariance matrix.
#'
#' @details
#' Uses the Cholesky decomposition of the matrix `cov`, obtained by
#'   [base::chol()], so singular (positive semi-definite) matrices are not supported.
#'
#' @export
#' @return
#' A matrix of size n x `length(mu)`.  Each row corresponds to a
#'   separate replicate.
#'
#' @examples
#' rmvn(100, c(1, 2), matrix(c(1, 1, 1, 4), ncol = 2))
#' @seealso
#' [stats::rnorm()]
#'
#' @keywords
#' datagen
rmvn = function(n, mu = 0, cov = diag(length(mu))) {
  if (length(n) != 1L || !is.numeric(n) || !is.finite(n) || n < 0 || n != round(n) || n > .Machine$integer.max) {
    rlang::abort("n must be a single non-negative whole number.", class = "invalid_arg_error")
  }
  n = as.integer(n)
  p = length(mu)
  cov = as.matrix(cov)
  if (!identical(dim(cov), c(p, p))) {
    rlang::abort("cov matrix has incorrect number of dimensions", class = "invalid_dim_error")
  }
  if (!isSymmetric(unname(cov))) {
    rlang::abort("cov matrix is not symmetric", class = "asymmetric_cov_error")
  }
  matrix(stats::rnorm(n * p), ncol = p) %*% chol(cov) + rep(mu, each = n)
}
