#' is_orthogonal
#'
#' Returns TRUE/FALSE is a matrix is orthogonal.
#'
#' @param x Square/rectangular matrix you wish to evaluate.
#' @param coerce Boolean indicating whether to attempt to coerce the input into a square matrix
#' @name is_orthogonal
#' @export
is_orthogonal = function(x, coerce = FALSE) {
  UseMethod("is_orthogonal")
}

#' @export
is_orthogonal.default = function(x, coerce = FALSE) {
  rlang::abort(
    paste("Invalid type:", typeof(x)),
    class = "invalid_type_error",
    val_type = typeof(x)
  )
}

#' @export
is_orthogonal.matrix = function(x, coerce = FALSE) {
  if (nrow(x) != ncol(x)) {
    rlang::warn(
      "Input matrix is not square and cannot be orthogonal.",
      class = "non_square_matrix"
    )

    return(FALSE)
  }

  isTRUE(all.equal(crossprod(x), diag(nrow(x)), check.attributes = FALSE))
}


#' @export
is_orthogonal.numeric = function(x, coerce = FALSE) {
  if (!coerce) {
    rlang::abort(
      "Input is not a matrix.\n Use coerce = TRUE to attempt to coerce input into a square matrix.",
      class = "invalid_type_error"
    )
  }

  if (coerce) {
    if (sqrt(length(x)) %% 1 != 0) {
      rlang::abort(
        "Vector length cannot be coerced to square matrix",
        class = "failed_coercion"
      )
    }
  }

  x_matrix = matrix(x, nrow = sqrt(length(x)))

  isTRUE(all.equal(crossprod(x_matrix), diag(nrow(x_matrix)), check.attributes = FALSE))
}

#' colVars
#'
#' Computes the column wise variances on a given matrix.
#'
#' @param mat Matrix containing numeric values
#' @param na.rm Should missing values be removed before computing each column's variance
#' @param ... Additional parameters passed to methods
#' @name colVars
#' @export
colVars = function(mat, ...) {
  UseMethod("colVars")
}

#' @export
colVars.default = function(mat, ...) {
  rlang::abort(
    paste("Invalid type:", typeof(mat)),
    class = "invalid_type_error",
    val_type = typeof(mat)
  )
}

#' @rdname colVars
#' @export
colVars.matrix = function(mat, na.rm = FALSE, ...) {
  n = if (na.rm) colSums(!is.na(mat)) else rep(nrow(mat), ncol(mat))
  mu = colMeans(mat, na.rm = na.rm)
  res = colSums((mat - rep(mu, each = nrow(mat)))^2, na.rm = na.rm) / (n - 1)
  res[n < 2L] = NA_real_
  if (na.rm) {
    res[n >= 2L & (is.infinite(mu) | is.nan(mu))] = NaN
  }
  res
}

#' colMaxs
#'
#' Computes the maximum value in each column for a given matrix.
#'
#' @param mat Matrix containing numeric values
#' @param ... Additional parameters to be passed to max
#' @name colMaxs
#' @export
colMaxs = function(mat, ...) {
  UseMethod("colMaxs")
}

#' @export
colMaxs.default = function(mat, ...) {
  rlang::abort(
    paste("Invalid type:", typeof(mat)),
    class = "invalid_type_error"
  )
}

#' @export
colMaxs.matrix = function(mat, ...) {
  apply(mat, MARGIN = 2, max, ...)
}

#' splitn
#'
#' Splits a given matrix into a list of submatrices of `r` rows and `c` columns, ordered by row. When the dimensions are
#' not multiples of `r` and `c`, the blocks along the bottom and right edges are smaller.
#'
#' @param mat Matrix containing numeric values
#' @param r Rows in each submatrix
#' @param c Cols in each submatrix
#' @name splitn
#' @export
splitn = function(mat, r = 1, c = ncol(mat)) {
  UseMethod("splitn")
}

#' @export
splitn.default = function(mat, r = 1, c = ncol(mat)) {
  rlang::abort(
    paste("Splitn not defined for type:", typeof(mat)),
    class = "invalid_type_error",
    val_type = typeof(mat)
  )
}

#' @export
splitn.matrix = function(mat, r = 1, c = ncol(mat)) {
  blocks = expand.grid(j = seq(1, ncol(mat), by = c), i = seq(1, nrow(mat), by = r))
  Map(
    \(i, j) mat[i:min(i + r - 1, nrow(mat)), j:min(j + c - 1, ncol(mat)), drop = FALSE],
    blocks$i,
    blocks$j
  )
}
