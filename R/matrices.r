#' is_orthogonal
#'
#' Returns TRUE/FALSE if a matrix is orthogonal.
#'
#' @param x Square/rectangular matrix you wish to evaluate.
#' @param coerce Boolean indicating whether to attempt to coerce the input into a square matrix
#' @param tol Numeric tolerance for the maximum absolute entrywise deviation from the identity matrix.
#' @name is_orthogonal
#' @export
is_orthogonal = function(x, coerce = FALSE, tol = sqrt(.Machine$double.eps)) {
  UseMethod("is_orthogonal")
}

#' @export
is_orthogonal.default = function(x, coerce = FALSE, tol = sqrt(.Machine$double.eps)) {
  rlang::abort(
    paste("Invalid type:", typeof(x)),
    class = "invalid_type_error",
    val_type = typeof(x)
  )
}

#' @export
is_orthogonal.matrix = function(x, coerce = FALSE, tol = sqrt(.Machine$double.eps)) {
  if (!is.numeric(x)) {
    rlang::abort(
      paste("Invalid type:", typeof(x)),
      class = "invalid_type_error",
      val_type = typeof(x)
    )
  }

  if (nrow(x) != ncol(x)) {
    rlang::warn(
      "Input matrix is not square and cannot be orthogonal.",
      class = "non_square_matrix"
    )

    return(FALSE)
  }

  if (nrow(x) == 0L) {
    return(TRUE)
  }

  if (anyNA(x) || !all(is.finite(x))) {
    return(FALSE)
  }

  max(abs(crossprod(x) - diag(nrow(x)))) <= tol
}


#' @export
is_orthogonal.numeric = function(x, coerce = FALSE, tol = sqrt(.Machine$double.eps)) {
  if (!coerce) {
    rlang::abort(
      "Input is not a matrix.\n Use coerce = TRUE to attempt to coerce input into a square matrix.",
      class = "invalid_type_error"
    )
  }

  side = round(sqrt(length(x)))
  if (side * side != length(x)) {
    rlang::abort(
      "Vector length cannot be coerced to square matrix",
      class = "failed_coercion"
    )
  }

  x_matrix = matrix(x, nrow = side, ncol = side)
  is_orthogonal.matrix(x_matrix, tol = tol)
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
  if (length(r) != 1L || !is_whole(r)) {
    rlang::abort("r must be a single positive whole number.", class = "invalid_arg_error")
  }
  if (!(ncol(mat) == 0L && identical(c, 0L)) && (length(c) != 1L || !is_whole(c))) {
    rlang::abort("c must be a single positive whole number.", class = "invalid_arg_error")
  }
  if (nrow(mat) == 0L || ncol(mat) == 0L) {
    return(list())
  }
  blocks = expand.grid(j = seq(1L, ncol(mat), by = c), i = seq(1L, nrow(mat), by = r))
  Map(
    \(i, j) mat[i:min(i + r - 1L, nrow(mat)), j:min(j + c - 1L, ncol(mat)), drop = FALSE],
    blocks$i,
    blocks$j
  )
}
