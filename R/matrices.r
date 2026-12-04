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

  n = nrow(x)
  if (n == 0L) {
    return(TRUE)
  }

  if (!is.finite(sum(x)) && !all(is.finite(x))) {
    return(FALSE)
  }

  guard = tol + n * .Machine$double.eps
  if (abs(sum(x[, 1L] * x[, 1L]) - 1) > guard || max(abs(.colSums(x * x, n, n, FALSE) - 1)) > guard) {
    return(FALSE)
  }

  cp = crossprod(x)
  diag_idx = seq.int(1L, as.numeric(n) * n, by = n + 1L)
  cp[diag_idx] = cp[diag_idx] - 1
  isTRUE(max(cp) <= tol && min(cp) >= -tol)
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
  if (!is.numeric(mat)) {
    rlang::abort(
      paste("Invalid type:", typeof(mat)),
      class = "invalid_type_error",
      val_type = typeof(mat)
    )
  }
  nr = nrow(mat)
  nc = ncol(mat)
  nms = colnames(mat)
  if (nc == 0L) {
    return(stats::setNames(numeric(0L), nms))
  }
  if (nr < 2L) {
    return(stats::setNames(rep(NA_real_, nc), nms))
  }
  if (!na.rm || !anyNA(mat)) {
    mu = .colMeans(mat, nr, nc, FALSE)
    tm = t(mat) - mu
    res = .rowSums(tm * tm, nc, nr, FALSE) / (nr - 1L)
  } else {
    n = .colSums(!is.na(mat), nr, nc, FALSE)
    mu = .colMeans(mat, nr, nc, TRUE)
    tm = t(mat) - mu
    res = .rowSums(tm * tm, nc, nr, TRUE) / (n - 1L)
    res[n < 2L] = NA_real_
    res[n >= 2L & (is.infinite(mu) | is.nan(mu))] = NaN
  }
  names(res) = nms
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

#' @rdname colMaxs
#' @param na.rm Should missing values be removed before computing each column's maximum
#' @export
colMaxs.matrix = function(mat, na.rm = FALSE, ...) {
  col_extrema(mat, find_max = TRUE, na.rm = na.rm, ...)
}

col_extrema = function(mat, find_max = TRUE, na.rm = FALSE, ...) {
  if (!is.numeric(mat)) {
    rlang::abort(
      paste("Invalid type:", typeof(mat)),
      class = "invalid_type_error",
      val_type = typeof(mat)
    )
  }
  nr = nrow(mat)
  nc = ncol(mat)
  nms = colnames(mat)
  fn = if (find_max) max else min
  pfn = if (find_max) pmax.int else pmin.int
  if (nc == 0L) {
    return(stats::setNames(mat[0L], nms))
  }
  if (nr == 0L || ...length() > 0L) {
    return(apply(mat, 2L, fn, na.rm = na.rm, ...))
  }
  if (!anyNA(mat)) {
    if (nr == 1L) {
      res = mat[1L, ]
    } else if (nr <= 64L && nc > nr) {
      res = do.call(pfn, lapply(seq_len(nr), \(i) mat[i, ]))
    } else {
      tm = if (find_max) t(mat) else -t(mat)
      idx = max.col(tm, ties.method = "first")
      res = mat[cbind(idx, seq_len(nc))]
    }
    names(res) = nms
    return(res)
  }
  if (na.rm) {
    if (any(.colSums(!is.na(mat), nr, nc, FALSE) == 0L)) {
      return(apply(mat, 2L, fn, na.rm = TRUE))
    }
    if (nr <= 64L && nc > nr) {
      res = do.call(pfn, c(lapply(seq_len(nr), \(i) mat[i, ]), list(na.rm = TRUE)))
    } else {
      tm = if (find_max) t(mat) else -t(mat)
      storage.mode(tm) = "double"
      tm[is.na(tm)] = -Inf
      idx = max.col(tm, ties.method = "first")
      res = mat[cbind(idx, seq_len(nc))]
    }
  } else {
    has_col_na = .colSums(is.na(mat), nr, nc, FALSE) > 0L
    res = vector(typeof(mat), nc)
    if (!all(has_col_na)) {
      sub = mat[, !has_col_na, drop = FALSE]
      tm = if (find_max) t(sub) else -t(sub)
      idx = max.col(tm, ties.method = "first")
      res[!has_col_na] = sub[cbind(idx, seq_len(ncol(sub)))]
    }
    if (any(has_col_na)) {
      na_cols = which(has_col_na)
      res[na_cols] = vapply(na_cols, \(j) fn(mat[, j], na.rm = FALSE), mat[1L])
    }
  }
  names(res) = nms
  res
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
  nr = nrow(mat)
  nc = ncol(mat)
  if (nr == 0L || nc == 0L) {
    return(list())
  }
  r_starts = seq.int(1L, nr, by = r)
  if (c >= nc) {
    if (r == 1L) {
      return(lapply(r_starts, \(i) mat[i, , drop = FALSE]))
    }
    return(lapply(r_starts, \(i) mat[i:min(i + r - 1L, nr), , drop = FALSE]))
  }
  r_idx = lapply(r_starts, \(i) i:min(i + r - 1L, nr))
  c_idx = lapply(seq.int(1L, nc, by = c), \(j) j:min(j + c - 1L, nc))
  out = vector("list", length(r_idx) * length(c_idx))
  k = 1L
  for (ri in r_idx) {
    for (cj in c_idx) {
      out[[k]] = mat[ri, cj, drop = FALSE]
      k = k + 1L
    }
  }
  out
}
