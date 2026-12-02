#' Search for column names that match given string
#'
#' @param df Dataframe to search in
#' @param search_string String to search column names for
#' @param ignore_case Should case be ignored in column search. Defaults to TRUE
#' @return A character vector of column names that match the search string
#'
#' @details
#' When search_string is a character vector, the regex is constructed by collapsing all
#' elements with "|" to match any of the provided strings.
#'
#' @export
col_search = function(df, search_string, ignore_case = TRUE) {
  search_string = unique(search_string[!is.na(search_string)])
  if (!length(search_string)) {
    return(character(0L))
  }
  matches = paste(search_string, collapse = "|")
  grep(matches, colnames(df), value = TRUE, perl = TRUE, ignore.case = ignore_case)
}


#' get_colref
#'
#' Returns the column number that corresponds to a given column name or vice-versa if a number is supplied
#'
#' @param df The dataframe to evaluate
#' @param x The column name (in string format) or column number (integer format) that you wish to evaluate
#' @name get_colref
#' @export
get_colref = function(df, x) {
  UseMethod("get_colref", x)
}

#' @export
get_colref.default = function(df, x) {
  rlang::abort(paste("Can't access column using given type:", typeof(x)), class = "invalid_type_error")
}

#' @export
get_colref.numeric = function(df, x) {
  if (length(x) != 1L || is.na(x) || !is.finite(x)) {
    rlang::abort("Value supplied is outside column range.", class = "invalid_index_error")
  }
  # Coerce all numerics to integer so double inputs still extract a column
  # Following the regular coercion rules
  x = as.integer(x)

  if (is.na(x) || x > length(colnames(df)) || x < 1L) {
    rlang::abort("Value supplied is outside column range.", class = "invalid_index_error")
  } else {
    colnames(df)[x]
  }
}

#' @export
get_colref.character = function(df, x) {
  if (length(x) != 1L || is.na(x) || !x %in% colnames(df)) {
    rlang::abort(paste("Column", toString(x), "not found in supplied dataframe."), class = "invalid_index_error")
  } else {
    which(colnames(df) == x)
  }
}


#' Proportions
#'
#' Calculate proportions for a given data.frame, this extends \code{proportions} to work on data.frames.
#'
#' @name proportions
#' @param x a data.frame containing only numeric entries
#' @param margin a vector giving the margins to split by.
#' E.g., for a data.frame '1' indicates rows, '2' indicates columns.
#' @param ... Additional arguments passed to methods (currently unused).
#' @return A `data.table` of proportions for data.frame inputs, or the result of [base::proportions()] otherwise.
#' @export
proportions = function(x, margin = NULL, ...) {
  UseMethod("proportions")
}

#' @export
proportions.default = function(x, margin = NULL, ...) {
  base::proportions(x, margin)
}

#' @export
proportions.data.frame = function(x, margin = NULL, ...) {
  # Convert to matrix so base::proportions can work; non-numeric entries will error
  data.table::as.data.table(base::proportions(base::as.matrix(x), margin))
}


#' Write Dataframes
#'
#' Write a list of rectangular dataframes to a single csv keeping column names, separating dataframes with a blank line.
#'
#' This function never writes row names to the csv file.
#'
#' @name write_df
#' @param list The list of dataframes to append to a single csv file.
#' @param file File name of the final csv.
#' @param overwrite Boolean value, if true will always overwrite file even if it exists, otherwise appends to it.
#' @param ... Additional options passed to [data.table::fwrite()].
#' @export
write_df = function(list, file, overwrite = TRUE, ...) {
  if (!is.list(list) || is.data.frame(list)) {
    rlang::abort("list must be a list of data frames.", class = "invalid_arg_error")
  }
  if (!length(list)) {
    if (overwrite) {
      file.create(file)
    }
    return(invisible(NULL))
  }
  dots = list(...)
  eol = dots$eol %||% if (.Platform$OS.type == "windows") "\r\n" else "\n"
  needs_sep = !overwrite && file.exists(file) && file.size(file) > 0
  for (i in seq_along(list)) {
    if (i > 1L || needs_sep) {
      con = file(file, open = "ab")
      writeBin(charToRaw(eol), con)
      close(con)
    }
    data.table::fwrite(list[[i]], file, append = i > 1L || !overwrite, col.names = TRUE, ...)
  }
  invisible(NULL)
}
