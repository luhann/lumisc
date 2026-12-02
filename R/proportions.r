#' Return group proportions
#'
#' Give proportions and counts for each category of a given group in a long form dataset.
#'
#' @param dataframe The dataframe containing all longitudinal measures.
#' @param variable The variable you want to return the category proportions for.
#' @param precision The number of decimal points to round to.
#' @return A data.table with one entry per category of the variable and its proportion.
#' @export
return_proportions = function(dataframe, variable, precision = 2) {
  if (length(variable) != 1L || is.na(variable)) {
    rlang::abort("variable must be a single non-missing column name or index.", class = "invalid_index_error")
  }

  if (is.character(variable)) {
    if (!variable %in% colnames(dataframe)) {
      rlang::abort(paste("Column", variable, "not found in dataframe."), class = "invalid_index_error")
    }
  } else if (is.numeric(variable)) {
    if (!is.finite(variable) || variable != round(variable) || !variable %in% seq_len(ncol(dataframe))) {
      rlang::abort(paste("Column number", variable, "not found in dataframe."), class = "invalid_index_error")
    }
    variable = as.integer(variable)
  } else {
    rlang::abort(paste("Can't select column using type:", typeof(variable)), class = "invalid_type_error")
  }

  tab = table(dataframe[[variable]], useNA = "always")
  props = if (sum(tab) > 0L) round(as.numeric(prop.table(tab)), precision) else rep(NA_real_, length(tab))

  data.table::data.table(
    values = c(names(tab)[-length(tab)], "NA"),
    count = as.numeric(tab),
    prop = props
  )
}
