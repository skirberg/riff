pick <- function(value, options, arg) {
  if (!is.character(value) || length(value) != 1 || !value %in% options) {
    stop("`", arg, "` must be one of: ", paste(options, collapse = ", "), ".", call. = FALSE)
  }
  value
}

check_column <- function(data, column, arg, number = FALSE) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (!is.character(column) || length(column) != 1) stop("`", arg, "` must be one column name in quotes.", call. = FALSE)
  if (!column %in% names(data)) {
    stop("No column called \"", column, "\". Columns: ", paste(names(data), collapse = ", "), ".", call. = FALSE)
  }
  if (number && !is.numeric(data[[column]])) stop("\"", column, "\" is not a number column.", call. = FALSE)
}

check_once <- function(x, column) {
  if (anyDuplicated(x)) {
    stop("\"", column, "\" has the same value on more than one row (", x[anyDuplicated(x)],
         "). Add the rows up first, for example with aggregate().", call. = FALSE)
  }
}

check_loud <- function(loud, options) {
  missing <- setdiff(loud, options)
  if (length(missing)) stop("`loud` is not in the chart: ", paste(missing, collapse = ", "), ".", call. = FALSE)
}

# 5000 -> 5,000, 12893 -> 12.9K, 2500000 -> 2.5M
short <- function(x) {
  one <- function(v) {
    if (is.na(v)) return("")
    if (abs(v) < 1e4) return(format(signif(v, if (abs(v) < 100) 3 else 4), big.mark = ",", scientific = FALSE, trim = TRUE))
    size <- c(T = 1e12, B = 1e9, M = 1e6, K = 1e3)
    hit <- which(abs(v) >= size)[1]
    paste0(format(signif(v / size[[hit]], 3), trim = TRUE), names(size)[hit])
  }
  vapply(x, one, character(1))
}
