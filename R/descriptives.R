# Summary statistics for one numeric vector (missing values left out)
fs_stats <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0) {
    return(c(n = 0, mean = NA, sd = NA, median = NA, min = NA, max = NA,
             range = NA, se = NA))
  }
  s <- if (n > 1) stats::sd(x) else NA
  c(n = n, mean = mean(x), sd = s, median = stats::median(x),
    min = min(x), max = max(x), range = max(x) - min(x), se = s / sqrt(n))
}

#' Descriptive statistics for one or more variables
#'
#' Gives the sample size, mean, standard deviation, median, minimum, maximum,
#' range and standard error of the mean, one row per variable.
#'
#' Missing values are handled correctly: `n` counts only the values that are
#' present, and the other statistics use those values only.
#'
#' @param data One numeric variable (e.g. `Housing$Price`) or a data set with
#'   the variables to describe (e.g. `Housing[, c("Price", "SqrFoot")]`).
#'   Text and factor columns are skipped, with a message.
#' @param digits Decimal places (default 2).
#'
#' @return A data frame with one row per variable.
#' @examples
#' # mtcars is a data set that comes with R
#' describe_vars(mtcars$mpg)
#' describe_vars(mtcars[, c("mpg", "wt", "hp")])
#' @export
describe_vars <- function(data, digits = 2) {
  if (missing(data)) {
    fs_stop("Please supply a variable or data set, e.g. describe_vars(Housing$Price).")
  }
  if (is.data.frame(data) || is.matrix(data)) {
    data <- as.data.frame(data)
    is_num <- vapply(data, is.numeric, logical(1))
    if (!any(is_num)) fs_stop("None of these columns are numeric.")
    if (!all(is_num)) {
      message("Skipped non-numeric column(s): ",
              paste(names(data)[!is_num], collapse = ", "))
      data <- data[, is_num, drop = FALSE]
    }
    res <- t(vapply(data, fs_stats, numeric(8)))
  } else {
    fs_check_numeric(data, "data")
    res <- t(fs_stats(data))
    rownames(res) <- "X1"
    nm <- deparse(substitute(data))
    if (length(nm) == 1 && nchar(nm) < 40) rownames(res) <- nm
  }
  miss <- if (is.data.frame(data)) colSums(is.na(data)) else sum(is.na(data))
  if (any(miss > 0)) {
    message("Missing values were left out (", sum(miss), " in total).")
  }
  out <- as.data.frame(round(res, digits))
  out
}

#' Descriptive statistics by group
#'
#' Gives the sample size, mean, standard deviation, median, minimum, maximum,
#' range and standard error of the mean for a numeric variable within each
#' group, in one table with one row per group.
#'
#' This replaces the long `by(..., function(x) {...})` code. The basic
#' `by(y, group, mean)` command still works the same way.
#'
#' @param y The numeric (dependent) variable, e.g. `BankSalaries$Salary`.
#' @param group The grouping (independent) variable, e.g.
#'   `BankSalaries$Gender`.
#' @param digits Decimal places (default 2).
#'
#' @return A data frame with one row per group.
#' @examples
#' # mtcars is a data set that comes with R; am is 0 = automatic, 1 = manual
#' mtcars$am <- factor(mtcars$am, levels = c(0, 1),
#'                     labels = c("Automatic", "Manual"))
#' describe_by(mtcars$mpg, mtcars$am)
#' @export
describe_by <- function(y, group, digits = 2) {
  fs_check_numeric(y, "y")
  fs_check_vector(group, "group")
  if (length(y) != length(group)) {
    fs_stop("'y' and 'group' must come from the same data set ",
            "(they have different numbers of values).")
  }
  if (any(is.na(group))) {
    message(sum(is.na(group)), " row(s) with a missing group were left out.")
  }
  if (any(is.na(y))) {
    message(sum(is.na(y)), " missing value(s) of y were left out.")
  }
  pieces <- split(y, group, drop = TRUE)
  res <- t(vapply(pieces, fs_stats, numeric(8)))
  res <- res[, c("n", "mean", "sd", "median", "min", "max", "range", "se"),
             drop = FALSE]
  as.data.frame(round(res, digits))
}

#' Mode of a variable
#'
#' Finds the most frequent value. If several values tie for most frequent,
#' all of them are returned.
#'
#' @param x A variable, e.g. `BankSalaries$Salary`.
#'
#' @return The mode(s). If every value occurs only once, there is no mode
#'   and a message says so.
#' @examples
#' find_mode(c(2, 4, 4, 5, 7))
#' find_mode(c(2, 2, 4, 4, 5))
#' find_mode(mtcars$cyl)
#' @export
find_mode <- function(x) {
  fs_check_vector(x)
  x <- x[!is.na(x)]
  if (length(x) == 0) fs_stop("'x' has no values.")
  counts <- table(x)
  if (max(counts) == 1) {
    message("No mode: every value occurs only once.")
    return(invisible(NULL))
  }
  modes <- names(counts)[counts == max(counts)]
  if (is.numeric(x)) modes <- as.numeric(modes)
  modes
}
