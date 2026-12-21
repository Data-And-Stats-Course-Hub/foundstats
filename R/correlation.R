#' Correlation matrix with sample size and p-values
#'
#' Prints three parts: the correlation matrix (Pearson r), the sample size,
#' and the p-values for H0: rho = 0 for every pair of variables (two-sided,
#' not adjusted for multiple tests).
#'
#' Rows with any missing value are removed first (with a message), so every
#' correlation and p-value uses the same rows.
#'
#' @param data A data set with only numeric columns, e.g.
#'   `Housing[, c("Price", "SqrFoot")]`.
#' @param digits_r Decimal places for the correlations (default 3).
#' @param digits_p Decimal places for the p-values (default 4).
#'
#' @return The three parts, printed with plain headings. They can be pulled
#'   out with `result$r`, `result$n` and `result$p`.
#' @examples
#' # mtcars is a data set that comes with R
#' cor_matrix(mtcars[, c("mpg", "wt")])
#' cor_matrix(mtcars[, c("mpg", "wt", "hp", "disp")])
#' @export
cor_matrix <- function(data, digits_r = 3, digits_p = 4) {
  
  # ---- Input checks ---------------------------------------------------------
  if (missing(data)) {
    stop("Please supply the data, e.g. cor_matrix(Housing[, c(\"Price\", \"Size\")]).",
         call. = FALSE)
  }
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("'data' must be a data frame or a matrix, not a ", class(data)[1], ".",
         call. = FALSE)
  }
  data <- as.data.frame(data)
  
  if (ncol(data) < 2) {
    stop("'data' must have at least 2 columns to compute correlations.",
         call. = FALSE)
  }
  
  is_num <- vapply(data, is.numeric, logical(1))
  if (!all(is_num)) {
    stop("All columns must be numeric. Remove these column(s): ",
         paste(names(data)[!is_num], collapse = ", "), call. = FALSE)
  }
  
  for (d in list(digits_r, digits_p)) {
    if (!is.numeric(d) || length(d) != 1 || is.na(d) || d < 0 || d != round(d)) {
      stop("'digits_r' and 'digits_p' must be single whole numbers, 0 or more.",
           call. = FALSE)
    }
  }
  
  # ---- Missing values: keep complete rows only ------------------------------
  complete <- stats::complete.cases(data)
  if (!all(complete)) {
    message(sum(!complete), " row(s) with missing values were removed; ",
            sum(complete), " complete row(s) used.")
    data <- data[complete, , drop = FALSE]
  }
  
  n <- nrow(data)
  if (n < 3) {
    stop("At least 3 complete rows are needed for a correlation test; only ",
         n, " available.", call. = FALSE)
  }
  
  sds <- vapply(data, stats::sd, numeric(1))
  if (any(sds == 0)) {
    stop("These column(s) have the same value in every row, so a correlation ",
         "cannot be computed: ", paste(names(data)[sds == 0], collapse = ", "),
         call. = FALSE)
  }
  
  # ---- Correlations and p-values --------------------------------------------
  r <- stats::cor(data)                       # correlation matrix
  k <- ncol(data)
  p <- matrix(0, nrow = k, ncol = k, dimnames = dimnames(r))
  
  for (i in 1:(k - 1)) {
    for (j in (i + 1):k) {
      p[i, j] <- stats::cor.test(data[[i]], data[[j]])$p.value
      p[j, i] <- p[i, j]                      # matrix is symmetric
    }
  }
  
  # ---- Output ---------------------------------------------------------------
  out <- list(r = round(r, digits_r),
              n = n,
              p = round(p, digits_p))
  class(out) <- "cor_matrix"
  out
}

#' @export
print.cor_matrix <- function(x, ...) {
  cat("Correlation matrix\n")
  print(x$r)
  cat("\nSample Size\n")
  print(x$n)
  cat("\nProbability values\n")
  print(x$p)
  invisible(x)
}