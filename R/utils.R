# Internal helpers (not shown to students) ------------------------------------

# Stop with a plain-language message, without the "Error in f(x):" prefix
fs_stop <- function(...) stop(paste0(...), call. = FALSE)

# Text fields for the regression printout (same layout rules as olsrr)
fs_sp <- function() "  "
fs_right <- function(x, w) format(as.character(x), width = w, justify = "right")
fs_left <- function(x, w) format(as.character(x), width = w, justify = "left")
fs_centre <- function(x, w) format(as.character(x), width = w, justify = "centre")
fs_num <- function(x, d = 3) format(round(x, d), nsmall = d)

# Check that x is a single variable (a column), not a whole data set
fs_check_vector <- function(x, arg = "x") {
  if (missing(x) || is.null(x)) {
    fs_stop("Please supply a variable, e.g. Housing$Price.")
  }
  if (is.data.frame(x) || is.matrix(x)) {
    fs_stop("'", arg, "' must be one variable (a column), such as ",
            "Housing$Price, not a whole data set.")
  }
  invisible(TRUE)
}

# Check that y is a numeric variable
fs_check_numeric <- function(y, arg = "y") {
  fs_check_vector(y, arg)
  if (!is.numeric(y)) {
    fs_stop("'", arg, "' must be a numeric (quantitative) variable. ",
            "It is ", class(y)[1], ".")
  }
  invisible(TRUE)
}

# Check that a model came from lm()
fs_check_lm <- function(model) {
  if (missing(model) || !inherits(model, "lm") || inherits(model, "glm")) {
    fs_stop("Please supply a regression model saved from lm(), e.g.\n",
            "  my_model <- lm(Price ~ SqrFoot, data = Housing)\n",
            "  reg_output(my_model)")
  }
  invisible(TRUE)
}
