#' Grouped Frequency Table for a Numeric Variable
#'
#' @description
#' Puts the values of a numeric variable into groups of equal width (also
#' called classes, intervals or bins) and prints the frequency distribution
#' of the groups. Use it when a variable has many different values, such as
#' age, income or test scores. All calculations use base R only.
#'
#' @param x the numeric variable to summarize, for example `mtcars$mpg`.
#' @param width how wide each group is, in the units of the variable. For
#'   example, `width = 10` makes groups such as 20 to under 30. If you leave
#'   it out, a convenient width is chosen for you.
#' @param start the number where the first group begins. It cannot be larger
#'   than the smallest value of the variable. If you leave it out, the first
#'   group begins at a multiple of the width.
#' @param digits the number of decimal places for the relative frequencies.
#'   Defaults to 4. Percents are shown with 2 fewer decimal places.
#' @param cumulative whether to show the two cumulative columns: `TRUE`
#'   (the default) or `FALSE`.
#'
#' @details
#' **Reading the output**
#'
#' Each row is one group, and the last row is the total. In the formulas
#' below, n is the number of observations in the table. The examples come
#' from `grouped_freq_table(mtcars$mpg, width = 5)`, the fuel economy of 32
#' cars in miles per gallon, and describe the row `15 to under 20`.
#'
#' * `Category`: the groups, from lowest to highest. A group includes its
#'   first number but not its last. A car with exactly 15 miles per gallon
#'   is in `15 to under 20`; a car with exactly 20 is in the next group. This
#'   way every value belongs to exactly one group.
#' * `Frequency`: the number of observations in the group. Here 13 of the 32
#'   cars get from 15 to under 20 miles per gallon. A group with no
#'   observations is still listed, with a frequency of 0. The frequencies
#'   add up to n.
#' * `Rel.Freq`: the relative frequency, the proportion of all observations
#'   that are in the group, Frequency / n. Here 13 / 32 = 0.4062.
#' * `Percent`: the percent frequency, the relative frequency written as a
#'   percent, Rel.Freq x 100. About 40.62% of the cars are in this group.
#' * `Cum.Freq`: the cumulative frequency, the number of observations in the
#'   group and all the groups above it in the table. Here 5 + 13 = 18, so 18
#'   cars get under 20 miles per gallon.
#' * `Cum.Rel.Freq`: the cumulative relative frequency, Cum.Freq / n. Here
#'   18 / 32 = 0.5625, so 56.25% of the cars get under 20 miles per gallon.
#' * `Total` (last row): n, the number of observations counted.
#'
#' Missing values are left out, and a message says how many.
#'
#' @section Choosing the width:
#' There is no single correct width. Groups that are too wide hide the shape
#' of the data, and groups that are too narrow leave only a few observations
#' in each one. Five to 20 groups is a common guide, with fewer groups for
#' small data sets. Widths such as 5, 10 or 100 are the easiest to read. Try
#' two or three widths and compare the tables.
#'
#' @section Comparing with cut() and hist():
#' The base R commands [cut()] and [hist()] put a value that falls exactly
#' on a boundary in the lower group, unless `right = FALSE` is used, so their
#' counts can differ from this table. [grouped_histogram()] uses the same
#' groups as this function, so its bars always match the table.
#'
#' @return A data frame of class `"freq_table"`, with one row per group and a
#'   last row for the total. The columns have the same names as in
#'   [freq_table()] and can be taken out by name, for example
#'   `result$Percent`.
#'
#' @seealso [grouped_histogram()] to graph the groups, and [freq_table()] for
#'   a categorical variable or a numeric variable with only a few different
#'   values.
#'
#' @examples
#' # mtcars is a data set that comes with R; mpg = miles per gallon
#' # Let the function choose the groups
#' grouped_freq_table(mtcars$mpg)
#'
#' # Choose the width of the groups
#' grouped_freq_table(mtcars$mpg, width = 10)
#'
#' # Choose the width and where the first group begins
#' grouped_freq_table(mtcars$mpg, width = 10, start = 5)
#'
#' # Without the cumulative columns
#' grouped_freq_table(mtcars$hp, width = 50, cumulative = FALSE)
#'
#' # The histogram with the same groups
#' grouped_histogram(mtcars$mpg, width = 10)
#' @export
grouped_freq_table <- function(x, width = NULL, start = NULL, digits = 4,
                               cumulative = TRUE) {
  fs_check_groupable(x)
  if (sum(is.na(x)) > 0) {
    message(sum(is.na(x)), " missing value(s) were left out.")
  }
  x <- x[!is.na(x)]
  breaks <- fs_group_breaks(x, width, start)
  freq_table(fs_group(x, breaks), digits = digits, cumulative = cumulative)
}

#' Histogram with the Same Groups as the Grouped Frequency Table
#'
#' @description
#' Draws a histogram of a numeric variable. The bars use the same groups as
#' [grouped_freq_table()], so with the same `width` and `start` the height of
#' each bar is the frequency in the table.
#'
#' @inheritParams grouped_freq_table
#' @param main the title of the graph.
#' @param xlab the label for the x-axis.
#' @param ylab the label for the y-axis.
#' @param col the color of the bars.
#'
#' @details
#' **Reading the graph**
#'
#' * The x-axis shows the values of the variable. The numbers under the bars
#'   are the boundaries of the groups.
#' * The y-axis shows the frequency, the number of observations in each
#'   group.
#' * A value that falls exactly on a boundary is counted in the bar to its
#'   right. For example, 20 is in the group 20 to under 30.
#' * The bars touch because the groups follow one another without gaps. A
#'   space means that a group has no observations.
#'
#' Look at the shape (symmetric, or with a longer tail on one side), the
#' center, the spread, and any values far from the rest. The shape can change
#' with the width, so try more than one.
#'
#' Missing values are left out, and a message says how many.
#'
#' @return The grouped frequency table behind the graph, returned invisibly.
#'   Save the result to print it, for example
#'   `result <- grouped_histogram(mtcars$mpg)`.
#'
#' @seealso [grouped_freq_table()] for the table, and [hist()] for the base R
#'   histogram, which has more options.
#'
#' @examples
#' # mtcars is a data set that comes with R; mpg = miles per gallon
#' grouped_histogram(mtcars$mpg)
#'
#' # Choose the width of the groups and add labels
#' grouped_histogram(mtcars$mpg, width = 10,
#'                   main = "Fuel Economy of 32 Cars",
#'                   xlab = "Miles per gallon")
#' @export
grouped_histogram <- function(x, width = NULL, start = NULL,
                              main = "Histogram", xlab = "",
                              ylab = "Frequency", col = "lightblue") {
  fs_check_groupable(x)
  out <- grouped_freq_table(x, width = width, start = start)
  x <- x[!is.na(x)]
  breaks <- fs_group_breaks(x, width, start)
  graphics::hist(x, breaks = breaks, right = FALSE, axes = FALSE, main = main,
                 xlab = xlab, ylab = ylab, col = col)
  graphics::axis(1, at = breaks, labels = fs_plain(breaks))
  graphics::axis(2, las = 1)
  invisible(out)
}

# Internal helpers for the two functions above -----------------------

# Numbers in plain notation, e.g. 20,000 instead of 2e+04
fs_plain <- function(v) {
  vapply(v, function(z) format(z, big.mark = ",", scientific = FALSE,
                               trim = TRUE, digits = 10), "")
}

fs_check_groupable <- function(x) {
  fs_check_vector(x)
  if (!is.numeric(x)) {
    fs_stop("Groups can only be made for a numeric (quantitative) variable. ",
            "For categories, use freq_table().")
  }
  if (all(is.na(x))) fs_stop("'x' has no values to count.")
  if (any(is.infinite(x))) fs_stop("'x' contains infinite values.")
  invisible(TRUE)
}

fs_check_one_number <- function(v, arg) {
  if (!is.numeric(v) || length(v) != 1 || !is.finite(v)) {
    fs_stop("'", arg, "' must be one number, e.g. ", arg, " = 10.")
  }
  invisible(TRUE)
}

# The boundaries of the groups. The last boundary is above the largest value.
fs_group_breaks <- function(x, width = NULL, start = NULL) {
  if (is.null(width)) {
    width <- diff(pretty(x, n = grDevices::nclass.Sturges(x)))[1]
    if (is.na(width)) width <- 1   # every value is the same
    if (all(x == round(x))) width <- max(width, 1)
  } else {
    fs_check_one_number(width, "width")
    if (width <= 0) fs_stop("'width' must be larger than 0.")
  }
  if (is.null(start)) {
    start <- floor(min(x) / width + 1e-9) * width
  } else {
    fs_check_one_number(start, "start")
    if (start > min(x)) {
      fs_stop("'start' must not be larger than the smallest value, ",
              fs_plain(min(x)), ".")
    }
  }
  k <- floor((max(x) - start) / width + 1e-9) + 1
  if (k > 100) {
    fs_stop("width = ", fs_plain(width), " would make ", fs_plain(k),
            " groups. Please choose a larger width.")
  }
  signif(start + (0:k) * width, 12)
}

# Put each value in its group: first number included, last number not
fs_group <- function(x, breaks) {
  k <- length(breaks) - 1
  labels <- paste(fs_plain(breaks[-(k + 1)]), "to under", fs_plain(breaks[-1]))
  factor(findInterval(x, breaks), levels = seq_len(k), labels = labels)
}
