#' Frequency table for one variable
#'
#' Builds a complete frequency distribution in one step: frequency, relative
#' frequency, percent frequency, cumulative frequency and cumulative relative
#' frequency, with a Total row.
#'
#' This is a shortcut. The same numbers come from the base R commands
#' `table()`, `prop.table()`, `cumsum()` and `addmargins()`.
#'
#' @param x A variable, e.g. `BankSalaries$JobGrade`.
#' @param sort How to order the categories: `"none"` (the order R uses, which
#'   is alphabetical for text and the factor order for a factor),
#'   `"decreasing"` (most frequent first, as in a Pareto chart) or
#'   `"increasing"`.
#' @param digits Decimal places for the relative frequencies (default 4).
#'   Percents are shown with 2 fewer decimals.
#' @param cumulative Show the cumulative columns? `TRUE` (the default) or
#'   `FALSE`. Use `FALSE` for a nominal variable; see Details.
#'
#' @details
#' **When to use `cumulative = FALSE`.** A cumulative frequency counts the
#' observations in a category *or lower*, so it only makes sense when the
#' categories have an order:
#'
#' * **Ordinal or numeric variables** (e.g. education level, a rating, number
#'   of cylinders): keep the cumulative columns. For text categories, set the
#'   order first with `factor()`, because R lists them alphabetically.
#' * **Nominal variables** (e.g. gender, payment method): use
#'   `cumulative = FALSE`. "Cash or lower" has no meaning.
#'
#' The function cannot tell whether a variable is nominal, so this choice is
#' yours. The one exception is `sort = "decreasing"`: there the cumulative
#' columns show how much the largest categories cover together, as in a
#' Pareto chart.
#'
#' @return A data frame (printed as a table). Missing values are left out,
#'   with a message saying how many.
#' @examples
#' # mtcars is a data set that comes with R; cyl = number of cylinders
#' freq_table(mtcars$cyl)
#' freq_table(mtcars$cyl, sort = "decreasing")
#'
#' # am = type of transmission, a nominal variable: no cumulative columns
#' transmission <- factor(mtcars$am, levels = c(0, 1),
#'                        labels = c("Automatic", "Manual"))
#' freq_table(transmission, cumulative = FALSE)
#' @export
freq_table <- function(x, sort = c("none", "decreasing", "increasing"),
                       digits = 4, cumulative = TRUE) {
  fs_check_vector(x)
  sort <- match.arg(sort)
  if (!is.logical(cumulative) || length(cumulative) != 1 || is.na(cumulative)) {
    fs_stop("'cumulative' must be TRUE or FALSE (capital letters, no quotes).")
  }
  if (sum(is.na(x)) > 0) {
    message(sum(is.na(x)), " missing value(s) were left out.")
  }
  counts <- table(x)
  if (length(counts) == 0) fs_stop("'x' has no values to count.")
  if (sort == "decreasing") counts <- counts[order(-counts, seq_along(counts))]
  if (sort == "increasing") counts <- counts[order(counts, seq_along(counts))]

  n <- sum(counts)
  freq <- as.vector(counts)
  rel <- freq / n
  out <- data.frame(
    Category = names(counts),
    Frequency = freq,
    Relative = round(rel, digits),
    Percent = round(100 * rel, max(digits - 2, 0)),
    Cumulative = cumsum(freq),
    Cum.Relative = round(cumsum(rel), digits),
    stringsAsFactors = FALSE
  )
  total <- data.frame(Category = "Total", Frequency = n, Relative = 1,
                      Percent = 100, Cumulative = NA, Cum.Relative = NA)
  out <- rbind(out, total)
  if (!cumulative) out <- out[, c("Category", "Frequency", "Relative", "Percent")]
  class(out) <- c("freq_table", "data.frame")
  attr(out, "digits") <- digits
  out
}

#' @export
print.freq_table <- function(x, ...) {
  y <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  d <- attr(x, "digits")
  if (is.null(d)) d <- 4
  fix <- function(v, k) ifelse(is.na(v), "", formatC(v, format = "f", digits = k))
  out <- data.frame(
    Category = y$Category,
    Frequency = fix(y$Frequency, 0),
    Rel.Freq = fix(y$Relative, d),
    Percent = fix(y$Percent, max(d - 2, 0)),
    stringsAsFactors = FALSE
  )
  if (!is.null(y$Cumulative)) {
    out$Cum.Freq <- fix(y$Cumulative, 0)
    out$Cum.Rel.Freq <- fix(y$Cum.Relative, d)
  }
  print(out, row.names = FALSE, right = TRUE)
  invisible(x)
}

#' Crosstabulation (two-way table) of two variables
#'
#' Counts how often each combination of two categorical variables occurs,
#' with row and column totals. Can also show proportions of the grand total,
#' of each row, or of each column.
#'
#' This is a shortcut. The same numbers come from the base R commands
#' `table()`, `addmargins()` and `prop.table()`.
#'
#' @param row The variable for the rows, e.g. `StudentInfo$year`.
#' @param col The variable for the columns, e.g. `StudentInfo$majors`.
#' @param percent What to show in the cells: `"none"` (counts), `"total"`
#'   (proportion of all observations), `"row"` (proportion of each row) or
#'   `"column"` (proportion of each column).
#' @param totals Add row and column totals? (default `TRUE`)
#' @param digits Decimal places for proportions (default 4).
#'
#' @return A table. Rows or columns with missing values are left out, with a
#'   message.
#' @examples
#' # mtcars is a data set that comes with R
#' crosstab(mtcars$cyl, mtcars$gear)
#' crosstab(mtcars$cyl, mtcars$gear, percent = "row")
#' @export
crosstab <- function(row, col, percent = c("none", "total", "row", "column"),
                     totals = TRUE, digits = 4) {
  fs_check_vector(row, "row")
  fs_check_vector(col, "col")
  if (length(row) != length(col)) {
    fs_stop("'row' and 'col' must come from the same data set ",
            "(they have different numbers of values).")
  }
  percent <- match.arg(percent)
  miss <- is.na(row) | is.na(col)
  if (any(miss)) message(sum(miss), " row(s) with missing values were left out.")
  tab <- table(row[!miss], col[!miss], dnn = NULL)

  if (percent == "none") {
    out <- if (totals) stats::addmargins(tab) else tab
  } else if (percent == "total") {
    out <- prop.table(tab)
    if (totals) out <- stats::addmargins(out)
  } else if (percent == "row") {
    out <- prop.table(tab, 1)
    if (totals) out <- stats::addmargins(out, 2)
  } else {
    out <- prop.table(tab, 2)
    if (totals) out <- stats::addmargins(out, 1)
  }
  if (percent != "none") out <- round(out, digits)
  out
}

#' Pareto chart
#'
#' Draws a bar chart with the categories sorted from most to least frequent,
#' plus a line showing the cumulative percent, and prints the table behind
#' the chart.
#'
#' @param x A categorical variable (e.g. `BankSalaries$EducLev`) or a table
#'   of counts made with `table()`.
#' @param main Chart title.
#' @param xlab Label for the x-axis.
#' @param ylab Label for the y-axis.
#' @param col Bar color (default `"red"`).
#'
#' @return The table behind the chart (frequency, cumulative frequency,
#'   percent and cumulative percent), returned invisibly after printing.
#' @examples
#' # mtcars is a data set that comes with R
#' pareto_chart(mtcars$carb, main = "Cars by Number of Carburetors",
#'              xlab = "Carburetors", ylab = "Number of Cars")
#' counts <- table(mtcars$carb)
#' pareto_chart(counts)
#' @export
pareto_chart <- function(x, main = "Pareto Chart", xlab = "",
                         ylab = "Frequency", col = "red") {
  if (inherits(x, "table")) {
    if (length(dim(x)) != 1) {
      fs_stop("Please give a table of ONE variable, e.g. table(bank$EducLev).")
    }
    counts <- x
  } else {
    fs_check_vector(x)
    if (sum(is.na(x)) > 0) message(sum(is.na(x)), " missing value(s) were left out.")
    counts <- table(x)
  }
  counts <- counts[order(-counts, seq_along(counts))]
  freq <- as.vector(counts)
  cum_pct <- 100 * cumsum(freq) / sum(freq)

  old <- graphics::par(mar = c(5, 4, 4, 5) + 0.1)
  on.exit(graphics::par(old))
  top <- sum(freq)
  bars <- graphics::barplot(freq, names.arg = names(counts), col = col,
                            main = main, xlab = xlab, ylab = ylab,
                            ylim = c(0, top * 1.05), las = 1)
  graphics::lines(bars, cum_pct / 100 * top, type = "b", pch = 19, lwd = 2)
  ticks <- seq(0, 100, by = 25)
  graphics::axis(4, at = ticks / 100 * top, labels = paste0(ticks, "%"), las = 1)
  graphics::mtext("Cumulative Percentage", side = 4, line = 3.5)

  out <- data.frame(Frequency = freq, Cum.Freq = cumsum(freq),
                    Percentage = round(100 * freq / sum(freq), 2),
                    Cum.Percent = round(cum_pct, 2),
                    row.names = names(counts))
  cat("Pareto chart table\n")
  print(out)
  invisible(out)
}
