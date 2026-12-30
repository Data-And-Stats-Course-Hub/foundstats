#' Frequency Table for One Variable
#'
#' @description
#' Takes one variable and prints its frequency distribution: how many
#' observations fall in each category, the same counts as proportions and
#' percents, and running totals. All calculations use base R only.
#'
#' @param x the variable to summarize, for example `mtcars$cyl`. It can be
#'   text, a factor or numbers. Every different value gets its own row. For
#'   a numeric variable with many different values, such as age or income,
#'   use [grouped_freq_table()] to put the values into groups.
#' @param sort the order of the categories: `"none"` (the default) keeps
#'   R's order, which is alphabetical for text, smallest to largest for
#'   numbers and the order of the levels for a factor; `"decreasing"` puts
#'   the most frequent category first; `"increasing"` puts the least
#'   frequent category first.
#' @param digits the number of decimal places for the relative frequencies.
#'   Defaults to 4. Percents are shown with 2 fewer decimal places.
#' @param cumulative whether to show the two cumulative columns: `TRUE`
#'   (the default) or `FALSE`. Use `FALSE` for a nominal variable; see
#'   *Cumulative columns* below.
#'
#' @details
#' **Reading the output**
#'
#' Each row is one category of the variable, and the last row is the total.
#' In the formulas below, n is the number of observations in the table. The
#' examples come from `freq_table(mtcars$cyl)`, the number of cylinders in
#' 32 cars, and describe the row for 6 cylinders.
#'
#' * `Category`: the values the variable can take, one per row.
#' * `Frequency`: the number of observations in the category. A frequency of
#'   7 means 7 of the 32 cars have 6 cylinders. The frequencies add up to n.
#' * `Rel.Freq`: the relative frequency, the proportion of all observations
#'   that are in the category, Frequency / n. Here 7 / 32 = 0.2188. It runs
#'   from 0 to 1, and the relative frequencies add up to 1.
#' * `Percent`: the percent frequency, the relative frequency written as a
#'   percent, Rel.Freq x 100. About 21.88% of the cars have 6 cylinders. The
#'   percents add up to 100.
#' * `Cum.Freq`: the cumulative frequency, the number of observations in the
#'   category and all the rows above it. Here 11 + 7 = 18, so 18 cars have
#'   6 cylinders or fewer. The last category always reaches n.
#' * `Cum.Rel.Freq`: the cumulative relative frequency, the proportion of
#'   observations in the category and all the rows above it, Cum.Freq / n.
#'   Here 18 / 32 = 0.5625, so 56.25% of the cars have 6 cylinders or fewer.
#'   The last category always reaches 1.
#' * `Total` (last row): n, the number of observations counted. The
#'   cumulative columns are blank here because a running total has no total
#'   of its own.
#'
#' Relative frequencies and percents are rounded for display, so adding the
#' printed values by hand can give a total slightly different from 1 or 100.
#' Missing values are left out, and a message says how many; n counts only
#' the observations that remain.
#'
#' The same numbers come from the base R commands [table()],
#' [prop.table()], [cumsum()] and [addmargins()].
#'
#' @section Cumulative columns:
#' "This category or lower" only makes sense when the categories have an
#' order, so whether to keep the cumulative columns depends on the variable:
#' * *Ordinal or numeric variables* (such as education level, a rating or
#'   the number of cylinders): keep them. For text categories, set the order
#'   first with [factor()], because R lists text alphabetically.
#' * *Nominal variables* (such as eye color or payment method): leave them
#'   out with `cumulative = FALSE`, because "cash or lower" has no meaning.
#'
#' The function cannot tell whether a variable is nominal, so this choice is
#' yours. The one exception is `sort = "decreasing"`. There the cumulative
#' columns show how much the most frequent categories cover together, as in
#' a Pareto chart, which is useful for nominal variables too.
#'
#' @return A data frame of class `"freq_table"`, with one row per category
#'   and a last row for the total. Printing it shows the table. Each column
#'   can also be taken out by name, for example `result$Percent`. Some of
#'   the names are different from the printed headings:
#' \item{Category}{the categories, with `Total` last}
#' \item{Frequency}{the frequencies}
#' \item{Relative}{the relative frequencies, printed as `Rel.Freq`}
#' \item{Percent}{the percent frequencies}
#' \item{Cumulative}{the cumulative frequencies, printed as `Cum.Freq`; not
#'   included when `cumulative = FALSE`}
#' \item{Cum.Relative}{the cumulative relative frequencies, printed as
#'   `Cum.Rel.Freq`; not included when `cumulative = FALSE`}
#'
#' @seealso [grouped_freq_table()] for a numeric variable with many different
#'   values, [crosstab()] for a table of two variables, [pareto_chart()] to
#'   graph the sorted frequencies, [barplot()] for a bar chart, and
#'   [factor()] to set the order of the categories.
#'
#' @examples
#' # mtcars is a data set that comes with R
#' # A numeric variable with few values: number of cylinders (cyl)
#' freq_table(mtcars$cyl)
#'
#' # Most frequent category first
#' freq_table(mtcars$cyl, sort = "decreasing")
#'
#' # A nominal variable (am: 0 = automatic, 1 = manual): no cumulative columns
#' transmission <- factor(mtcars$am, levels = c(0, 1),
#'                        labels = c("Automatic", "Manual"))
#' freq_table(transmission, cumulative = FALSE)
#'
#' # An ordinal variable: set the order of the categories first
#' rating <- c("Good", "Poor", "Fair", "Good", "Excellent", "Good", "Fair")
#' rating <- factor(rating, levels = c("Poor", "Fair", "Good", "Excellent"))
#' freq_table(rating)
#'
#' # Fewer decimal places
#' freq_table(mtcars$cyl, digits = 2)
#'
#' # Save the table to use one column later
#' result <- freq_table(mtcars$cyl)
#' result$Percent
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
  if (is.numeric(x) && length(counts) > 15) {
    message("This variable has ", length(counts), " different values. To put ",
            "them into groups, use grouped_freq_table().")
  }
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
