#' Levene's test for equality (homogeneity) of variances
#'
#' Tests H0: all groups have the same population variance, against Ha: at
#' least one group's variance is different. Use it before an independent
#' t test to decide between the equal-variances and unequal-variances
#' versions.
#'
#' The test is a one-way ANOVA on the absolute distances of each value from
#' its group mean (`center = "mean"`, the course default) or group median
#' (`center = "median"`). The output has the same layout as
#' `car::leveneTest()`.
#'
#' @param y The numeric (dependent) variable, e.g. `BankSalaries$Salary`.
#' @param group The grouping (independent) variable, e.g.
#'   `BankSalaries$Gender`.
#' @param center `"mean"` (default) or `"median"`. Writing `center = mean`
#'   without quotes, as in the `car` package, also works.
#'
#' @return An ANOVA-style table with the degrees of freedom, the F value and
#'   its p-value (`Pr(>F)`).
#' @examples
#' # mtcars is a data set that comes with R; am is 0 = automatic, 1 = manual
#' mtcars$am <- factor(mtcars$am, levels = c(0, 1),
#'                     labels = c("Automatic", "Manual"))
#' levene_test(y = mtcars$mpg, group = mtcars$am)
#' @export
levene_test <- function(y, group, center = "mean") {
  center_name <- if (is.function(center)) deparse(substitute(center)) else center
  if (is.function(center)) {
    if (identical(center, mean)) center_name <- "mean"
    if (identical(center, stats::median)) center_name <- "median"
  }
  if (!center_name %in% c("mean", "median")) {
    fs_stop("'center' must be \"mean\" or \"median\".")
  }
  fs_check_numeric(y, "y")
  fs_check_vector(group, "group")
  if (length(y) != length(group)) {
    fs_stop("'y' and 'group' must come from the same data set ",
            "(they have different numbers of values).")
  }
  if (!is.factor(group)) group <- factor(group)
  valid <- stats::complete.cases(y, group)
  if (!all(valid)) message(sum(!valid), " row(s) with missing values were left out.")
  y <- y[valid]
  group <- droplevels(group[valid])
  if (nlevels(group) < 2) fs_stop("'group' must have at least 2 groups.")

  fun <- if (center_name == "mean") mean else stats::median
  centers <- tapply(y, group, fun)
  resp <- abs(y - centers[group])
  table <- stats::anova(stats::lm(resp ~ group))[, c(1, 4, 5)]
  rownames(table)[2] <- " "
  attr(table, "heading") <- paste0(
    "Levene's Test for Homogeneity of Variance (center = ", center_name, ")")
  table
}
