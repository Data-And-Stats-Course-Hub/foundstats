groups <- function(t) t[t$Category != "Total", ]

test_that("grouped_freq_table matches cut() with right = FALSE", {
  g <- groups(grouped_freq_table(mtcars$mpg, width = 5))
  tb <- table(cut(mtcars$mpg, seq(10, 35, 5), right = FALSE))
  expect_equal(g$Frequency, as.vector(tb))
  expect_equal(g$Relative, round(as.vector(prop.table(tb)), 4))
  expect_equal(g$Category[1], "10 to under 15")
})

test_that("a value on a boundary goes in the group that starts there", {
  g <- groups(grouped_freq_table(c(10, 19, 20, 30), width = 10))
  expect_equal(g$Category, c("10 to under 20", "20 to under 30", "30 to under 40"))
  expect_equal(g$Frequency, c(2, 1, 1))
})

test_that("decimal widths do not misplace values", {
  x <- c(0.1, 0.2, 0.3, 0.6, 0.7)
  g <- groups(grouped_freq_table(x, width = 0.1))
  expect_equal(g$Category[1], "0.1 to under 0.2")
  expect_equal(g$Frequency, c(1, 1, 1, 0, 0, 1, 1))
})

test_that("every value is counted, whatever the data look like", {
  for (x in list(mtcars$hp, mtcars$wt, mtcars$cyl, 5, c(3, 3, 3), c(-12, 0, 7),
                 c(0.00012, 0.00019), c(26700, 97000), 0)) {
    expect_equal(sum(groups(grouped_freq_table(x))$Frequency), length(x))
  }
})

test_that("large numbers are written in full", {
  g <- groups(grouped_freq_table(c(100000, 250000), width = 100000))
  expect_equal(g$Category, c("100,000 to under 200,000", "200,000 to under 300,000"))
})

test_that("missing values and wrong input give clear messages", {
  expect_message(g <- grouped_freq_table(c(1, 2, NA), width = 1), "1 missing")
  expect_equal(g$Frequency[nrow(g)], 2)
  expect_error(grouped_freq_table(c("a", "b")), "freq_table")
  expect_error(grouped_freq_table(mtcars$mpg, width = 0), "larger than 0")
  expect_error(grouped_freq_table(mtcars$mpg, width = "10"), "one number")
  expect_error(grouped_freq_table(mtcars$mpg, start = 20), "smallest value")
  expect_error(grouped_freq_table(mtcars$hp, width = 0.1), "larger width")
})

test_that("grouped_histogram matches the table", {
  pdf(NULL)
  on.exit(dev.off())
  for (w in c(2, 5, 10)) {
    h <- grouped_histogram(mtcars$mpg, width = w)
    expect_equal(h, grouped_freq_table(mtcars$mpg, width = w))
    br <- fs_group_breaks(mtcars$mpg, w)
    expect_equal(hist(mtcars$mpg, breaks = br, right = FALSE, plot = FALSE)$counts,
                 groups(h)$Frequency)
  }
})

test_that("freq_table points to grouped_freq_table for many values", {
  expect_message(freq_table(mtcars$mpg), "grouped_freq_table")
  expect_silent(freq_table(mtcars$cyl))
  expect_silent(freq_table(rownames(mtcars)))
})
