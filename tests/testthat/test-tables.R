test_that("freq_table matches table() and prop.table()", {
  ft <- freq_table(mtcars$cyl)
  tb <- table(mtcars$cyl)
  k <- length(tb)
  expect_equal(ft$Frequency[1:k], as.vector(tb))
  expect_equal(ft$Relative[1:k], round(as.vector(prop.table(tb)), 4))
  expect_equal(ft$Cumulative[1:k], as.vector(cumsum(tb)))
  expect_equal(ft$Frequency[k + 1], 32)
  expect_equal(ft$Category[k + 1], "Total")
})

test_that("freq_table sorts", {
  ft <- freq_table(mtcars$carb, sort = "decreasing")
  f <- ft$Frequency[ft$Category != "Total"]
  expect_equal(f, sort(f, decreasing = TRUE))
})

test_that("freq_table can leave out the cumulative columns", {
  full <- freq_table(mtcars$cyl)
  ft <- freq_table(mtcars$cyl, cumulative = FALSE)
  expect_equal(names(ft), c("Category", "Frequency", "Relative", "Percent"))
  expect_equal(ft$Frequency, full$Frequency)
  expect_equal(ft$Percent, full$Percent)
  expect_false(any(grepl("Cum", capture.output(print(ft)))))
  expect_true(any(grepl("Cum.Freq", capture.output(print(full)))))
  expect_error(freq_table(mtcars$cyl, cumulative = "no"), "TRUE or FALSE")
})

test_that("crosstab matches table() with margins and proportions", {
  ct <- crosstab(mtcars$cyl, mtcars$gear)
  expect_equal(unclass(ct), unclass(addmargins(table(mtcars$cyl, mtcars$gear, dnn = NULL))))
  rp <- crosstab(mtcars$cyl, mtcars$gear, percent = "row")
  expect_equal(unname(rp[, "Sum"]), rep(1, 3))
  cp <- crosstab(mtcars$cyl, mtcars$gear, percent = "column")
  expect_equal(unname(cp["Sum", ]), rep(1, 3))
})

test_that("pareto_chart works on a variable or a table", {
  pdf(NULL)
  on.exit(dev.off())
  a <- capture.output(p1 <- pareto_chart(mtcars$carb))
  a <- capture.output(p2 <- pareto_chart(table(mtcars$carb)))
  expect_equal(p1, p2)
  expect_equal(p1$Cum.Percent[nrow(p1)], 100)
  expect_true(all(diff(p1$Frequency) <= 0))
})
