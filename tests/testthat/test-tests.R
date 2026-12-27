# Reference values from car::leveneTest(center = mean) and
# psych::describeBy(fast = TRUE) on R's built-in mtcars data, Dec 2026.
cars <- mtcars
cars$am <- factor(cars$am, levels = c(0, 1), labels = c("Automatic", "Manual"))

test_that("levene_test matches car::leveneTest(center = mean)", {
  lv <- levene_test(y = cars$mpg, group = cars$am)
  expect_equal(lv[1, "F value"], 5.920953829, tolerance = 1e-8)
  expect_equal(lv[1, "Pr(>F)"], 0.02113344842, tolerance = 1e-8)
  expect_equal(lv$Df, c(1, 30))
  expect_match(attr(lv, "heading"), "center = mean")
})

test_that("levene_test accepts center = mean without quotes", {
  expect_equal(levene_test(cars$mpg, cars$am, center = mean),
               levene_test(cars$mpg, cars$am, center = "mean"))
})

test_that("describe_by matches psych::describeBy", {
  d <- describe_by(cars$mpg, cars$am, digits = 10)
  expect_equal(d$mean, c(17.14736842, 24.39230769), tolerance = 1e-9)
  expect_equal(d$sd, c(3.833966386, 6.166503809), tolerance = 1e-9)
  expect_equal(d$n, c(19, 13))
  expect_equal(rownames(d), c("Automatic", "Manual"))
  expect_equal(d$range, c(14.0, 18.9))
  expect_equal(names(d), c("n", "mean", "sd", "median", "min", "max", "range", "se"))
})

test_that("describe_vars counts only non-missing values", {
  x <- c(1, 2, 3, NA)
  d <- suppressMessages(describe_vars(x))
  expect_equal(d$n, 3)
  expect_equal(d$mean, 2)
  expect_message(describe_vars(x), "Missing")
})

test_that("describe_vars skips text columns", {
  expect_message(d <- describe_vars(iris), "Skipped")
  expect_equal(nrow(d), 4)
})

test_that("find_mode returns all modes", {
  expect_equal(find_mode(c(2, 2, 4, 4, 5)), c(2, 4))
  expect_equal(find_mode(c("a", "b", "b")), "b")
  expect_message(find_mode(1:5), "No mode")
})

test_that("cor_matrix gives r, n and p", {
  cm <- cor_matrix(mtcars[, c("mpg", "wt")])
  expect_equal(cm$r[1, 2], round(cor(mtcars$mpg, mtcars$wt), 3))
  expect_equal(cm$n, 32)
  expect_error(cor_matrix(iris), "numeric")
})
