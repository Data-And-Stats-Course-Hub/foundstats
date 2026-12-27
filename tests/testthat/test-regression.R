# Reference values were produced by olsrr::ols_regress() and
# olsrr::ols_vif_tol() (olsrr 0.7.1) on R's built-in mtcars data, Dec 2026.
m <- lm(mpg ~ wt + hp + disp, data = mtcars)
res <- reg_output(m)

test_that("Model Summary and ANOVA match olsrr", {
  expect_equal(unname(res$model_summary),
               c(0.9093053076, 0.8268361425, 0.808282872, 0.7678952553,
                 2.638930213, 6.963952669, 13.1351325), tolerance = 1e-8)
  expect_equal(names(res$model_summary),
               c("R", "R_Squared", "Adj_R_Squared", "Pred_R_Squared",
                 "RMSE", "MSE", "Coef_Var"))
  expect_equal(res$anova$F[1], 44.56551986, tolerance = 1e-8)
  expect_equal(res$anova$Sig[1], 8.649587715e-11, tolerance = 1e-6)
  expect_equal(res$anova$DF, c(3, 28, 31))
  expect_equal(rownames(res$anova), c("Regression", "Residual", "Total"))
})

test_that("MSE in the Model Summary equals the ANOVA residual mean square", {
  expect_equal(res$model_summary[["MSE"]], res$anova$Mean_Square[2])
  expect_equal(res$anova$Mean_Square[2], res$anova$Sum_of_Squares[2] / res$anova$DF[2])
  expect_equal(res$model_summary[["RMSE"]], sqrt(res$model_summary[["MSE"]]))
})

test_that("Parameter Estimates match olsrr", {
  cf <- res$coefficients
  expect_equal(cf$Beta, c(37.10550527, -3.800890583, -0.03115655083,
                          -0.0009370090815), tolerance = 1e-8)
  expect_equal(cf$Std.Error, c(2.110815245, 1.066190639, 0.0114357943,
                               0.01034974486), tolerance = 1e-8)
  expect_equal(cf$Std.Beta[-1], c(-0.6170635035, -0.3544385116, -0.01926873779),
               tolerance = 1e-8)
  expect_true(is.na(cf$Std.Beta[1]))
})

test_that("VIF and Tolerance match olsrr", {
  v <- vif_tol(m)
  expect_equal(v$VIF, c(4.844617526, 2.736632692, 7.32451715), tolerance = 1e-8)
  expect_equal(v$Tolerance, 1 / v$VIF)
  expect_equal(v$Variables, c("wt", "hp", "disp"))
})

test_that("reg_output() returns class reg_output with the model details", {
  expect_s3_class(res, "reg_output")
  expect_equal(res$response, "mpg")
  expect_equal(res$n_obs, 32)
  expect_equal(res$predictors, c("wt", "hp", "disp"))
  expect_identical(res$model, m)
})

test_that("ols_regress_mod() is the same as reg_output()", {
  expect_equal(unclass(ols_regress_mod(m)), unclass(res))
})

test_that("Printout has the three sections and no AIC/SBC/MAE", {
  out <- capture.output(print(res))
  expect_true(any(grepl("Model Summary", out)))
  expect_true(any(grepl("ANOVA", out)))
  expect_true(any(grepl("Parameter Estimates", out)))
  expect_false(any(grepl("AIC|SBC|MAE", out)))
})

test_that("Helpful errors", {
  expect_error(reg_output(mtcars), "lm\\(\\)")
  expect_error(vif_tol("x"), "lm\\(\\)")
})
