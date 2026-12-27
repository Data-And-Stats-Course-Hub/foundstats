#' Regression Output Tables
#'
#' @description
#' Takes a regression model fitted with [lm()] and prints three tables for
#' interpreting it: the Model Summary, the ANOVA table and the Parameter
#' Estimates. All calculations use base R only.
#'
#' @param model the regression model to report, saved from [lm()]. For
#'   example, `my_model <- lm(Price ~ SqrFoot, data = Housing)`. The model
#'   needs an intercept, and weighted models are not supported.
#' @param conf.level the confidence level for the intervals around each
#'   coefficient, as a proportion. Defaults to 0.95 (95% intervals).
#' @param x the result of `reg_output()`, to print.
#' @param ... not used; included because `print()` methods require it.
#'
#' @details
#' **Reading the output**
#'
#' In the formulas below, n is the number of observations and k is the
#' number of x terms in the model (each dummy variable counts as one term).
#'
#' *Model Summary*
#' * `R`: how closely the predicted values of y from the model follow the
#'   actual values of y, measured as the correlation between the two. It
#'   runs from 0 (no relationship) to 1 (the predictions match y exactly)
#'   and is the square root of R-Squared. In simple linear regression it
#'   equals the size of the correlation between x and y, without its sign.
#' * `R-Squared`: the share of the variation in y explained by the model,
#'   SSR / SST.
#' * `Adj. R-Squared`: R-Squared adjusted for the number of x terms,
#'   1 - (1 - R-Squared) x (n - 1) / (n - k - 1). Use it to compare models
#'   with different numbers of x terms.
#' * `Pred R-Squared`: how well the model predicts observations it was not
#'   fitted to. Each observation is left out in turn and predicted from the
#'   others; the squared prediction errors are added up (PRESS) and
#'   Pred R-Squared = 1 - PRESS / SST.
#' * `MSE`: the variance of the residuals, SSE / (n - k - 1). It equals the
#'   Residual Mean Square in the ANOVA table.
#' * `RMSE`: the square root of MSE, also called the standard error of the
#'   estimate. It is roughly how far the actual values of y typically fall
#'   from the values the model predicts, in the same units as y. Smaller is
#'   better. For example, in `lm(mpg ~ wt, data = mtcars)`, RMSE = 3.046
#'   means the model's predicted fuel economy is typically off by about
#'   3 miles per gallon.
#' * `Coef. Var`: RMSE as a percent of the mean of y.
#'
#' *ANOVA*
#'
#' Splits the total variation in y (SST) into the part the model explains
#' (SSR, Regression) and the part it does not (SSE, Residual), each with its
#' degrees of freedom (k, n - k - 1 and n - 1) and mean square. `F` = MSR /
#' MSE tests whether the model as a whole is useful (H0: every slope is 0),
#' and `Sig.` is its p-value.
#'
#' *Parameter Estimates*
#'
#' One row per term. `Beta` is the estimated coefficient and `Std. Error`
#' its standard error. `t` = Beta / Std. Error tests H0: this coefficient
#' is 0, and `Sig` is the two-sided p-value. `lower` and `upper` give the
#' confidence interval at the level set by `conf.level`.
#'
#' A qualitative x variable stored as a factor appears as one dummy row per
#' category except its reference category. Use [relevel()] to change the
#' reference category. Rows of data with a missing value in any variable of
#' the model are left out by [lm()] before fitting.
#'
#' @section Standardized coefficients (Std. Beta):
#' `Std. Beta` puts the slopes on a common scale so they can be compared
#' across x variables measured in different units:
#' Std. Beta = Beta x (standard deviation of that x column) / (standard
#' deviation of y). It is left blank for the intercept. Dummy variables and
#' interaction terms are treated like any other column of x values, so a
#' model has the same Std. Beta values however its formula is written
#' (`y ~ a * b` or `y ~ a + b + a:b`).
#'
#' @return A list of class `"reg_output"`. Printing it shows the three
#'   tables. Each part can also be taken out by name, for example
#'   `result$anova`:
#' \item{model_summary}{named numbers for the Model Summary: `R`,
#'   `R_Squared`, `Adj_R_Squared`, `Pred_R_Squared`, `RMSE`, `MSE` and
#'   `Coef_Var`}
#' \item{anova}{the ANOVA table as a data frame, with rows `Regression`,
#'   `Residual` and `Total` and columns `Sum_of_Squares`, `DF`,
#'   `Mean_Square`, `F` and `Sig`}
#' \item{coefficients}{the Parameter Estimates as a data frame, one row per
#'   term, with columns `Beta`, `Std.Error`, `Std.Beta`, `t`, `Sig`,
#'   `lower` and `upper`}
#' \item{conf_level}{the confidence level used for `lower` and `upper`}
#' \item{n_obs}{the number of observations the model was fitted to}
#' \item{response}{the name of the y variable}
#' \item{predictors}{the x terms as written in the model formula}
#' \item{model}{the [lm()] model that was supplied}
#'
#' @seealso [lm()] to fit a model, [vif_tol()] to check multicollinearity,
#'   [anova()] to compare a reduced and a full model (partial F test),
#'   [predict()] for predictions, and [cor_matrix()] for correlations.
#'
#' @examples
#' # mtcars is a data set that comes with R
#' # Simple linear regression: fuel economy (mpg) and car weight (wt)
#' mpg_model <- lm(mpg ~ wt, data = mtcars)
#' reg_output(mpg_model)
#'
#' # Multiple regression
#' mpg_model2 <- lm(mpg ~ wt + hp + disp, data = mtcars)
#' reg_output(mpg_model2)
#'
#' # A qualitative x variable (am: 0 = automatic, 1 = manual)
#' mtcars$am <- factor(mtcars$am, levels = c(0, 1),
#'                     labels = c("Automatic", "Manual"))
#' reg_output(lm(mpg ~ wt + am, data = mtcars))
#'
#' # 90% confidence intervals instead of 95%
#' reg_output(mpg_model2, conf.level = 0.90)
#'
#' # Save the output to use one table or number later
#' result <- reg_output(mpg_model2)
#' result$model_summary["Adj_R_Squared"]
#' result$anova
#' result$coefficients
#' @export
reg_output <- function(model, conf.level = 0.95) {
  fs_check_lm(model)
  if (!is.numeric(conf.level) || length(conf.level) != 1 ||
      conf.level <= 0 || conf.level >= 1) {
    fs_stop("'conf.level' must be a number between 0 and 1, e.g. 0.95.")
  }
  if (!is.null(model$weights)) {
    fs_stop("Weighted regression is not covered by reg_output().")
  }

  smry <- summary(model)
  y <- stats::model.response(stats::model.frame(model))
  n <- length(y)
  int <- attr(model$terms, "intercept") == 1
  if (!int) fs_stop("reg_output() needs a model with an intercept.")

  # ANOVA quantities
  sse <- sum(stats::residuals(model)^2)
  sst <- sum((y - mean(y))^2)
  ssr <- sst - sse
  df_error <- model$df.residual
  df_total <- n - 1
  df_model <- df_total - df_error
  if (df_model < 1) fs_stop("The model needs at least one x variable.")
  msr <- ssr / df_model
  mse <- sse / df_error
  f <- msr / mse
  p_f <- stats::pf(f, df_model, df_error, lower.tail = FALSE)

  # Model summary
  rsq <- ssr / sst
  adjr <- 1 - (1 - rsq) * df_total / df_error
  rmse <- sqrt(mse)
  cv <- rmse / mean(y) * 100
  h <- stats::hatvalues(model)
  press <- sum((stats::residuals(model) / (1 - h))^2)
  prsq <- 1 - press / sst

  # Parameter estimates (aliased coefficients are kept as NA)
  betas <- stats::coef(model)
  k <- length(betas)
  cf <- smry$coefficients
  se <- tv <- pv <- stats::setNames(rep(NA_real_, k), names(betas))
  se[rownames(cf)] <- cf[, 2]
  tv[rownames(cf)] <- cf[, 3]
  pv[rownames(cf)] <- cf[, 4]
  ci <- matrix(NA_real_, k, 2, dimnames = list(names(betas), c("lower", "upper")))
  ci_ok <- stats::confint.lm(model, level = conf.level)
  ci[rownames(ci_ok), ] <- ci_ok

  X <- stats::model.matrix(model)
  sbeta <- stats::setNames(rep(NA_real_, k), names(betas))
  slopes <- setdiff(names(betas)[!is.na(betas)], "(Intercept)")
  sbeta[slopes] <- betas[slopes] * apply(X[, slopes, drop = FALSE], 2, stats::sd) /
    stats::sd(y)

  coefs <- data.frame(Beta = betas, Std.Error = se, Std.Beta = sbeta,
                      t = tv, Sig = pv, lower = ci[, 1], upper = ci[, 2])

  out <- list(
    model_summary = c(R = sqrt(rsq), R_Squared = rsq, Adj_R_Squared = adjr,
                      Pred_R_Squared = prsq, RMSE = rmse, MSE = mse,
                      Coef_Var = cv),
    anova = data.frame(
      Sum_of_Squares = c(ssr, sse, sst),
      DF = c(df_model, df_error, df_total),
      Mean_Square = c(msr, mse, NA),
      F = c(f, NA, NA),
      Sig = c(p_f, NA, NA),
      row.names = c("Regression", "Residual", "Total")
    ),
    coefficients = coefs,
    conf_level = conf.level,
    n_obs = n,
    response = deparse(stats::formula(model)[[2]]),
    predictors = attr(model$terms, "term.labels"),
    model = model
  )
  class(out) <- "reg_output"
  out
}

#' @rdname reg_output
#' @export
print.reg_output <- function(x, ...) {
  sp <- fs_sp()

  # ---- Model Summary -------------------------------------------------------
  a <- c("R", "R-Squared", "Adj. R-Squared", "Pred R-Squared")
  ms_ <- x$model_summary
  b <- c(fs_num(ms_[["R"]]), fs_num(ms_[["R_Squared"]]),
         fs_num(ms_[["Adj_R_Squared"]]), fs_num(ms_[["Pred_R_Squared"]]))
  d <- c("RMSE", "MSE", "Coef. Var", "")
  e <- c(fs_num(ms_[["RMSE"]]), fs_num(ms_[["MSE"]]), fs_num(ms_[["Coef_Var"]]), "")
  w1 <- max(nchar(a)); w2 <- max(nchar(b)); w3 <- max(nchar(d)); w4 <- max(nchar(e))
  w5 <- w1 + w2 + w3 + w4 + 28
  cat(fs_centre("Model Summary", w5), "\n")
  cat(strrep("-", w5), "\n")
  for (i in seq_along(a)) {
    cat(fs_left(a[i], w1), sp, sp, sp, fs_right(b[i], w2), sp, sp,
        fs_left(d[i], w3), sp, sp, sp, fs_right(e[i], w4), "\n")
  }
  cat(strrep("-", w5), "\n")
  cat(" RMSE: Root Mean Square Error", "\n", "MSE: Mean Square Error", "\n\n")

  # ---- ANOVA ---------------------------------------------------------------
  av <- x$anova
  ss <- fs_num(av$Sum_of_Squares)
  dfs <- av$DF
  ms <- fs_num(av$Mean_Square[1:2])
  fv <- fs_num(av$F[1])
  pf <- fs_num(av$Sig[1], 4)
  w7 <- nchar("Regression"); w8 <- max(nchar(c("Squares", ss)))
  w9 <- max(nchar(c("DF", dfs))); w10 <- max(nchar(c("Mean Square", ms)))
  w11 <- max(nchar(c("F", fv))); w12 <- max(nchar(c("Sig.", pf)))
  w <- w7 + w8 + w9 + w10 + w11 + w12 + 21
  cat(fs_centre("ANOVA", w), "\n")
  cat(strrep("-", w), "\n")
  cat(fs_right("", w7), sp, fs_right("Sum of", w8), sp, fs_right("", w9), sp,
      fs_right("", w10), sp, fs_right("", w11), sp, fs_right("", w12), "\n")
  cat(fs_right("", w7), sp, fs_right("Squares", w8), sp, fs_right("DF", w9), sp,
      fs_right("Mean Square", w10), sp, fs_centre("F", w11), sp,
      fs_right("Sig.", w12), "\n")
  cat(strrep("-", w), "\n")
  cat(fs_left("Regression", w7), sp, fs_right(ss[1], w8), sp, fs_right(dfs[1], w9),
      sp, fs_right(ms[1], w10), sp, fs_right(fv, w11), sp, fs_right(pf, w12), "\n")
  cat(fs_left("Residual", w7), sp, fs_right(ss[2], w8), sp, fs_right(dfs[2], w9),
      sp, fs_right(ms[2], w10), sp, fs_right("", w11), sp, fs_right("", w12), "\n")
  cat(fs_left("Total", w7), sp, fs_right(ss[3], w8), sp, fs_right(dfs[3], w9),
      sp, fs_right("", w10), sp, fs_right("", w11), sp, fs_right("", w12), "\n")
  cat(strrep("-", w), "\n\n")

  # ---- Parameter Estimates -------------------------------------------------
  cf <- x$coefficients
  show <- function(v) ifelse(is.na(v), "", fs_num(v))
  vars <- rownames(cf)
  cols <- list(show(cf$Beta), show(cf$Std.Error), show(cf$Std.Beta),
               show(cf$t), show(cf$Sig), show(cf$lower), show(cf$upper))
  heads <- c("Beta", "Std. Error", "Std. Beta", "t", "Sig", "lower", "upper")
  w13 <- max(nchar(c("model", vars)))
  ws <- mapply(function(h, v) max(nchar(c(h, v))), heads, cols)
  w21 <- w13 + sum(ws) + 29
  cat(fs_centre("Parameter Estimates", w21), "\n")
  cat(strrep("-", w21), "\n")
  cat(fs_right("model", w13), sp, fs_right("Beta", ws[1]), sp,
      fs_right("Std. Error", ws[2]), sp, fs_right("Std. Beta", ws[3]), sp,
      fs_centre("t", ws[4]), sp, fs_centre("Sig", ws[5]), sp,
      fs_right("lower", ws[6]), sp, fs_right("upper", ws[7]), "\n")
  cat(strrep("-", w21), "\n")
  for (i in seq_along(vars)) {
    cat(fs_right(vars[i], w13))
    for (j in seq_along(cols)) cat("", sp, fs_right(cols[[j]][i], ws[j]))
    cat("", "\n")
  }
  cat(strrep("-", w21), "\n")
  if (any(is.na(cf$Beta))) {
    cat("Note: blank rows are x variables R dropped because they are an exact",
        "\ncombination of other x variables in the model.\n")
  }
  invisible(x)
}

#' Alternative name for reg_output()
#'
#' Gives the same result as [reg_output()].
#'
#' @inheritParams reg_output
#' @return The same as [reg_output()].
#' @keywords internal
#' @export
ols_regress_mod <- function(model, conf.level = 0.95) {
  reg_output(model, conf.level = conf.level)
}

#' Collinearity diagnostics: Tolerance and VIF
#'
#' For each x variable in a regression model, Tolerance = 1 - R-squared from
#' regressing that x variable on the other x variables, and
#' VIF = 1 / Tolerance. A low tolerance (high VIF) means that x variable is
#' strongly related to the other x variables (multicollinearity).
#'
#' @param model A regression model saved from `lm()` with at least one
#'   x variable.
#'
#' @return A data frame with one row per x variable: Variables, Tolerance
#'   and VIF.
#' @examples
#' mpg_model2 <- lm(mpg ~ wt + hp + disp, data = mtcars)
#' vif_tol(mpg_model2)
#' @export
vif_tol <- function(model) {
  fs_check_lm(model)
  X <- stats::model.matrix(model)
  X <- X[, colnames(X) != "(Intercept)", drop = FALSE]
  X <- X[, colnames(X) %in% names(stats::coef(model))[!is.na(stats::coef(model))],
         drop = FALSE]
  p <- ncol(X)
  if (p == 0) fs_stop("The model has no x variables.")
  tol <- numeric(p)
  for (j in seq_len(p)) {
    if (p == 1) {
      tol[j] <- 1
    } else {
      fit <- stats::lm.fit(cbind(1, X[, -j, drop = FALSE]), X[, j])
      ssres <- sum(fit$residuals^2)
      sstot <- sum((X[, j] - mean(X[, j]))^2)
      tol[j] <- ssres / sstot
    }
  }
  data.frame(Variables = colnames(X), Tolerance = tol, VIF = 1 / tol)
}
