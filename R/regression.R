#' Regression Output for a Linear Model
#'
#' @description
#' Prints the Model Summary, ANOVA table and Parameter Estimates for a
#' regression model fitted with [lm()]. Everything is computed in base R.
#'
#' `ols_regress_mod()` is the earlier name of `reg_output()` and gives the
#' same result.
#'
#' @param model an object of class `"lm"`: a regression model saved from
#'   [lm()], e.g. `my_model <- lm(Price ~ SqrFoot, data = Housing)`. The
#'   model must include an intercept and must not use weights.
#' @param conf.level confidence level for the confidence intervals of the
#'   coefficients. A number between 0 and 1; the default is 0.95.
#' @param x an object of class `"reg_output"`, as returned by `reg_output()`.
#' @param ... further arguments passed to or from other methods (not used).
#'
#' @details
#' The printout has three tables.
#'
#' **Model Summary.** `R` is the square root of R-Squared, the correlation
#' between the observed and predicted values of the response.
#' `R-Squared` = SSR / SST. `Adj. R-Squared` = 1 - (1 - R-Squared)(n - 1) /
#' (n - k - 1), where n is the number of observations and k the number of
#' predictor terms. `Pred R-Squared` = 1 - PRESS / SST, where PRESS is the
#' sum of squared leave-one-out prediction errors. `MSE` = SSE / (n - k - 1),
#' the same value as the Residual Mean Square in the ANOVA table, and
#' `RMSE` is its square root. `Coef. Var` = 100 x RMSE / mean of the
#' response.
#'
#' **ANOVA.** Sums of squares, degrees of freedom and mean squares for the
#' regression, residual and total, with the overall F statistic for
#' H0: all slope coefficients are 0, and its p-value (`Sig.`).
#'
#' **Parameter Estimates.** For each term: the estimated coefficient
#' (`Beta`), its standard error, the standardized coefficient (`Std. Beta`),
#' the t statistic for H0: coefficient = 0, its two-sided p-value (`Sig`),
#' and the confidence interval (`lower`, `upper`) at level `conf.level`.
#' `Std. Beta` = Beta x (standard deviation of the x column) / (standard
#' deviation of the response); it is blank for the intercept.
#'
#' Factor (qualitative) predictors are entered as dummy variables, one row
#' per level other than the reference level. Rows with missing values are
#' dropped by [lm()] before the model is fitted.
#'
#' @section Interaction Terms:
#' For a model with interaction terms, `Std. Beta` for an interaction uses
#' the product column of the model matrix, in the same way as for any other
#' term. A model gives the same `Std. Beta` values whether it is written with
#' `*` (e.g. `y ~ a * b`) or with `:` (e.g. `y ~ a + b + a:b`).
#'
#' @return `reg_output()` returns an object of class `"reg_output"`, printed
#'   as the three tables described above. An object of class `"reg_output"`
#'   is a list containing the following components:
#' \item{r}{square root of R-Squared; correlation between the observed and
#'   predicted values of the response}
#' \item{rsq}{coefficient of determination, R-Squared}
#' \item{adjr}{adjusted R-Squared}
#' \item{prsq}{predicted R-Squared}
#' \item{rmse}{root mean square error}
#' \item{mse}{mean square error; the residual mean square}
#' \item{cv}{coefficient of variation (percent)}
#' \item{ssr}{regression sum of squares}
#' \item{sse}{error (residual) sum of squares}
#' \item{sst}{total sum of squares}
#' \item{df_model}{regression degrees of freedom}
#' \item{df_error}{residual degrees of freedom}
#' \item{df_total}{total degrees of freedom}
#' \item{msr}{regression mean square}
#' \item{f}{F statistic}
#' \item{p}{p-value for the F statistic}
#' \item{coefficients}{data frame with one row per term and the columns
#'   `Beta`, `Std.Error`, `Std.Beta`, `t`, `Sig`, `lower` and `upper`}
#' \item{conf.level}{confidence level used for `lower` and `upper`}
#' \item{n}{number of observations used to fit the model}
#' \item{dependent}{character; name of the response variable}
#' \item{predictors}{character vector; names of the predictor terms}
#' \item{model}{the input model}
#'
#'   `print()` returns its input `x` invisibly.
#'
#' @seealso [lm()] to fit the model; [vif_tol()] for collinearity
#'   diagnostics; [anova()] for the partial F test comparing two models;
#'   [predict.lm()] for predictions; [cor_matrix()] for correlations.
#'
#' @examples
#' # mtcars is a data set that comes with R
#' mpg_model <- lm(mpg ~ wt, data = mtcars)
#' reg_output(mpg_model)
#'
#' # multiple regression
#' mpg_model2 <- lm(mpg ~ wt + hp + disp, data = mtcars)
#' reg_output(mpg_model2)
#'
#' # a qualitative predictor (am: 0 = automatic, 1 = manual)
#' mtcars$am <- factor(mtcars$am, levels = c(0, 1),
#'                     labels = c("Automatic", "Manual"))
#' reg_output(lm(mpg ~ wt + am, data = mtcars))
#'
#' # 90% confidence intervals
#' reg_output(mpg_model2, conf.level = 0.90)
#'
#' # pull out parts of the result
#' result <- reg_output(mpg_model2)
#' result$rsq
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

  out <- list(r = sqrt(rsq), rsq = rsq, adjr = adjr, prsq = prsq,
              rmse = rmse, mse = mse, cv = cv,
              ssr = ssr, sse = sse, sst = sst,
              df_model = df_model, df_error = df_error, df_total = df_total,
              msr = msr, f = f, p = p_f,
              coefficients = coefs, conf.level = conf.level, n = n,
              dependent = deparse(stats::formula(model)[[2]]),
              predictors = attr(model$terms, "term.labels"),
              model = model)
  class(out) <- "reg_output"
  out
}

#' @rdname reg_output
#' @export
print.reg_output <- function(x, ...) {
  sp <- fs_sp()

  # ---- Model Summary -------------------------------------------------------
  a <- c("R", "R-Squared", "Adj. R-Squared", "Pred R-Squared")
  b <- c(fs_num(x$r), fs_num(x$rsq), fs_num(x$adjr), fs_num(x$prsq))
  d <- c("RMSE", "MSE", "Coef. Var", "")
  e <- c(fs_num(x$rmse), fs_num(x$mse), fs_num(x$cv), "")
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
  ss <- c(fs_num(x$ssr), fs_num(x$sse), fs_num(x$sst))
  dfs <- c(x$df_model, x$df_error, x$df_total)
  ms <- c(fs_num(x$msr), fs_num(x$mse))
  fv <- fs_num(x$f)
  pf <- fs_num(x$p, 4)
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

#' @rdname reg_output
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
