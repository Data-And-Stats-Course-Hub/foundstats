#' Regression output: Model Summary, ANOVA table and Parameter Estimates
#'
#' Prints the three tables used in the course for a regression model saved
#' from `lm()`. The layout follows the `olsrr` output students have seen
#' before, but everything is computed in base R, so updates to other
#' packages cannot change it.
#'
#' * **Model Summary**: R, R-Squared, Adj. R-Squared, Pred R-Squared, RMSE,
#'   MSE and Coef. Var. The MSE is the Mean Square of the residuals in the
#'   ANOVA table, and RMSE is its square root.
#' * **ANOVA**: sums of squares, degrees of freedom, mean squares, the
#'   overall (omnibus) F statistic and its p-value (Sig.).
#' * **Parameter Estimates**: the estimated coefficients (Beta), standard
#'   errors, standardized coefficients (Std. Beta), t statistics, p-values
#'   (Sig) and confidence intervals (lower, upper).
#'
#' @param model A regression model saved from `lm()`, e.g.
#'   `my_model <- lm(Price ~ SqrFoot, data = Housing)`.
#' @param conf.level Confidence level for the coefficient intervals
#'   (default 0.95).
#'
#' @return The numbers behind the printout, returned invisibly. Parts can be
#'   pulled out by name, e.g. `result$rsq` or `result$coefficients`.
#' @seealso [vif_tol()] for collinearity diagnostics, `anova()` for the
#'   partial F test.
#' @examples
#' # mtcars is a data set that comes with R
#' mpg_model <- lm(mpg ~ wt, data = mtcars)
#' reg_output(mpg_model)
#'
#' mpg_model2 <- lm(mpg ~ wt + hp + disp, data = mtcars)
#' reg_output(mpg_model2)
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
              coefficients = coefs, conf.level = conf.level, n = n)
  class(out) <- "reg_output"
  out
}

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
#' @description `ols_regress_mod()` is the old name of `reg_output()`. It
#'   gives the same output, so code sheets that use the old name keep
#'   working (without needing the `olsrr` package).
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
