# foundstats

Base R functions for teaching **introductory statistics**: frequency tables,
descriptive statistics, Levene's test, correlation and regression output.

Every function is written in base R. Nothing depends on psych, olsrr, car,
qcc or epiDisplay, so updates to those packages can no longer change what
students see.

## Installing

Run this line once on each computer. It needs an internet connection but no
other packages.

```r
install.packages("https://data-and-stats-course-hub.github.io/foundstats/foundstats_0.1.0.tar.gz",
                 repos = NULL, type = "source")
```

Then, at the top of every R session or code sheet:

```r
library(foundstats)
```

## Functions

| Task | foundstats | Replaces |
|---|---|---|
| Frequency table (frequency, relative, percent, cumulative) | `freq_table(x)` | `table()` + `prop.table()` + `cumsum()` + `addmargins()` chains, `epiDisplay::tab1()` |
| Frequency table for a nominal variable (no cumulative columns) | `freq_table(x, cumulative = FALSE)` | `table()` + `prop.table()` |
| Grouped frequency table for a numeric variable with many values | `grouped_freq_table(x, width = 10)` | `cut()` + `seq()` + `table()` chains |
| Histogram with the same groups as the table | `grouped_histogram(x, width = 10)` | `hist()` with `breaks = seq()` and `right = FALSE` |
| Crosstabulation with totals or proportions | `crosstab(row, col, percent = "row")` | `addmargins(table())`, `prop.table(table(), 1)` |
| Pareto chart | `pareto_chart(x)` | `qcc::pareto.chart()` |
| Descriptive statistics | `describe_vars(data)` | `psych::describe()`, the `sapply(..., function(x) c(n = ..., ...))` block |
| Descriptive statistics by group | `describe_by(y, group)` | `psych::describeBy()`, the `by(..., function(x) {...})` block |
| Mode | `find_mode(x)` | the `getmode()` helper |
| Levene's test | `levene_test(y, group)` | `car::leveneTest(center = mean)` |
| Correlation matrix, n and p-values | `cor_matrix(data)` | `psych::corr.test()`, the sourced `cor_matrix.R` |
| Regression output | `reg_output(model)` | `library(olsrr)` + sourced `ols_regress_mod()` |
| Tolerance and VIF | `vif_tol(model)` | `olsrr::ols_vif_tol()` |

`freq_table()` and `crosstab()` are optional shortcuts. The base R commands
(`table()`, `prop.table()`, `addmargins()`, `cumsum()`) still work.

These stay in base R and need nothing extra: `t.test()`, `aov()`,
`TukeyHSD()`, `pairwise.t.test()`, `lm()`, `anova()` (partial F test),
`cor.test()`, `plot()`, `hist()` and `barplot()`.

### Before and after

```r
# Before
library(psych)
describeBy(bank$Salary, bank$Gender, fast = TRUE)
library(car)
leveneTest(y = bank$Salary, group = bank$Gender, center = mean)
library(olsrr)
source("ols_regress_mod.R")   # a separately sourced fix-up function
ols_regress_mod(model)
ols_vif_tol(model)

# After
library(foundstats)
describe_by(bank$Salary, bank$Gender)
levene_test(y = bank$Salary, group = bank$Gender)
reg_output(model)
vif_tol(model)
```

`ols_regress_mod()` is kept as another name for `reg_output()`, so code
written for a sourced `ols_regress_mod()` works once `library(olsrr)` and the
`source()` line are replaced by `library(foundstats)`.

## For instructors

* **Versions.** Use one release per term (e.g. `v0.1.0`) and do not change
  it during the term. Students install that exact file.
* **Tests.** `tests/testthat/` checks every function against known answers
  (olsrr, car and psych results on R's built-in `mtcars` data). Run
  `devtools::test()` before releasing a new version. If a change alters
  any output, a test fails.
* **Datasets.** This version has no datasets. Examples use data sets that
  come with R, such as `mtcars`.
