# linkageaudit

An R package for auditing the statistical consequences of record linkage.
Sample source records, including those without proposed links, and use
independently verified outcomes to estimate a cohort statistic. Compare
linkage rules, assess accuracy within a stated margin, and see how unresolved
reviews affect the conclusions. Use the same verified outcomes for multiple
analyses when they require the same fields.

## Installation from GitHub

```r
install.packages("remotes")
remotes::install_github("sym33/linkageaudit")
```

## First example

```r
source(system.file("examples/first-audit.R", package = "linkageaudit"))
vignette("first-audit", package = "linkageaudit")
```

The example uses a simulated employment-rate contrast to show which
conclusions a two-wave audit supports.

## Paper

Sariyar (2026). [linkageaudit: Sampling-based audits of linked data for
statistical analysis in R](https://arxiv.org/abs/2612.35426).
