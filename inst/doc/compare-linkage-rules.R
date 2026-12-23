## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----register-----------------------------------------------------------------
library(linkageaudit)
source(system.file("examples/release-fixture.R", package = "linkageaudit"), local = TRUE)
demo <- linkage_demo()
release <- release_comparison_demo(demo)
release$data$minutes <- NULL

gap <- audit_target("training_support", "balanced_support", c(0, 1),
                    tolerance = .075, contrast = c(A = 1, B = -1), binary = TRUE)
cohort <- audit_linkage(
  release$data,
  proposals = c(strict = "strict_id", balanced = "balanced_id", inclusive = "inclusive_id"),
  targets = c(list(gap), release$targets),
  outcomes = list(training_support = c(strict = "strict_support", balanced = "balanced_support",
                                       inclusive = "inclusive_support")),
  subgroups = c("A", "B")
)

## ----draw---------------------------------------------------------------------
set.seed(511)
pilot <- audit_pilot(cohort, per_stratum = 6)
names(audit_sheet(pilot))
first <- audit_read(pilot, demo_linkage_review(pilot, demo))

run_audit <- function(strategy, budget = 1700) {
  set.seed(512)
  draw <- audit_draw(audit_plan(first, budget = budget, strategy = strategy))
  checked <- audit_read(draw, demo_linkage_review(draw, demo))
  audit_estimate(checked, material_change = c(training_support = .075))
}
report <- run_audit("targeted")

## ----compare------------------------------------------------------------------
comparison <- audit_compare(report)
percent <- function(x) round(100 * x, 1)
interval <- function(lower, upper) sprintf("[%.1f, %.1f]", 100 * lower, 100 * upper)
metrics <- comparison$linkage
knitr::kable(data.frame(
  Rule = metrics$variant, Scope = ifelse(is.na(metrics$group), "All", metrics$group),
  Error = metrics$metric, Denominator = metrics$denominator,
  `Rate (%)` = percent(metrics$estimate), `Interval (%)` = interval(metrics$lower, metrics$upper),
  check.names = FALSE
), row.names = FALSE)

## ----analyses-----------------------------------------------------------------
analysis <- comparison$analysis
knitr::kable(data.frame(
  Rule = analysis$variant, `Area contrast (pp)` = percent(analysis$provisional),
  `Deviation (pp)` = percent(analysis$difference),
  `Interval (pp)` = interval(analysis$lower, analysis$upper),
  Assessment = analysis$assessment, check.names = FALSE
), row.names = FALSE)

## ----release------------------------------------------------------------------
choice <- audit_release(report, release$releases, disclosure_limit = .10, utility_margin = .10)
knitr::kable(data.frame(
  Release = choice$release, `Disclosure gain (pp)` = percent(choice$gain),
  `Gain interval (pp)` = interval(choice$gain_lower, choice$gain_upper),
  `Utility error (pp)` = percent(choice$error),
  `Error interval (pp)` = interval(choice$error_lower, choice$error_upper),
  `Meets both criteria` = choice$meets_both, check.names = FALSE
), row.names = FALSE)

## ----allocation---------------------------------------------------------------
proportional <- run_audit("proportional")
knitr::kable(data.frame(
  Rule = analysis$variant,
  Targeted = analysis$assessment,
  Proportional = audit_compare(proportional)$analysis$assessment
), row.names = FALSE)

## ----replay, eval=FALSE-------------------------------------------------------
# sapply(c("targeted", "proportional"), function(strategy) {
#   plan <- audit_plan(first, budget = 1700, strategy = strategy)
#   sum(vapply(seq_len(50), function(i) {
#     set.seed(600 + i)
#     draw <- audit_draw(plan)
#     checked <- audit_read(draw, demo_linkage_review(draw, demo))
#     replay <- audit_estimate(checked, material_change = c(training_support = .075))
#     rules <- audit_compare(replay)$analysis
#     releases <- audit_release(replay, release$releases, .10, .10)
#     rules$assessment[rules$variant == "balanced"] == "within_margin" &&
#       releases$meets_both[releases$release == "Two wider bands"]
#   }, logical(1)))
# })

## ----verify-results, include=FALSE--------------------------------------------
stopifnot(identical(which(analysis$assessment == "within_margin"), 2L),
          identical(which(choice$meets_both), 2L),
          sum(report$evidence$cases$group %in% c("A", "B")) == sum(release$data$group %in% c("A", "B")),
          all(audit_compare(proportional)$analysis$assessment == "undetermined"),
          !any(audit_release(proportional, release$releases, .10, .10)$meets_both))

