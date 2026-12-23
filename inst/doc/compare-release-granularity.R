## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----prepare------------------------------------------------------------------
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"), local = TRUE)
source(system.file("examples/release-fixture.R", package = "linkageaudit"), local = TRUE)
demo <- release_demo()

age_band <- function(decade, width) 20L + width * ((decade - 20L) %/% width)
widths <- c(decades = 10L, two_bands = 20L, pooled = 40L)
releases <- lapply(widths, function(width) {
  data.frame(area = demo$synthetic$area, age = age_band(demo$synthetic$decade, width),
             support = demo$synthetic$support)
})

## ----freeze-------------------------------------------------------------------
people <- demo$source
people$baseline <- as.integer(people$area == "A")
guess_columns <- paste0("guess_", names(releases))
utility <- numeric(length(releases))
for (i in seq_along(releases)) {
  release <- releases[[i]]
  rates <- with(release, tapply(support, list(area, age), mean))
  band <- age_band(people$decade, widths[[i]])
  rate <- rates[cbind(match(people$area, rownames(rates)),
                      match(band, colnames(rates)))]
  people[[guess_columns[i]]] <- ifelse(is.na(rate) | rate == .5, people$baseline,
                                       as.integer(rate > .5))

  # With a pooled age band (labelled 20), this uses the all-age area rates.
  age_20_to_39 <- release[release$age < 40, ]
  area_rate <- with(age_20_to_39, tapply(support, area, mean))
  utility[i] <- area_rate[["A"]] - area_rate[["B"]]
}

disclosure_limit <- .10
utility_limit <- .10

## ----targets------------------------------------------------------------------
gain_targets <- paste0("gain_", names(releases))
targets <- lapply(seq_along(releases), function(i) {
  audit_brier(gain_targets[i], proxy = "linked_support", prediction = "baseline",
              compare = guess_columns[i], tolerance = disclosure_limit,
              outcome = "training_support")
})
targets[[length(targets) + 1L]] <- audit_target(
  "training_support", proxy = "linked_support", bounds = c(0, 1), binary = TRUE,
  tolerance = utility_limit, contrast = c(A = 1, B = -1)
)
cohort <- audit_cohort(people, targets)

set.seed(451)
pilot <- audit_pilot(cohort, per_stratum = 6)
names(audit_sheet(pilot))
pilot_checked <- audit_read(pilot, demo_review(pilot, demo))

## ----audit--------------------------------------------------------------------
run_audit <- function(budget) {
  plan <- audit_plan(pilot_checked, budget = budget, unit = "cases")
  draw <- audit_draw(plan)
  checked <- audit_read(draw, demo_review(draw, demo))
  audit_estimate(checked, simultaneous = TRUE)
}

set.seed(452)
report <- run_audit(1400)

## ----compare------------------------------------------------------------------
evaluate_releases <- function(report) {
  fixed <- data.frame(release = c("Ten-year bands", "Two wider bands", "Pooled age"),
                      disclosure_target = gain_targets, utility_target = "training_support",
                      published = utility)
  audit_release(report, fixed, disclosure_limit, utility_limit)
}

display <- function(result) {
  interval <- function(lower, upper) sprintf("[%.1f, %.1f]", 100 * lower, 100 * upper)
  data.frame(Release = result$release,
             `Gain (pp)` = round(100 * result$gain, 1),
             `Gain interval (pp)` = interval(result$gain_lower, result$gain_upper),
             Disclosure = result$disclosure,
             `Error (pp)` = round(100 * result$error, 1),
             `Error interval (pp)` = interval(result$error_lower, result$error_upper),
             Utility = result$utility, check.names = FALSE)
}

result <- evaluate_releases(report)
knitr::kable(display(result), digits = 1, row.names = FALSE)

## ----smaller-audit------------------------------------------------------------
set.seed(453)
small <- evaluate_releases(run_audit(400))
knitr::kable(display(small), digits = 1, row.names = FALSE)

## ----check-reference----------------------------------------------------------
truth <- demo$reference$value_training_support[match(people$id, demo$reference$id)]
gain_truth <- vapply(guess_columns, function(column) {
  mean(people[[column]] == truth) - mean(people$baseline == truth)
}, numeric(1))
gap_truth <- mean(truth[people$group == "A"]) - mean(truth[people$group == "B"])
knitr::kable(data.frame(Release = result$release,
                       `Reference gain (pp)` = 100 * gain_truth,
                       `Reference utility error (pp)` = 100 * (utility - gap_truth),
                       check.names = FALSE), digits = 1, row.names = FALSE)

## ----check-arithmetic, include=FALSE------------------------------------------
complete <- evaluate_releases(run_audit(nrow(people)))
stopifnot(isTRUE(all.equal(complete$gain, unname(gain_truth))),
          isTRUE(all.equal(complete$error, utility - gap_truth)),
          all(result$gain_lower <= gain_truth & gain_truth <= result$gain_upper),
          all(result$error_lower <= utility - gap_truth & utility - gap_truth <= result$error_upper),
          identical(which(result$meets_both), 2L), !any(small$meets_both))

## ----replay, eval=FALSE-------------------------------------------------------
# sapply(c(400, 1200, 1400), function(budget) {
#   supported <- vapply(seq_len(100), function(i) {
#     set.seed(1000 + i)
#     evaluate_releases(run_audit(budget))$meets_both
#   }, logical(length(releases)))
#   setNames(rowSums(supported), names(releases))
# })

