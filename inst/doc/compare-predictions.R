## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----specifications-----------------------------------------------------------
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"),
       local = TRUE)

demo <- model_demo()
focus <- audit_brier("age_minus_group", proxy = "linked_y", prediction = "p_age",
                     tolerance = .02, compare = "p_group", outcome = "employment")
targets <- list(focus,
  audit_brier("age_brier", "linked_y", "p_age", .02, outcome = "employment"),
  audit_brier("group_brier", "linked_y", "p_group", .02, outcome = "employment"))
cohort <- audit_cohort(demo$source, targets)

## ----reviews------------------------------------------------------------------
set.seed(772)
pilot <- audit_pilot(cohort, per_stratum = 3)
first <- audit_read(pilot, demo_review(pilot, demo))
sample <- audit_draw(audit_plan(first, budget = 240, unit = "minutes"))
names(audit_sheet(sample))
review <- audit_read(sample, demo_review(sample, demo))

## ----comparison---------------------------------------------------------------
report <- audit_estimate(review, material_change = c(age_minus_group = .02),
                         reference = c(age_minus_group = 0))
results <- audit_results(report)
paired <- results[results$target == "age_minus_group", ]
cols <- c("target", "prediction", "compare", "naive", "estimate",
          "bounded_lower", "bounded_upper", "assessment")
knitr::kable(results[cols], digits = 3)

## ----bound-method-------------------------------------------------------------
other <- audit_estimate(review, material_change = c(age_minus_group = .02),
                        reference = c(age_minus_group = 0),
                        weighted_bounds = "concentration")
one <- function(result) {
  out <- audit_results(result)
  out[out$target == "age_minus_group", c("bounded_lower", "bounded_upper", "assessment")]
}
knitr::kable(rbind(cbind(method = "Hybrid", one(report)),
                  cbind(method = "Concentration", one(other))), digits = 3)

