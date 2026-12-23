## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----audit--------------------------------------------------------------------
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"),
       local = TRUE)

demo <- employment_demo()
demo$source$minutes <- NULL
cohort <- audit_cohort(demo$source, audit_target("employment", "employed",
                                                c(0, 1), .035, binary = TRUE))
set.seed(702)
pilot <- audit_pilot(cohort, per_stratum = 2)
first <- audit_read(pilot, demo_review(pilot, demo))
sample <- audit_draw(audit_plan(first, budget = 90))
open <- head(audit_sheet(sample)$id, 3)
initial <- audit_estimate(audit_read(sample, demo_review(sample, demo, open)),
                          material_change = .02)
d <- audit_diagnose(initial)
knitr::kable(d[c("target", "open_cases", "known_open_width", "unreviewed_max_width",
                "certified_width", "next_source_of_evidence")], digits = 3)

## ----continuation-------------------------------------------------------------
additional <- audit_continue(initial, budget = 35, unit = "cases")
new_sample <- audit_draw(additional)
previous_ids <- c(audit_sheet(pilot)$id, audit_sheet(sample)$id)
stopifnot(!any(audit_sheet(new_sample)$id %in% previous_ids))
new_review <- audit_read(new_sample, demo_review(new_sample, demo))
updated <- audit_estimate(new_review)

cols <- c("target", "reviewed_unknown", "bounded_lower", "bounded_upper", "assessment")
knitr::kable(rbind(cbind(wave = "Main", audit_results(initial)[cols]),
                  cbind(wave = "Continued", audit_results(updated)[cols])), digits = 3)

## ----projection---------------------------------------------------------------
set.seed(706)
options <- audit_budget(initial, budget = 30, reserve = 5,
                        resolution_chance = .7, simulations = 40)
print(options)

