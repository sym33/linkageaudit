## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----audit--------------------------------------------------------------------
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"),
       local = TRUE)

demo <- employment_demo()
demo$source$minutes <- NULL
cohort <- audit_cohort(demo$source,
  audit_target("employment", "employed", c(0, 1), .04, binary = TRUE))

set.seed(932)
pilot <- audit_pilot(cohort, per_stratum = 2)
first <- audit_read(pilot, demo_review(pilot, demo))
sample <- audit_draw(audit_plan(first, budget = 90))
open <- head(audit_sheet(sample)$id, 3)
review <- audit_read(sample, demo_review(sample, demo, open))
report <- audit_estimate(review, material_change = .03)

## ----diagnosis----------------------------------------------------------------
knitr::kable(audit_results(report)[c("target", "estimate", "reviewed_unknown",
      "sensitivity_lower", "sensitivity_upper", "bounded_lower", "bounded_upper")],
      digits = 3)
knitr::kable(audit_diagnose(report)[c("target", "open_cases", "known_open_width",
      "unreviewed_max_width", "next_source_of_evidence")], digits = 3)

## ----followup-----------------------------------------------------------------
followup <- audit_followup(report, budget = 3, targets = "employment")
form <- audit_sheet(followup)
knitr::kable(form[c("id", "open_targets")])

## ----refine-------------------------------------------------------------------
index <- match(form$id, demo$reference$id)
form$value_employment <- demo$reference$value_employment[index]
form$evidence <- rep("Independent synthetic reference file", nrow(form))
refined <- audit_refine(followup, form)

cols <- c("target", "estimate", "reviewed_unknown", "bounded_lower",
          "bounded_upper", "assessment")
before <- audit_results(report)[cols]
after <- audit_results(refined)[cols]
knitr::kable(rbind(cbind(stage = "Primary", before),
                  cbind(stage = "Follow-up", after)), digits = 3)

