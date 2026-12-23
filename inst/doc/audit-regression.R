## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----models-------------------------------------------------------------------
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"),
       local = TRUE)

demo <- model_demo()
employment <- audit_glm("employment", linked_y ~ group + age,
  family = "binomial", scenarios = list(list(group = "A"), list(group = "B")),
  tolerance = .05)
events <- audit_glm("events", linked_events ~ group + offset(log(exposure)),
  family = "negbin", contrast = "groupB", cap = 8, size = 2, tolerance = .15)

cohort <- audit_cohort(demo$source, list(employment, events))
cohort

## ----review-------------------------------------------------------------------
set.seed(934)
pilot <- audit_pilot(cohort)
pilot_review <- audit_read(pilot, demo_review(pilot, demo))
sample <- audit_draw(audit_plan(pilot_review, budget = 100))
main_review <- audit_read(sample, demo_review(sample, demo))
report <- audit_estimate(main_review,
                         material_change = c(employment = .05, events = .15))
cols <- c("target", "family", "scale", "naive", "estimate",
          "bounded_lower", "bounded_upper", "approx_lower", "approx_upper")
knitr::kable(audit_results(report)[cols], digits = 3)

## ----diagnosis----------------------------------------------------------------
d <- audit_diagnose(report)
knitr::kable(d[c("target", "open_cases", "certified_width",
                "precision_goal", "next_source_of_evidence")], digits = 3)

## ----joint--------------------------------------------------------------------
demo <- predictor_review_demo()
fit_formula <- linked_employment ~ group + qualification
outcome_only <- audit_glm("outcome_only", fit_formula,
  contrast = "qualification", outcome = "employment")
joint <- audit_glm("joint", fit_formula,
  contrast = "qualification", outcome = "employment",
  verify_predictors = list(qualification = c(0, 1)))
joint_cohort <- audit_cohort(demo$source, list(outcome_only, joint))

set.seed(305)
pilot <- audit_pilot(joint_cohort, per_stratum = 5)
names(audit_sheet(pilot))
checked <- audit_read(pilot, demo_review(pilot, demo))
set.seed(306)
draw <- audit_draw(audit_plan(checked, budget = 360))
fit <- audit_estimate(audit_read(draw, demo_review(draw, demo)), material_change = .25)

## ----joint-results------------------------------------------------------------
joint_results <- audit_glm_estimate(fit)
all_cases <- audit_draw(audit_plan(checked, budget = nrow(demo$source)))
reference <- audit_glm_estimate(audit_estimate(audit_read(all_cases, demo_review(all_cases, demo))))
joint_results$complete_reference <- reference$estimate[match(joint_results$target, reference$target)]
fields <- c("target", "naive", "estimate", "approx_lower", "approx_upper",
            "complete_reference", "estimator", "assessment")
knitr::kable(joint_results[fields], digits = 3, row.names = FALSE)

## ----external-precision-------------------------------------------------------
set.seed(381)
n <- 900L
education <- rbinom(n, 1L, .45)
employment <- rbinom(n, 1L, plogis(-1 + 1.4 * education))
assignment <- seq_len(n)
wrong <- sample(assignment, 180L)
assignment[wrong] <- c(wrong[-1L], wrong[1L])
linked <- data.frame(source = seq_len(n), target = n + assignment,
                     education, employment = employment[assignment])

assumed_precision <- c(1, .9, .8, .7)
slopes <- vapply(assumed_precision, function(q) {
  fit <- linkage_weighted_glm(employment ~ education, linked, precision = q,
    source_id = "source", linked_id = "target", family = "binomial")
  unname(coef(fit)["education"])
}, numeric(1))
reference <- coef(glm(employment ~ education, family = binomial()))["education"]
knitr::kable(data.frame(assumed_precision, log_odds_coefficient = slopes,
                       fully_linked_reference = unname(reference)), digits = 3)

