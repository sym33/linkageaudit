library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"))

demo <- predictor_review_demo()
formula <- linked_employment ~ group + qualification
check <- audit_glm("joint", formula, contrast = "qualification", outcome = "employment",
                   verify_predictors = list(qualification = c(0, 1)))
fixed <- audit_glm("outcome_only", formula, contrast = "qualification", outcome = "employment")
cohort <- audit_cohort(demo$source, list(check, fixed))

set.seed(305)
pilot <- audit_pilot(cohort, per_stratum = 5)
template <- audit_sheet(pilot)
stopifnot(identical(grep("^value_", names(template), value = TRUE),
                    c("value_employment", "value_qualification")))
pilot <- audit_read(pilot, demo_review(pilot, demo))
set.seed(306)
draw <- audit_draw(audit_plan(pilot, 360))
form <- demo_review(draw, demo)
invalid <- form
invalid$value_qualification[1L] <- 2
stopifnot(inherits(try(audit_read(draw, invalid), silent = TRUE), "try-error"))
reviews <- audit_read(draw, form)
result <- audit_estimate(reviews, material_change = .25)
joint <- audit_glm_estimate(result, "joint")
only_y <- audit_glm_estimate(result, "outcome_only")
stopifnot(joint$estimator == "calibrated_review", joint$verified_predictors == "qualification",
          joint$reviewed_unknown == 0L, joint$approx_lower < joint$estimate,
          joint$estimate < joint$approx_upper, joint$assessment == "undetermined",
          only_y$estimator == "difference_score",
          is.na(audit_results(result)$verified_predictors[audit_results(result)$target == "outcome_only"]))

# The exponential calibration matches the provisional score totals.
model <- result$cohort$models$joint
strata <- linkageaudit:::verified_glm_strata(result)
calibrated <- linkageaudit:::verified_glm_weights(result, model, strata)
e <- result$evidence
stopifnot(all(calibrated$weights > 0),
          max(abs(crossprod(calibrated$weights, calibrated$auxiliary))) < 1e-4)
for (stratum in strata) {
  stopifnot(abs(sum(calibrated$weights[stratum$rows]) - length(stratum$population)) < 1e-8)
}
review_only <- audit_glm_estimate(audit_estimate(reviews, estimator = "review_only"), "joint")
stopifnot(review_only$estimator == "review_weighted", is.finite(review_only$approx_upper))

# Solve the verified objective independently in the original coordinates.
x_proxy <- model.matrix(~ group + qualification, demo$source)
verified <- transform(demo$source, qualification = demo$reference$value_qualification)
x_true <- model.matrix(~ group + qualification, verified)
y <- demo$reference$value_employment
objective <- function(beta) {
  eta <- drop(x_true %*% beta)
  mean(log1p(exp(eta)) - y * eta) + .05 * mean(drop(x_proxy %*% beta)^2) / 2
}
truth <- optim(numeric(ncol(x_true)), objective, method = "BFGS", control = list(reltol = 1e-12))$par[3L]
stopifnot(joint$bounded_lower <= truth, joint$bounded_upper >= truth,
          abs(joint$estimate - truth) < abs(only_y$estimate - truth))

# A follow-up can fill just the missing predictor and recover the original fit.
open_form <- form
open_form$value_qualification[1L] <- NA
initial <- audit_estimate(audit_read(draw, open_form))
open <- audit_glm_estimate(initial, "joint")
stopifnot(open$reviewed_unknown == 1L, is.na(open$estimate),
          open$bounded_lower <= joint$bounded_lower, joint$bounded_upper <= open$bounded_upper)
followup <- audit_followup(initial, budget = 1, targets = "joint")
followup_form <- audit_sheet(followup)
stopifnot(identical(followup_form$id, form$id[1L]))
followup_form$value_qualification <- form$value_qualification[1L]
followup_form$evidence <- "Independent qualification record"
updated <- audit_glm_estimate(audit_refine(followup, followup_form), "joint")
stopifnot(isTRUE(all.equal(updated$estimate, joint$estimate)),
          isTRUE(all.equal(updated$bounded_lower, joint$bounded_lower)),
          isTRUE(all.equal(updated$bounded_upper, joint$bounded_upper)))

census <- audit_draw(audit_continue(result, nrow(demo$source) - result$reviewed))
census_result <- audit_glm_estimate(audit_estimate(audit_read(census, demo_review(census, demo))), "joint")
stopifnot(census_result$estimator == "census", abs(census_result$estimate - truth) < 1e-5,
          census_result$bounded_lower == census_result$estimate,
          census_result$approx_upper == census_result$estimate)

stopifnot(inherits(try(audit_cohort(demo$source, audit_glm("interaction",
  linked_employment ~ group * qualification, verify_predictors = list(qualification = c(0, 1)))),
  silent = TRUE), "try-error"))

# Both supported count families use the verified predictor and outcome.
demo$source$linked_count <- 2L * demo$source$linked_employment + demo$source$qualification
demo$reference$value_count <- 2L * y + verified$qualification
for (family in c("poisson", "negbin")) {
  count <- audit_glm("counts", linked_count ~ group + qualification, family = family,
                     contrast = "qualification", cap = 3, size = 2, outcome = "count",
                     verify_predictors = list(qualification = c(0, 1)))
  count_cohort <- audit_cohort(demo$source, count)
  count_pilot <- audit_pilot(count_cohort, per_stratum = 0)
  count_pilot <- audit_read(count_pilot, audit_sheet(count_pilot))
  sample <- audit_draw(audit_plan(count_pilot, nrow(demo$source)))
  complete <- audit_glm_estimate(audit_estimate(audit_read(sample, demo_review(sample, demo))))
  objective_count <- function(beta) {
    mu <- exp(drop(x_true %*% beta))
    y <- demo$reference$value_count
    log_likelihood <- if (family == "poisson") dpois(y, mu, log = TRUE) else dnbinom(y, size = 2, mu = mu, log = TRUE)
    -mean(log_likelihood) + .05 * mean(drop(x_proxy %*% beta)^2) / 2
  }
  reference <- optim(numeric(ncol(x_true)), objective_count, method = "BFGS", control = list(reltol = 1e-12))$par[3L]
  stopifnot(complete$estimator == "census", abs(complete$estimate - reference) < 1e-5)
}
