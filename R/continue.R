resumable_cohort <- function(result) {
  if (!inherits(result, "linkage_audit_result") || is.null(result$cohort)) {
    stop("Recompute the audit with audit_estimate() to include its source cohort.")
  }
  result$cohort
}

positive_budget <- function(budget, unit) {
  stopifnot(is.numeric(budget), length(budget) == 1L, is.finite(budget), budget > 0,
            unit == "minutes" || budget == floor(budget))
}

audit_continue <- function(result, budget, unit = c("cases", "minutes"),
                           strategy = c("targeted", "proportional", "unmatched"),
                           calibrate_minutes = FALSE) {
  unit <- match.arg(unit)
  strategy <- match.arg(strategy)
  positive_budget(budget, unit)
  cohort <- resumable_cohort(result)
  e <- result$evidence
  if (length(e$index) == nrow(cohort$data)) stop("All source units have already been sampled.")
  sample <- structure(list(cohort = cohort, index = e$index, phase = "pilot"),
                      class = "linkage_audit_sample")
  past <- structure(list(sample = sample, decision = e$decision, minutes = e$minutes,
                         values = e$values, verified_id = e$verified_id),
                    class = "linkage_audit_reviews")
  already <- if (unit == "cases") length(e$index) else {
    costs <- ifelse(is.na(e$minutes), e$cases$minutes, e$minutes)
    if (anyNA(costs)) stop("Supply observed or planned costs for past cases, or use a case budget.")
    sum(costs)
  }
  plan <- audit_plan(past, already + budget, unit, strategy,
                     calibrate_minutes = calibrate_minutes)
  margin <- result$material_change
  if (is.null(margin) && !is.null(result$estimates$material_change)) {
    margin <- stats::setNames(result$estimates$material_change, e$names)
    margin <- margin[!is.na(margin) & names(margin) %in% report_names(cohort)]
  }
  level <- if (is.null(result$simultaneous_level)) result$level else result$simultaneous_level
  plan$continuation <- list(budget = budget, level = level, estimator = result$estimator,
                            simultaneous = !is.null(result$simultaneous_level),
                            material_change = margin, reference = result$reference,
                            weighted_bounds = result$weighted_bounds, attempted = e$attempted,
                            followup_log = result$followup_log, followup_rounds = result$followup_rounds,
                            history = c(result$primary_history, list(audit_results(result))))
  plan
}
