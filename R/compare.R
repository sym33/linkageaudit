audit_compare <- function(result, margin = result$material_change) {
  cohort <- resumable_cohort(result)
  comparison <- cohort$linkage
  if (is.null(comparison)) stop("Prepare the shared cohort with audit_linkage().")
  results <- audit_results(result)
  metrics <- comparison$metrics
  report <- metrics[metrics$metric != "exists", ]
  estimates <- results[match(report$target, results$target), ]
  exists <- metrics$target[metrics$metric == "exists"]
  den <- results[match(exists[report$group_no], results$target), ]
  population <- lengths(comparison$group_rows)[report$group_no]
  accepted <- vapply(seq_len(nrow(report)), function(i) {
    rows <- comparison$group_rows[[report$group_no[i]]]
    sum(!is.na(comparison$ids[rows, report$variant_no[i]]))
  }, integer(1))
  false <- report$metric == "false"
  for (column in c("estimate", "bounded_lower", "bounded_upper")) {
    den[[column]][false] <- (accepted / population)[false]
  }
  conditional <- cbind(
    estimate = estimates$estimate / den$estimate,
    lower = estimates$bounded_lower / den$bounded_upper,
    upper = ifelse(den$bounded_lower > 0, estimates$bounded_upper / den$bounded_lower,
                   ifelse(estimates$bounded_upper <= 0, 0, 1))
  )
  conditional <- pmin(pmax(conditional, 0), 1)
  conditional[!is.finite(den$estimate) | den$estimate <= 0, "estimate"] <- NA_real_
  conditional[den$bounded_upper <= 0, ] <- NA_real_
  rates <- data.frame(
    variant = colnames(comparison$ids)[report$variant_no], group = comparison$groups[report$group_no],
    metric = ifelse(false, "false_link", "missed_link"), population, accepted,
    denominator = ifelse(false, "accepted", "true_links"),
    denominator_estimate = population * den$estimate,
    denominator_lower = population * den$bounded_lower,
    denominator_upper = population * den$bounded_upper,
    cohort_rate = estimates$estimate, cohort_lower = estimates$bounded_lower,
    cohort_upper = estimates$bounded_upper, conditional,
    reviewed_unknown = estimates$reviewed_unknown, row.names = NULL
  )
  analysis <- comparison$statistics
  if (!is.null(analysis)) {
    margin <- target_setting(margin, cohort, "margin", minimum = 0)
    ref <- results[match(analysis$target, results$target), ]
    analysis$audited <- ref$estimate
    analysis$difference <- analysis$provisional - ref$estimate
    analysis$lower <- analysis$provisional - ref$bounded_upper
    analysis$upper <- analysis$provisional - ref$bounded_lower
    analysis$margin <- if (is.null(margin)) NA_real_ else unname(margin[analysis$target])
    analysis$assessment <- interval_margin(analysis$lower, analysis$upper, analysis$margin)
  }
  list(linkage = rates, analysis = analysis, level = result$level,
       simultaneous_level = result$simultaneous_level, reviewed = result$reviewed)
}

interval_margin <- function(lower, upper, margin) {
  ifelse(lower > margin, "material_increase", ifelse(upper < -margin, "material_decrease",
    ifelse(lower >= -margin & upper <= margin, "within_margin", "undetermined")))
}

audit_release <- function(result, releases, disclosure_limit, utility_margin) {
  estimates <- audit_results(result)
  required <- c("release", "disclosure_target", "utility_target", "published")
  if (!is.data.frame(releases) || !nrow(releases) || anyDuplicated(names(releases)) ||
      !all(required %in% names(releases)) || !is.character(releases$release) ||
      anyNA(releases$release) || any(!nzchar(releases$release)) || anyDuplicated(releases$release) ||
      !is.character(releases$disclosure_target) || !is.character(releases$utility_target) ||
      !all(c(releases$disclosure_target, releases$utility_target) %in% estimates$target) ||
      !is.numeric(releases$published) || any(!is.finite(releases$published))) {
    stop("Supply unique release names, registered disclosure and utility targets, and finite published estimates.")
  }
  stopifnot(is.numeric(disclosure_limit), length(disclosure_limit) == 1L,
            is.finite(disclosure_limit), disclosure_limit >= 0,
            is.numeric(utility_margin), length(utility_margin) == 1L,
            is.finite(utility_margin), utility_margin >= 0)
  risk <- estimates[match(releases$disclosure_target, estimates$target), ]
  utility <- estimates[match(releases$utility_target, estimates$target), ]
  error_lower <- releases$published - utility$bounded_upper
  error_upper <- releases$published - utility$bounded_lower
  disclosure <- ifelse(risk$bounded_upper <= disclosure_limit, "within_limit",
                       ifelse(risk$bounded_lower > disclosure_limit, "exceeds_limit", "undetermined"))
  analytic_use <- interval_margin(error_lower, error_upper, utility_margin)
  data.frame(releases[required], gain = risk$estimate, gain_lower = risk$bounded_lower,
             gain_upper = risk$bounded_upper, disclosure, error = releases$published - utility$estimate,
             error_lower, error_upper, utility = analytic_use,
             meets_both = disclosure == "within_limit" & analytic_use == "within_margin",
             simultaneous_level = if (is.null(result$simultaneous_level)) NA_real_ else result$simultaneous_level,
             row.names = NULL)
}
