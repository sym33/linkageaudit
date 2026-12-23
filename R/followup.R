open_case_width <- function(evidence) {
  ranges <- vapply(evidence$targets, function(target) diff(target$bounds), numeric(1))
  width <- sweep(abs(evidence$weights), 2L, ranges, "*")
  width[!is.na(evidence$values)] <- 0
  width
}

audit_diagnose <- function(result, components = FALSE) {
  stopifnot(inherits(result, "linkage_audit_result"), !is.null(result$evidence),
            is.logical(components), length(components) == 1L, !is.na(components))
  estimates <- reporting_bounds(result)
  width <- colSums(open_case_width(result$evidence))
  certified <- estimates$bounded_upper - estimates$bounded_lower
  support <- estimates$support_upper - estimates$support_lower
  unreviewed <- pmax(0, support - width)
  decided <- !needs_evidence(estimates)
  route <- ifelse(decided, "assessment_supported",
    ifelse(width > 2 * estimates$tolerance, "known_open_cases_limit_precision",
      ifelse(width > 0 & unreviewed > 0, "sampling_and_open_cases",
        ifelse(width > 0, "open_cases_only", "sampling_only"))))
  route[!decided & width == 0 & unreviewed == 0] <- "exact_cohort"
  diagnostics <- data.frame(target = estimates$target, reviewed = result$reviewed,
             population = result$population, open_cases = estimates$reviewed_unknown,
             known_open_width = width, unreviewed_max_width = unreviewed,
             certified_width = certified,
             best_width_after_known_followup = pmax(0, certified - width),
             precision_goal = 2 * estimates$tolerance,
             next_source_of_evidence = route, row.names = NULL)
  # A count constraint couples contributions from individual open cases.
  coupled <- unlist(lapply(result$count_domains, function(domain) domain$columns), use.names = FALSE)
  diagnostics$best_width_after_known_followup[coupled] <- NA_real_
  can_restrict <- coupled[diagnostics$next_source_of_evidence[coupled] == "known_open_cases_limit_precision"]
  diagnostics$next_source_of_evidence[can_restrict] <- ifelse(
    unreviewed[can_restrict] > 0, "sampling_and_open_cases", "open_cases_only")
  cohort <- result$cohort
  if (components || !length(cohort$models)) return(diagnostics)
  models <- model_results(result)
  goal <- model_precision(cohort)
  width <- models$bounded_upper - models$bounded_lower
  assessed <- !is.na(models$assessment)
  if (is.null(models$assessment)) assessed <- rep(FALSE, nrow(models))
  decided <- !is.na(goal) & width <= goal
  decided[assessed] <- models$assessment[assessed] != "undetermined"
  unreviewed <- result$reviewed < result$population
  open <- models$reviewed_unknown > 0
  route <- ifelse(decided, "assessment_supported",
             ifelse(open, if (unreviewed) "sampling_and_open_cases" else "open_cases_only",
                    if (unreviewed) "sampling_only" else "exact_cohort"))
  nonlinear <- data.frame(target = models$target, reviewed = result$reviewed,
    population = result$population, open_cases = models$reviewed_unknown,
    known_open_width = NA_real_, unreviewed_max_width = NA_real_, certified_width = width,
    best_width_after_known_followup = NA_real_, precision_goal = unname(goal),
    next_source_of_evidence = route)
  out <- rbind(diagnostics[!diagnostics$target %in% model_components(cohort), ], nonlinear)
  out <- out[match(report_names(cohort), out$target), , drop = FALSE]
  rownames(out) <- NULL
  out
}

model_precision <- function(cohort) {
  vapply(cohort$models, function(model) if (is.null(model$tolerance)) NA_real_ else 2 * model$tolerance,
         numeric(1))
}

needs_evidence <- function(estimates) {
  if (is.null(estimates$assessment)) return(!estimates$meets_tolerance)
  ifelse(is.na(estimates$assessment), !estimates$meets_tolerance,
         estimates$assessment == "undetermined")
}

case_parameter <- function(input, ids, default, name, min, max, strictly_positive = FALSE) {
  if (is.null(input)) return(default)
  if (!is.numeric(input) || length(input) == 0L || any(!is.finite(input)) ||
      any(input < min | input > max) || (strictly_positive && any(input <= 0))) {
    stop("Invalid ", name, ".")
  }
  if (length(input) == 1L && is.null(names(input))) return(rep(input, length(ids)))
  if (is.null(names(input)) || anyDuplicated(names(input)) ||
      !all(names(input) %in% ids)) stop("Supply ", name, " by reviewed case ID.")
  ii <- match(names(input), ids)
  default[ii] <- input
  default
}

audit_followup <- function(result, budget, unit = c("cases", "minutes"),
                           targets = NULL, minutes = NULL, resolution_chance = 1,
                           strategy = c("targeted", "random", "cheapest"), retry = FALSE) {
  unit <- match.arg(unit)
  strategy <- match.arg(strategy)
  stopifnot(inherits(result, "linkage_audit_result"), !is.null(result$evidence),
            is.numeric(budget), length(budget) == 1L, is.finite(budget), budget >= 0,
            unit == "minutes" || budget == floor(budget),
            is.logical(retry), length(retry) == 1L, !is.na(retry))
  e <- result$evidence
  estimates <- reporting_bounds(result)
  if (is.null(targets)) {
    open <- e$names[needs_evidence(estimates)]
    targets <- setdiff(open, model_components(result$cohort))
    if (length(result$cohort$models)) {
      models <- model_results(result)
      goal <- model_precision(result$cohort)
      width <- models$bounded_upper - models$bounded_lower
      assessed <- !is.na(models$assessment)
      if (is.null(models$assessment)) assessed <- rep(FALSE, nrow(models))
      choose <- vapply(result$cohort$models, function(model) any(model$component_names %in% open),
                       logical(1))
      choose[!is.na(goal)] <- width[!is.na(goal)] > goal[!is.na(goal)]
      choose[assessed] <- models$assessment[assessed] == "undetermined"
      targets <- c(targets, models$target[choose])
    }
  }
  models <- result$cohort$models
  selected_targets <- targets
  if (is.character(targets) && any(targets %in% names(models))) {
    targets <- unique(unlist(lapply(targets, function(name) {
      if (name %in% names(models)) models[[name]]$component_names else name
    })))
  }
  if (!is.character(targets) || anyDuplicated(targets) || !all(targets %in% e$names)) {
    stop("Follow-up targets must be names from the primary audit.")
  }
  ids <- e$cases$id
  cost_minutes <- case_parameter(minutes, ids, e$cases$minutes, "follow-up minutes",
                                 0, Inf, strictly_positive = TRUE)
  chance <- case_parameter(resolution_chance, ids, rep(1, length(ids)), "resolution chance",
                           0, 1)
  cost <- if (unit == "cases") rep(1, length(ids)) else cost_minutes
  width <- open_case_width(e)
  columns <- match(targets, e$names)
  potential <- if (length(columns)) {
    rowSums(sweep(width[, columns, drop = FALSE], 2L, estimates$tolerance[columns], "/"))
  } else {
    numeric(length(ids))
  }
  eligible <- potential > 0 & chance > 0 & (retry | e$attempted == 0L)
  if (anyNA(cost[eligible])) stop("Supply planned follow-up minutes or use a case budget.")
  priority <- potential * chance / cost
  available <- which(eligible & cost <= budget + 1e-9)
  order_idx <- switch(strategy,
    targeted = order(-priority[available], cost[available], ids[available]),
    random = if (length(available)) sample.int(length(available)) else integer(),
    cheapest = order(cost[available], ids[available])
  )
  queue <- available[order_idx]
  selected <- logical(length(queue))
  left <- budget
  for (i in seq_along(queue)) {
    payment <- cost[queue[i]]
    if (payment <= left + 1e-9) {
      selected[i] <- TRUE
      left <- left - payment
    }
  }
  index <- queue[selected]
  case_table <- e$cases[index, c("id", "group", "status", "proposed_id"), drop = FALSE]
  case_table$estimated_minutes <- cost_minutes[index]
  case_table$potential_scaled_width <- potential[index]
  case_table$resolution_chance <- chance[index]
  case_table$priority <- priority[index]
  case_table$open_targets <- vapply(index, function(i) {
    fields <- vapply(e$targets[width[i, ] > 0], outcome_key, character(1))
    fields[fields %in% result$cohort$linkage$metrics$outcome] <- "reference_status"
    paste(unique(fields), collapse = ", ")
  }, character(1))
  structure(list(result = result, index = index, cases = case_table, targets = selected_targets,
                 strategy = strategy, budget = budget, unit = unit, planned = sum(cost[index]),
                 maximum_width_gain = stats::setNames(colSums(width[index, , drop = FALSE]), e$names)),
            class = "linkage_audit_followup")
}

followup_sheet <- function(plan) {
  data <- plan$cases[c("id", "proposed_id", "open_targets", "estimated_minutes")]
  linkage <- plan$result$cohort$linkage
  if (!is.null(linkage)) {
    data$proposed_id <- NULL
    data$reference_status <- rep(NA_character_, nrow(data))
    data$verified_id <- rep(NA_character_, nrow(data))
  }
  data$minutes <- rep(NA_real_, nrow(data))
  data$evidence <- rep(NA_character_, nrow(data))
  outcomes <- unique(vapply(plan$result$evidence$targets, outcome_key, character(1)))
  for (name in setdiff(outcomes, linkage$metrics$outcome)) {
    data[[paste0("value_", name)]] <- rep(NA_real_, nrow(data))
  }
  data
}

audit_refine <- function(plan, reviews) {
  stopifnot(inherits(plan, "linkage_audit_followup"))
  if (is.character(reviews) && length(reviews) == 1L) {
    reviews <- utils::read.csv(reviews, colClasses = "character", check.names = FALSE,
                               na.strings = "", strip.white = TRUE)
  }
  result <- plan$result
  e <- result$evidence
  outcomes <- vapply(e$targets, outcome_key, character(1))
  linkage <- result$cohort$linkage
  fields <- paste0("value_", setdiff(outcomes, linkage$metrics$outcome))
  reference_fields <- if (!is.null(linkage)) c("reference_status", "verified_id")
  required <- c("id", "evidence", fields, reference_fields)
  if (!is.data.frame(reviews) || anyDuplicated(names(reviews)) ||
      !all(required %in% names(reviews))) stop("Follow-up sheet is missing required columns.")
  ids <- e$cases$id[plan$index]
  if (anyNA(reviews$id) || anyDuplicated(reviews$id) || !setequal(ids, as.character(reviews$id))) {
    stop("Provide exactly one record per selected follow-up ID.")
  }
  if (!length(ids)) return(result)
  columns <- unique(c(required, intersect("minutes", names(reviews))))
  reviews <- reviews[match(ids, as.character(reviews$id)), columns, drop = FALSE]
  minutes <- review_minutes(reviews)
  derived <- list()
  if (!is.null(linkage)) {
    verified <- as.character(reviews$verified_id)
    verified[!is.na(verified) & !nzchar(verified)] <- NA_character_
    known <- read_linkage_reference(reviews$reference_status, verified, followup = TRUE)
    if (any(known & e$decision[plan$index] != "unresolved")) {
      stop("Follow-up cannot replace a previously verified link status.")
    }
    derived <- linkage_review_values(result$cohort, e$index[plan$index], verified, known)
  }
  values <- do.call(cbind, lapply(outcomes, function(outcome) {
    if (outcome %in% names(derived)) return(derived[[outcome]])
    field <- paste0("value_", outcome)
    numeric_field(reviews[[field]], field)
  }))
  before <- e$values[plan$index, , drop = FALSE]
  got <- !is.na(values)
  if (any(got & !is.na(before))) stop("Follow-up cannot replace a previously verified value.")
  evidence_note <- trimws(as.character(reviews$evidence))
  if (any(is.na(evidence_note) | !nzchar(evidence_note))) {
    stop("Record the evidence checked or why each follow-up remained open.")
  }
  lower_gain <- upper_gain <- numeric(length(e$names))
  for (j in seq_along(e$names)) {
    target <- e$targets[[j]]
    y <- values[got[, j], j]
    if (any(y < target$bounds[1L] | y > target$bounds[2L]) ||
        ((target$binary || isTRUE(target$count)) && any(y != floor(y)))) {
      stop("Invalid follow-up value for target ", target$name, ".")
    }
    w <- e$weights[plan$index[got[, j]], j]
    a <- w * target$bounds[1L]
    b <- w * target$bounds[2L]
    actual <- w * y
    lower_gain[j] <- sum(actual - pmin(a, b))
    upper_gain[j] <- sum(pmax(a, b) - actual)
  }

  # The original confidence event also covers these exact case-level
  # substitutions. They never receive probability sample weights.
  if (any(got) && length(result$cohort$models)) {
    result$previous_glm_bounds <- model_results(result)[c("target", "bounded_lower", "bounded_upper")]
  }
  if (is.null(result$initial_estimates)) result$initial_estimates <- audit_results(result)
  result$components <- refine_intervals(component_estimates(result), lower_gain, upper_gain, colSums(got) > 0)
  next_values <- ifelse(got, values, before)
  result$evidence$values[plan$index, ] <- next_values
  result$evidence$attempted[plan$index] <- e$attempted[plan$index] + 1L
  if (!is.null(linkage) && any(known)) {
    index <- plan$index[known]
    result$evidence$verified_id[index] <- verified[known]
    result$evidence$decision[index] <- reference_decision(e$cases$proposed_id[index], verified[known], TRUE)
    result$decisions <- as.data.frame(table(phase = ifelse(e$second_stratum == 0L, "pilot", "second"),
                                           decision = result$evidence$decision))
  }
  missing <- is.na(result$evidence$values) & e$weights != 0
  result$components$reviewed_unknown <- colSums(missing)
  restore <- which(colSums(got) > 0)
  result <- restore_sample_estimates(result, restore)
  attempts <- data.frame(round = if (is.null(result$followup_log)) 1L else max(result$followup_log$round) + 1L,
                         id = ids, minutes = minutes, evidence = evidence_note,
                         open_targets = plan$cases$open_targets,
                         resolved_targets = vapply(seq_along(ids), function(i) {
                           fields <- outcomes[got[i, ]]
                           fields[fields %in% linkage$metrics$outcome] <- "reference_status"
                           paste(unique(fields), collapse = ", ")
                         }, character(1)))
  result$followup_log <- rbind(result$followup_log, attempts)
  result$followup_rounds <- rbind(result$followup_rounds, data.frame(
    strategy = plan$strategy, unit = plan$unit, budget = plan$budget, planned = plan$planned,
    attempts = length(ids), resolved = sum(rowSums(got) > 0L),
    minutes_recorded = sum(!is.na(minutes)), observed_minutes = sum(minutes, na.rm = TRUE)
  ))
  result$estimates <- build_audit_results(result)
  result
}

restore_sample_estimates <- function(result, columns) {
  e <- result$evidence
  wave <- e$second_stratum
  if (!length(columns) || is.null(wave)) return(result)
  cohort <- result$cohort
  pilot <- e$index[wave == 0L]
  remaining <- lapply(cohort$rows, setdiff, y = pilot)
  remaining <- remaining[lengths(remaining) > 0L]
  allocation <- e$allocation
  if (is.null(allocation)) {
    allocation <- data.frame(stratum = names(remaining), remaining = lengths(remaining),
                             n = tabulate(wave, nbins = length(remaining)))
  }
  sampled <- split(seq_len(sum(wave > 0L)), allocation$stratum[wave[wave > 0L]])
  design <- list(pilot = list(sample = list(index = pilot)), remaining = remaining,
                 allocation = allocation)
  levels <- audit_levels(cohort, result$level)
  for (j in columns) {
    fields <- c("sensitivity_lower", "sensitivity_upper")
    if (result$components$reviewed_unknown[j] == 0L) {
      fields <- c(fields, "estimate", "approx_lower", "approx_upper")
    }
    fit <- estimate_target(j, cohort, e$index, e$values[, j], sampled, design, levels[j], result$estimator)
    result$components[j, fields] <- fit[fields]
  }
  result
}

refine_intervals <- function(estimates, lower_gain, upper_gain, changed) {
  estimates$support_lower <- estimates$support_lower + lower_gain
  estimates$support_upper <- estimates$support_upper - upper_gain
  estimates$bounded_lower <- pmax(estimates$support_lower, estimates$bounded_lower + lower_gain)
  estimates$bounded_upper <- pmin(estimates$support_upper, estimates$bounded_upper - upper_gain)
  scale <- pmax(1, abs(estimates$support_lower), abs(estimates$support_upper))
  conflict <- estimates$bounded_lower > estimates$bounded_upper + 1e-10 * scale
  estimates$evidence_conflict <- estimates$evidence_conflict | conflict
  estimates$bounded_lower[conflict] <- estimates$support_lower[conflict]
  estimates$bounded_upper[conflict] <- estimates$support_upper[conflict]
  estimates$bounded_upper <- pmax(estimates$bounded_upper, estimates$bounded_lower)
  sample_only <- c("estimate", "sensitivity_lower", "sensitivity_upper", "approx_lower", "approx_upper")
  estimates[changed, sample_only] <- NA_real_
  exact <- changed & abs(estimates$support_upper - estimates$support_lower) <=
    32 * .Machine$double.eps * scale
  estimates$estimate[exact] <- estimates$support_lower[exact]
  estimates$meets_tolerance <- estimates$bounded_upper - estimates$bounded_lower <= 2 * estimates$tolerance
  if (!is.null(estimates$material_change)) estimates <- assess_change(estimates)
  estimates
}

print.linkage_audit_followup <- function(x, ...) {
  cat("Follow-up (", x$strategy, ")\n", nrow(x$cases), " cases, ", x$planned,
      " of ", x$budget, " ", x$unit, " planned\n", sep = "")
  print(x$cases, row.names = FALSE, ...)
  invisible(x)
}
