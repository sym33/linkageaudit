audit_budget <- function(result, budget, unit = c("cases", "minutes"),
                         margin = NULL, calibration = NULL, followup_minutes = NULL,
                         resolution_chance = NULL, simulations = 200L, reserve = 0) {
  unit <- match.arg(unit)
  positive_budget(budget, unit)
  cohort <- resumable_cohort(result)
  weighted <- vapply(cohort$targets, function(target) !is.null(target$case_weights), logical(1))
  if (length(cohort$models) || any(weighted) || anyDuplicated(cohort$outcomes)) {
    stop("Budget projections currently require ordinary scalar targets. Use audit_continue() or audit_followup() to plan this audit.")
  }
  if (any(result$estimates$evidence_conflict)) {
    stop("Resolve the evidence conflict before projecting an additional budget.")
  }
  stopifnot(is.numeric(simulations), length(simulations) == 1L, is.finite(simulations),
            simulations >= 2, simulations == floor(simulations),
            is.numeric(reserve), length(reserve) == 1L, is.finite(reserve),
            reserve >= 0, reserve < budget, unit == "minutes" || reserve == floor(reserve))
  planning_budget <- budget - reserve
  components <- component_estimates(result)
  if (is.null(margin)) margin <- components$material_change
  if (is.null(margin)) stop("Supply a material change margin in the units of each target.")
  targets <- cohort$names
  if (length(margin) == 1L && is.null(names(margin))) margin <- rep(margin, length(targets))
  if (!is.null(names(margin))) {
    if (!setequal(names(margin), targets) || anyDuplicated(names(margin))) stop("Invalid target margins.")
    margin <- margin[targets]
  }
  if (!is.numeric(margin) || length(margin) != length(targets) || any(!is.finite(margin) | margin < 0)) {
    stop("Supply a finite, nonnegative material change margin for every target.")
  }
  names(margin) <- targets
  result$material_change <- margin
  result$components <- apply_assessment(components, margin, result$reference)
  result$estimates <- build_audit_results(result)
  open_targets <- targets[result$estimates$assessment == "undetermined"]
  plans <- list(report_now = NULL)
  unavailable <- character()
  if (length(open_targets)) {
    new <- tryCatch(audit_continue(result, planning_budget, unit, calibrate_minutes = unit == "minutes"),
                    error = conditionMessage)
    if (is.character(new)) unavailable["sample_more"] <- new else plans$sample_more <- new
  } else {
    unavailable["sample_more"] <- "The current intervals settle all requested decisions."
  }

  costs <- followup_inputs(result, calibration, followup_minutes, resolution_chance, unit,
                            open_targets)
  if (length(open_targets) && is.null(costs$reason)) {
    for (strategy in c("targeted", "cheapest")) {
      label <- paste0("followup_", strategy)
      plans[label] <- list(audit_followup(
        result, planning_budget, unit, targets = open_targets, minutes = costs$minutes,
        resolution_chance = costs$chance, strategy = strategy))
      if (!length(plans[[label]]$index)) {
        unavailable[label] <- "No affordable eligible cases for the undecided targets."
        plans <- plans[setdiff(names(plans), label)]
      }
    }
  } else {
    reason <- if (length(open_targets)) costs$reason else "The current intervals settle all requested decisions."
    unavailable[c("followup_targeted", "followup_cheapest")] <- reason
  }
  report <- structure(list(actions = names(plans), unavailable = unavailable, plans = plans,
                          projections = NULL, targets = NULL, assumptions = costs$calibration,
                          timing_diagnostics = costs$timing$diagnostics,
                          additional_budget = budget, reserve = reserve, unit = unit, simulations = simulations,
                          current = result$estimates),
                      class = "linkage_audit_budget")
  if (!length(open_targets)) return(report)
  model <- projection_model(result)
  if (is.character(model)) {
    report$projection_issue <- model
    return(report)
  }
  report$diagnostics <- model$diagnostics
  report <- project_budget(report, result, model, costs)
  report
}

followup_inputs <- function(result, calibration, minutes, chance, unit, targets) {
  e <- result$evidence
  ids <- e$cases$id
  status <- e$cases$status
  timing <- NULL
  successes <- failures <- NULL
  if (is.null(calibration) && !is.null(result$followup_log)) {
    log <- result$followup_log
    calibration <- data.frame(status = status[match(log$id, ids)],
                              minutes = log$minutes,
                              resolved = log$open_targets == log$resolved_targets)
  }
  if (!is.null(calibration)) {
    if (is.data.frame(calibration) && !"minutes" %in% names(calibration)) {
      calibration$minutes <- rep(NA_real_, nrow(calibration))
    }
    if (!is.data.frame(calibration) || !all(c("status", "minutes", "resolved") %in% names(calibration)) ||
        anyNA(calibration$status) || !is.logical(calibration$resolved) || anyNA(calibration$resolved) ||
        !is.numeric(calibration$minutes) ||
        any(!is.na(calibration$minutes) & (!is.finite(calibration$minutes) | calibration$minutes <= 0))) {
      stop("Calibration requires status and a logical resolved field. Supplied minutes must be positive or missing.")
    }
    if (!nrow(calibration)) calibration <- NULL
  }
  if (is.null(chance) && is.null(calibration)) {
    return(list(reason = "Supply observed follow-up outcomes or an explicit resolution chance."))
  }
  if (unit == "minutes" && is.null(minutes) &&
      (is.null(calibration) || all(is.na(calibration$minutes)))) {
    return(list(reason = "Supply observed follow-up times or explicit planned follow-up minutes."))
  }
  if (!is.null(calibration)) {
    by_status <- split(seq_len(nrow(calibration)), calibration$status)
    rows <- lapply(status, function(h) {
      i <- by_status[[h]]
      if (length(i)) i else seq_len(nrow(calibration))
    })
    if (is.null(chance)) {
      successes <- vapply(rows, function(i) sum(calibration$resolved[i]), numeric(1))
      failures <- lengths(rows) - successes
      chance <- (successes + 0.5) / (successes + failures + 1)
    }
  }
  if (is.null(successes)) chance <- case_parameter(chance, ids, rep(NA_real_, length(ids)),
                                                   "resolution chance", 0, 1)
  if (unit == "minutes" && is.null(minutes)) {
    timing <- followup_timing(calibration, unique(status))
    open_mean <- vapply(timing$pools$open, mean, numeric(1))[status]
    resolved_mean <- vapply(timing$pools$resolved, mean, numeric(1))[status]
    minutes <- unname((1 - chance) * open_mean + chance * resolved_mean)
  } else if (!is.null(minutes)) {
    minutes <- case_parameter(minutes, ids, rep(NA_real_, length(ids)),
                              "follow-up minutes", 0, Inf, strictly_positive = TRUE)
  } else {
    minutes <- e$cases$minutes
  }
  required <- rowSums(open_case_width(e)[, match(targets, e$names), drop = FALSE]) > 0 &
    e$attempted == 0
  if (anyNA(chance[required]) || (unit == "minutes" && anyNA(minutes[required]))) {
    return(list(reason = "Supply planning inputs for every eligible open case."))
  }
  chance[is.na(chance)] <- 0
  minutes[is.na(minutes)] <- e$cases$minutes[is.na(minutes)]
  planned <- if (unit == "cases" && anyNA(minutes)) NULL else stats::setNames(minutes, ids)
  list(minutes = planned, chance = stats::setNames(chance, ids),
       calibration = calibration, timing = timing, successes = successes, failures = failures)
}

followup_timing <- function(calibration, statuses) {
  timed <- calibration[!is.na(calibration$minutes), ]
  outcome_pools <- function(resolved) {
    by_outcome <- timed[timed$resolved == resolved, ]
    local <- split(by_outcome$minutes, by_outcome$status)
    rows <- lapply(statuses, function(status) {
      if (length(local[[status]])) {
        list(minutes = local[[status]], source = "status_and_outcome")
      } else if (nrow(by_outcome)) {
        list(minutes = by_outcome$minutes, source = "pooled_same_outcome")
      } else {
        list(minutes = timed$minutes, source = "pooled_all_outcomes")
      }
    })
    list(pools = stats::setNames(lapply(rows, "[[", "minutes"), statuses),
         diagnostics = data.frame(status = statuses, resolved = resolved,
                                  source = vapply(rows, "[[", character(1), "source"),
                                  timed_attempts = vapply(statuses, function(status) {
                                    length(local[[status]])
                                  }, integer(1))))
  }
  open <- outcome_pools(FALSE)
  resolved <- outcome_pools(TRUE)
  list(pools = list(open = open$pools, resolved = resolved$pools),
       diagnostics = rbind(open$diagnostics, resolved$diagnostics))
}

print.linkage_audit_budget <- function(x, ...) {
  cat("Budget comparison under the planning assumptions\n")
  cat(x$additional_budget, " ", x$unit, " available, ", x$reserve, " reserved\n", sep = "")
  if (!is.null(x$projections)) print(x$projections, row.names = FALSE, ...)
  if (!is.null(x$projection_issue)) cat(x$projection_issue, "\n")
  if (length(x$unavailable)) print(x$unavailable)
  invisible(x)
}
