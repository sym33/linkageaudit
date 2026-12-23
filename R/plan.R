pilot_variances <- function(cohort, pilot, remaining) {
  strata <- names(remaining)
  specifications <- lapply(seq_along(cohort$targets), function(j) {
    list(j = j, weights = cohort$weights[, j], tolerance = cohort$targets[[j]]$tolerance)
  })
  for (model in cohort$models) {
    if (is.null(model$planning_weights)) next
    j <- match(model$component_names, cohort$names)
    specifications[j] <- rep(list(NULL), length(j))
    specifications[[j[1L]]] <- list(j = j[1L], weights = model$planning_weights,
                                     tolerance = model$tolerance)
  }
  target_variances <- lapply(Filter(Negate(is.null), specifications), function(spec) {
    j <- spec$j
    target <- cohort$targets[[j]]
    residual <- (pilot$values[, j] - cohort$proxy[pilot$sample$index, j]) / spec$tolerance
    observed <- residual[!is.na(residual)]
    floor_variance <- (diff(target$bounds) / spec$tolerance / 10)^2
    pooled <- if (length(observed) > 1L) max(stats::var(observed), floor_variance) else floor_variance
    weighted <- residual * spec$weights[pilot$sample$index]
    errors <- split(weighted, cohort$data$stratum[pilot$sample$index])
    vapply(strata, function(h) {
      values <- errors[[h]]
      values <- values[!is.na(values)]
      df <- max(0L, length(values) - 1L)
      sum_squares <- if (df > 0L) df * stats::var(values) else 0
      prior <- pooled * mean(spec$weights[remaining[[h]]]^2)
      (sum_squares + 2 * prior) / (df + 2)
    }, numeric(1))
  })
  do.call(cbind, target_variances)
}

budget_allocation <- function(score, size, cost, base, available) {
  left <- available - sum(base * cost)
  while (any(base < size & cost <= left + 1e-9)) {
    eligible <- base < size & cost <= left + 1e-9
    gain <- rep(-Inf, length(base))
    gain[eligible] <- score[eligible] / (base[eligible] * (base[eligible] + 1) * cost[eligible])
    best <- which.max(gain)
    base[best] <- base[best] + 1L
    left <- left - cost[best]
  }
  base
}

optimall_allocation <- function(strata, sd, size, cost, minimum, available) {
  if (!requireNamespace("optimall", quietly = TRUE)) {
    stop("The optimall strategy requires package optimall (>= 1.4.0).")
  }
  input <- data.frame(stratum = strata, size = size, sd = sd / sqrt(cost))
  allocate <- function(n) {
    if (n == sum(minimum)) return(minimum)
    if (n == sum(size)) return(size)
    out <- optimall::optimum_allocation(
      input, strata = "stratum", N_h = "size", sd_h = "sd", nsample = n,
      ndigits = 12, method = "WrightIII", lower = minimum, upper = size
    )
    allocation <- out$stratum_size[match(strata, out$strata)]
    if (length(allocation) != length(size) || anyNA(allocation) ||
        sum(allocation) != n || any(allocation < minimum | allocation > size)) {
      stop("optimall did not return the requested bounded allocation.")
    }
    as.integer(allocation)
  }
  low <- sum(minimum)
  high <- min(sum(size), floor((available - sum(minimum * cost) + 1e-9) / min(cost)) + low)
  best <- minimum
  while (low <= high) {
    n <- floor((low + high) / 2)
    count <- allocate(n)
    if (sum(count * cost) <= available + 1e-9) {
      best <- count
      low <- n + 1
    } else {
      high <- n - 1
    }
  }
  # Spend any remainder that cannot fund the next fixed-size Wright allocation.
  budget_allocation((size * sd)^2, size, cost, best, available)
}

audit_plan <- function(pilot, budget, unit = c("cases", "minutes"),
                       strategy = c("targeted", "proportional", "unmatched", "optimall", "link_errors"),
                       unmatched_weight = 4, calibrate_minutes = FALSE) {
  unit <- match.arg(unit)
  strategy <- match.arg(strategy)
  stopifnot(inherits(pilot, "linkage_audit_reviews"), pilot$sample$phase == "pilot",
            is.numeric(budget), length(budget) == 1L, is.finite(budget), budget > 0,
            unit == "minutes" || budget == floor(budget),
            is.numeric(unmatched_weight), length(unmatched_weight) == 1L,
            is.finite(unmatched_weight), unmatched_weight >= 1,
            is.logical(calibrate_minutes), length(calibrate_minutes) == 1L,
            !is.na(calibrate_minutes), !calibrate_minutes || unit == "minutes")
  cohort <- pilot$sample$cohort
  remaining_indices <- setdiff(seq_len(nrow(cohort$data)), pilot$sample$index)
  remaining <- split(remaining_indices, cohort$data$stratum[remaining_indices])
  strata <- names(remaining)
  size <- lengths(remaining)
  first <- vapply(remaining, `[`, integer(1), 1L)
  groups <- cohort$data[first, , drop = FALSE]
  minimum <- pmin(2L, size)
  planned_pilot <- cohort$data$minutes[pilot$sample$index]
  observed_pilot <- ifelse(is.na(pilot$minutes), planned_pilot, pilot$minutes)
  if (unit == "minutes" && (anyNA(observed_pilot) || anyNA(groups$minutes))) {
    stop("Supply planned minutes for unaudited strata and pilot costs, or use a case budget.")
  }
  pilot_cost <- if (unit == "cases") length(planned_pilot) else sum(observed_pilot)
  h_pilot <- cohort$data$stratum[pilot$sample$index]
  times <- split(pilot$minutes, h_pilot)
  measured <- vapply(strata, function(h) sum(!is.na(times[[h]])), integer(1))
  minutes <- groups$minutes
  if (calibrate_minutes) {
    totals <- vapply(strata, function(h) sum(times[[h]], na.rm = TRUE), numeric(1))
    minutes <- (totals + 2 * minutes) / (measured + 2)
  }
  cost <- if (unit == "cases") rep(1, length(size)) else minutes
  available <- budget - pilot_cost
  if (available + 1e-9 < sum(minimum * cost)) {
    stop("The budget cannot cover the pilot and the minimum second-wave allocation (",
         format(pilot_cost + sum(minimum * cost)), " ", unit, ").")
  }
  counts <- if (strategy == "link_errors") {
    # The independent comparison plans for overall linkage error prevalence.
    # The Jeffreys prior avoids allocating zero to a pilot with no errors.
    decisions <- split(pilot$decision, h_pilot)
    rate <- vapply(strata, function(h) {
      resolved <- decisions[[h]][decisions[[h]] != "unresolved"]
      (sum(resolved %in% c("wrong_link", "missed_link")) + 0.5) / (length(resolved) + 1)
    }, numeric(1))
    optimall_allocation(strata, sqrt(rate * (1 - rate)), size, cost, minimum, available)
  } else if (strategy %in% c("targeted", "optimall")) {
    variance <- pilot_variances(cohort, pilot, remaining)
    sd <- sqrt(rowSums(variance))
    if (strategy == "targeted") {
      budget_allocation((size * sd)^2, size, cost, minimum, available)
    } else {
      # A positive floor permits Wright allocation outside all targets.
      optimall_allocation(strata, pmax(sd, .Machine$double.eps), size, cost, minimum, available)
    }
  } else {
    priority <- if (strategy == "unmatched") ifelse(groups$accepted, 1, unmatched_weight) else 1
    score <- (size * priority)^2 * cost
    budget_allocation(score, size, cost, minimum, available)
  }
  allocation <- data.frame(stratum = strata, group = groups$group, status = groups$status,
                           accepted = groups$accepted, remaining = as.integer(size),
                           n = as.integer(counts), minutes_per_case = minutes,
                           second_wave_minutes = counts * minutes,
                           pilot_times_recorded = measured, row.names = NULL)
  structure(list(pilot = pilot, remaining = remaining, allocation = allocation,
                 budget = budget, unit = unit, strategy = strategy, pilot_cost = pilot_cost,
                 planned = pilot_cost + sum(counts * cost)),
            class = "linkage_audit_plan")
}

audit_draw <- function(plan) {
  stopifnot(inherits(plan, "linkage_audit_plan"))
  index <- sample_rows(plan$remaining, plan$allocation$n)
  structure(list(cohort = plan$pilot$sample$cohort, index = as.integer(index),
                 phase = "second", plan = plan), class = "linkage_audit_sample")
}

print.linkage_audit_plan <- function(x, ...) {
  if (is.null(x$continuation)) {
    cat("Audit plan (", x$strategy, ")\n", x$planned, " of ", x$budget, " ", x$unit,
        " planned, including ", x$pilot_cost, " for the pilot\n", sep = "")
  } else {
    cat("Additional audit (", x$strategy, ")\n", x$planned - x$pilot_cost,
        " of ", x$continuation$budget, " additional ", x$unit, " planned\n", sep = "")
  }
  allocation <- x$allocation
  if (all(is.na(allocation$minutes_per_case))) {
    allocation[c("minutes_per_case", "second_wave_minutes", "pilot_times_recorded")] <- NULL
  }
  print(allocation, row.names = FALSE, ...)
  invisible(x)
}
