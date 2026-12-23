audit_estimate <- function(reviews, level = 0.95,
                           estimator = c("difference", "review_only"), material_change = NULL,
                           reference = NULL, weighted_bounds = c("hybrid", "concentration"),
                           simultaneous = NULL) {
  stopifnot(inherits(reviews, "linkage_audit_reviews"), reviews$sample$phase == "second")
  plan <- reviews$sample$plan
  continued <- plan$continuation
  if (!is.null(continued)) {
    if (missing(level)) level <- continued$level
    if (missing(estimator)) estimator <- continued$estimator
    if (is.null(material_change)) material_change <- continued$material_change
    if (is.null(reference)) reference <- continued$reference
    if (missing(weighted_bounds) && !is.null(continued$weighted_bounds)) weighted_bounds <- continued$weighted_bounds
    if (is.null(simultaneous)) simultaneous <- continued$simultaneous
  }
  estimator <- match.arg(estimator, c("difference", "review_only"))
  weighted_bounds <- match.arg(weighted_bounds)
  stopifnot(is.numeric(level), length(level) == 1L, is.finite(level), level > 0, level < 1)
  pilot <- plan$pilot
  cohort <- reviews$sample$cohort
  if (is.null(simultaneous)) simultaneous <- !is.null(cohort$linkage)
  stopifnot(is.logical(simultaneous), length(simultaneous) == 1L, !is.na(simultaneous))
  simultaneous_level <- NULL
  if (simultaneous) {
    simultaneous_level <- level
    level <- 1 - (1 - level) / length(report_names(cohort))
    if (level >= 1) stop("The requested joint confidence level is too close to one.")
  }
  material_change <- target_setting(material_change, cohort, "material_change", minimum = 0)
  reference <- target_setting(reference, cohort, "reference")
  if (!is.null(reference) && any(!names(reference) %in% names(material_change))) {
    stop("Supply a material_change margin for every target with a reference value.")
  }
  index <- c(pilot$sample$index, reviews$sample$index)
  reviewed_values <- rbind(pilot$values, reviews$values)
  sampled <- split(seq_along(reviews$sample$index),
                   cohort$data$stratum[reviews$sample$index])
  decision <- c(pilot$decision, reviews$decision)
  all_minutes <- c(pilot$minutes, reviews$minutes)
  allocation <- plan$allocation
  strata <- match(cohort$data$stratum[reviews$sample$index], allocation$stratum)
  expansion <- c(rep(1, length(pilot$sample$index)),
                 (allocation$remaining / allocation$n)[strata])
  component_level <- audit_levels(cohort, level)
  domains <- if (weighted_bounds == "hybrid") count_domains(cohort, index, reviewed_values, level,
                                                           length(pilot$sample$index))
  bound_level <- component_level
  eligible <- unlist(lapply(domains, function(domain) domain$columns), use.names = FALSE)
  bound_level[eligible] <- 1 - (1 - component_level[eligible]) / 2
  result <- lapply(seq_along(cohort$targets), function(j) {
    estimate_target(j, cohort, index, reviewed_values[, j], sampled, plan, component_level[j], estimator,
                    bound_level[j])
  })
  estimates <- do.call(rbind, result)
  estimates <- apply_assessment(estimates, material_change, reference)
  case_data <- cohort$data[index, c("id", "group", "status", "proposed_id", "minutes")]
  attempted <- c(continued$attempted, integer(length(reviews$sample$index)))
  if (is.null(continued)) attempted <- integer(length(index))
  evidence <- list(cases = case_data, targets = cohort$targets, names = cohort$names,
                   weights = cohort$weights[index, , drop = FALSE],
                   values = reviewed_values, attempted = attempted,
                   index = index, minutes = all_minutes, decision = decision, expansion = expansion,
                   second_stratum = c(rep(0L, length(pilot$sample$index)), strata),
                   allocation = allocation,
                   verified_id = c(pilot$verified_id, reviews$verified_id))
  result <- structure(list(components = estimates, estimator = estimator, level = level,
                 simultaneous_level = simultaneous_level,
                 material_change = material_change, reference = reference,
                 weighted_bounds = weighted_bounds, count_domains = domains,
                 evidence = evidence, cohort = cohort, population = nrow(cohort$data),
                 decisions = as.data.frame(table(phase = rep(c("pilot", "second"),
                      c(length(pilot$decision), length(reviews$decision))), decision)),
                 budget = plan$budget, unit = plan$unit, planned = plan$planned,
                 reviewed = length(index), observed_minutes = sum(all_minutes, na.rm = TRUE),
                 minutes_recorded = sum(!is.na(all_minutes)),
                 followup_log = continued$followup_log, followup_rounds = continued$followup_rounds,
                 primary_history = continued$history),
            class = "linkage_audit_result")
  result$estimates <- build_audit_results(result)
  result
}

model_components <- function(cohort) {
  unlist(lapply(cohort$models, function(model) model$component_names), use.names = FALSE)
}

report_names <- function(cohort) {
  if (!is.null(cohort$visible_names)) return(cohort$visible_names)
  c(setdiff(cohort$names, model_components(cohort)), names(cohort$models))
}

target_setting <- function(x, cohort, argument, minimum = -Inf) {
  if (is.null(x)) return(NULL)
  visible <- report_names(cohort)
  if (!is.numeric(x) || !length(x) || any(!is.finite(x) | x < minimum)) {
    stop("Invalid ", argument, ".")
  }
  if (is.null(names(x)) && length(x) == 1L) return(stats::setNames(rep(x, length(visible)), visible))
  if (is.null(names(x)) || anyDuplicated(names(x)) || !all(names(x) %in% visible)) {
    stop("Supply ", argument, " by analysis target name.")
  }
  x
}

audit_levels <- function(cohort, level) {
  levels <- rep(level, length(cohort$targets))
  for (model in cohort$models) {
    j <- match(model$component_names, cohort$names)
    levels[j] <- 1 - (1 - level) / length(j)
  }
  levels
}

apply_assessment <- function(estimates, margin, reference) {
  if (is.null(margin)) return(estimates)
  estimates$material_change <- unname(margin[estimates$target])
  if (!is.null(reference)) estimates$reference <- unname(reference[estimates$target])
  assess_change(estimates)
}

assess_change <- function(estimates) {
  reference <- estimates$naive
  given <- !is.na(estimates$reference)
  reference[given] <- estimates$reference[given]
  lower <- estimates$bounded_lower - reference
  upper <- estimates$bounded_upper - reference
  margin <- estimates$material_change
  estimates$change_lower <- ifelse(is.na(margin), NA_real_, lower)
  estimates$change_upper <- ifelse(is.na(margin), NA_real_, upper)
  estimates$assessment <- interval_margin(lower, upper, margin)
  estimates
}

estimate_target <- function(j, cohort, index, values, sampled, plan, level, estimator,
                            bound_level = level) {
  target <- cohort$targets[[j]]
  weights <- cohort$weights[, j]
  constant <- if (is.null(cohort$constants)) 0 else cohort$constants[j]
  binary_exact <- target$binary && (is.null(cohort$binary_exact) || cohort$binary_exact[j])
  naive <- constant + sum(weights * cohort$proxy[, j])
  proxy <- if (estimator == "difference") weights * cohort$proxy[, j] else numeric(length(weights))
  true_min <- pmin(weights * target$bounds[1L], weights * target$bounds[2L])
  true_max <- pmax(weights * target$bounds[1L], weights * target$bounds[2L])
  contribution <- weights[index] * values
  missing <- is.na(values) & weights[index] != 0
  fill <- is.na(contribution)
  bounds <- cbind(lower = replace(contribution, fill, true_min[index[fill]]),
                  upper = replace(contribution, fill, true_max[index[fill]]))
  correction <- bounds - proxy[index]
  pilot_index <- plan$pilot$sample$index
  pilot_rows <- seq_along(pilot_index)
  estimate <- constant + sum(proxy) + colSums(correction[pilot_rows, , drop = FALSE])
  contributions <- matrix(0, nrow(plan$allocation), 2L)
  range_squared <- numeric(nrow(plan$allocation))
  dof <- numeric(nrow(plan$allocation))
  alpha <- 1 - bound_level
  hypergeom_bounds <- constant + colSums(bounds[pilot_rows, , drop = FALSE])
  active <- cohort$weights[vapply(plan$remaining, `[`, integer(1), 1L), j] != 0
  tails <- sum(active & plan$allocation$n < plan$allocation$remaining)
  tail_probability <- alpha / (2 * max(1L, tails))
  for (i in seq_len(nrow(plan$allocation))) {
    h <- plan$allocation$stratum[i]
    population <- plan$remaining[[h]]
    n_total <- length(population)
    rows <- length(pilot_index) + sampled[[h]]
    n_reviewed <- length(rows)
    e <- correction[rows, , drop = FALSE]
    estimate <- estimate + n_total * colMeans(e)
    if (binary_exact && active[i]) {
      signed_weight <- weights[population[1L]]
      hypergeom_bounds <- hypergeom_bounds + binary_stratum_bounds(
        bounds[rows, , drop = FALSE], signed_weight, n_total, tail_probability
      )
    }
    if (n_reviewed == n_total) next
    contributions[i, ] <- n_total^2 * (1 - n_reviewed / n_total) *
      apply(e, 2L, stats::var) / n_reviewed
    endpoints <- c(min(true_min[population] - proxy[population]),
                   max(true_max[population] - proxy[population]))
    draws <- n_reviewed
    if (!is.null(target$case_weights)) {
      # The centered sample sum is the negative of the centered complement
      # sum, so either simple random sample gives a valid Hoeffding bound.
      draws <- min(n_reviewed, n_total - n_reviewed)
    }
    range_squared[i] <- (n_total / n_reviewed)^2 * draws * diff(endpoints)^2
    dof[i] <- n_reviewed - 1L
  }

  radius <- vapply(seq_len(2L), function(k) {
    stratified_t_radius(contributions[, k], dof, level, any(range_squared > 0))
  }, numeric(1))
  # Hoeffding's sampling-without-replacement comparison and a union bound
  # cover both endpoint means conditionally on the pilot and allocation.
  safe_radius <- sqrt(log(2 / alpha) * sum(range_squared) / 2)
  # The verified sample units already make exact contributions to the cohort.
  known <- index[!fill]
  known_total <- constant + sum(contribution[!fill])
  true_min[known] <- true_max[known] <- 0
  logical_limits <- known_total + c(sum(true_min), sum(true_max))
  interval <- if (binary_exact) hypergeom_bounds else estimate + c(-safe_radius, safe_radius)
  bounded <- c(max(logical_limits[1L], interval[1L]),
               min(logical_limits[2L], interval[2L]))
  conflict <- bounded[1L] > bounded[2L] + 1e-10 * max(1, abs(logical_limits))
  if (bounded[1L] > bounded[2L]) bounded <- logical_limits
  data.frame(target = target$name, naive = naive,
             estimate = if (any(missing)) NA_real_ else estimate[1L],
             sensitivity_lower = estimate[1L], sensitivity_upper = estimate[2L],
             approx_lower = estimate[1L] - radius[1L], approx_upper = estimate[2L] + radius[2L],
             bounded_lower = bounded[1L], bounded_upper = bounded[2L],
             support_lower = logical_limits[1L], support_upper = logical_limits[2L],
             evidence_conflict = conflict,
             reviewed_unknown = sum(missing), tolerance = target$tolerance,
             meets_tolerance = diff(bounded) <= 2 * target$tolerance, row.names = NULL)
}

stratified_t_radius <- function(variance, dof, level, incomplete) {
  positive <- variance > 0
  if (!any(positive)) return(if (incomplete) NA_real_ else 0)
  v <- variance[positive]
  df <- sum(v)^2 / sum(v^2 / dof[positive])
  stats::qt((1 + level) / 2, df) * sqrt(sum(v))
}

binary_stratum_bounds <- function(sample, weight, population, alpha) {
  n <- nrow(sample)
  if (n == population) return(colSums(sample))
  successes <- as.integer(round(colSums(sample) / weight))
  endpoint <- function(x, lower) {
    lo <- x
    hi <- x + population - n
    while (lo < hi) {
      mid <- if (lower) floor((lo + hi) / 2) else ceiling((lo + hi) / 2)
      if (lower) {
        p <- stats::phyper(x - 1L, mid, population - mid, n, lower.tail = FALSE)
        if (p >= alpha) hi <- mid else lo <- mid + 1L
      } else {
        p <- stats::phyper(x, mid, population - mid, n)
        if (p >= alpha) lo <- mid else hi <- mid - 1L
      }
    }
    lo
  }
  c(endpoint(successes[1L], lower = weight > 0),
    endpoint(successes[2L], lower = weight < 0)) * weight
}

print.linkage_audit_result <- function(x, ...) {
  cat("Linkage audit estimates\n", x$reviewed, " of ", x$population, " units reviewed\n", sep = "")
  if (x$minutes_recorded > 0L) {
    cat(x$minutes_recorded, " with timing (", x$observed_minutes, " minutes recorded)\n", sep = "")
  }
  cat("Conservative ", format(100 * x$level, trim = TRUE), "% intervals per target\n", sep = "")
  if (!is.null(x$simultaneous_level)) {
    cat("Simultaneous level ", format(100 * x$simultaneous_level, trim = TRUE), "%\n", sep = "")
  }
  cols <- c("target", "naive", "estimate", "bounded_lower", "bounded_upper",
            "reviewed_unknown", "assessment")
  if (!is.null(x$followup_log)) {
    cat(nrow(x$followup_log), " follow-up attempts across ",
        max(x$followup_log$round), " round(s)\n", sep = "")
  }
  results <- audit_results(x)
  print(results[intersect(cols, names(results))], row.names = FALSE, ...)
  invisible(x)
}
