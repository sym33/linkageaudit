count_domains <- function(cohort, index, values, level, n_pilot) {
  columns_with_counts <- vapply(cohort$targets, function(target) {
    !is.null(target$case_weights) && (isTRUE(target$binary) || isTRUE(target$count))
  }, logical(1))
  eligible <- which(columns_with_counts)
  eligible <- eligible[vapply(eligible, function(j) {
    proxy <- cohort$proxy[, j]
    all(proxy == floor(proxy))
  }, logical(1))]
  if (!length(eligible)) return(NULL)

  proxies <- vapply(cohort$targets[eligible], function(target) target$proxy, character(1))
  labels <- paste(match(cohort$outcomes[eligible], unique(cohort$outcomes[eligible])),
                  match(proxies, unique(proxies)), sep = "/")
  pilot <- index[seq_len(n_pilot)]
  row_for_case <- match(seq_len(nrow(cohort$data)), index)
  lapply(split(eligible, labels), function(columns) {
    j <- columns[1L]
    cap <- cohort$targets[[j]]$bounds[2L]
    cuts <- unique(ceiling(seq(1, cap, length.out = min(cap, 12))))
    remaining <- setdiff(seq_len(nrow(cohort$data)), pilot)
    groups <- split(remaining, list(cohort$data$stratum[remaining], cohort$proxy[remaining, j] > 0),
                    drop = TRUE)
    rows <- lapply(groups, function(group) {
      selected <- row_for_case[group]
      selected[!is.na(selected)]
    })
    stochastic <- lengths(rows) > 0L & lengths(rows) < lengths(groups)
    alpha <- (1 - level) / (4 * max(1L, sum(stochastic)) * length(cuts))
    limits <- Map(function(group, selected) {
      current <- values[selected, j]
      vapply(cuts, function(k) {
        if (!length(current)) return(c(0, length(group)))
        sample <- cbind(as.numeric(!is.na(current) & current >= k),
                        as.numeric(is.na(current) | current >= k))
        binary_stratum_bounds(sample, 1, length(group), alpha)
      }, numeric(2))
    }, groups, rows)
    list(columns = columns, pilot = pilot, groups = groups, limits = limits,
         cap = cap, cuts = cuts)
  })
}

weighted_count_range <- function(weights, lower, upper) {
  extreme <- function(w) {
    k <- max(lower, min(upper, sum(w < 0)))
    sum(sort(w)[seq_len(k)])
  }
  c(extreme(weights), -extreme(-weights))
}

count_projection <- function(domain, weight, known) {
  pilot_known <- known[domain$pilot]
  pilot_weight <- weight[domain$pilot]
  pilot_open <- pilot_weight[is.na(pilot_known)] * domain$cap
  pilot <- sum(pilot_weight * pilot_known, na.rm = TRUE) +
    c(sum(pmin(0, pilot_open)), sum(pmax(0, pilot_open)))
  lower_step <- diff(c(0, domain$cuts))
  upper_step <- c(diff(domain$cuts), domain$cap - utils::tail(domain$cuts, 1L) + 1)
  projected <- Map(function(ids, limits) {
    y <- known[ids]
    open <- is.na(y)
    w <- weight[ids[open]]
    exact <- sum(weight[ids[!open]] * y[!open])
    steps <- vapply(seq_along(domain$cuts), function(k) {
      successes <- sum(y >= domain$cuts[k], na.rm = TRUE)
      min_add <- max(0, limits[1L, k] - successes)
      max_add <- min(sum(open), limits[2L, k] - successes)
      if (min_add > max_add) return(c(NA_real_, NA_real_))
      if (lower_step[k] == upper_step[k]) {
        return(lower_step[k] * weighted_count_range(w, min_add, max_add))
      }
      lower_w <- w * ifelse(w >= 0, lower_step[k], upper_step[k])
      upper_w <- w * ifelse(w >= 0, upper_step[k], lower_step[k])
      c(weighted_count_range(lower_w, min_add, max_add)[1L],
        weighted_count_range(upper_w, min_add, max_add)[2L])
    }, numeric(2))
    exact + rowSums(steps)
  }, domain$groups, domain$limits)
  Reduce(`+`, projected, init = pilot)
}

reporting_bounds <- function(result) {
  estimates <- component_estimates(result)
  if (!length(result$count_domains)) return(estimates)
  e <- result$evidence
  cohort <- result$cohort
  for (domain in result$count_domains) {
    known <- rep(NA_real_, result$population)
    known[e$index] <- e$values[, domain$columns[1L]]
    for (j in domain$columns) {
      limits <- cohort$constants[j] + count_projection(domain, cohort$weights[, j], known)
      lower <- max(estimates$bounded_lower[j], limits[1L])
      upper <- min(estimates$bounded_upper[j], limits[2L])
      if (is.na(lower) || is.na(upper) || lower > upper + 1e-12) {
        estimates$evidence_conflict[j] <- TRUE
        estimates$bounded_lower[j] <- estimates$support_lower[j]
        estimates$bounded_upper[j] <- estimates$support_upper[j]
      } else {
        estimates$bounded_lower[j] <- lower
        estimates$bounded_upper[j] <- max(lower, upper)
      }
    }
  }
  estimates$meets_tolerance <- estimates$bounded_upper - estimates$bounded_lower <= 2 * estimates$tolerance
  if (!is.null(estimates$material_change)) estimates <- assess_change(estimates)
  estimates
}
