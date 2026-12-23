compile_verified_glm <- function(model, spec, term, data, x, eta, score) {
  bounds <- spec$verify_predictors
  fields <- names(bounds)
  variables <- as.list(attr(term, "variables"))[-1L]
  transformed <- vapply(variables, function(expr) {
    !is.symbol(expr) && any(fields %in% all.vars(expr))
  }, logical(1))
  incidence <- attr(term, "factors")
  if (!all(fields %in% names(data)) || !all(fields %in% colnames(x)) ||
      !all(fields %in% rownames(incidence)) || any(transformed) ||
      any(rowSums(incidence[fields, , drop = FALSE] != 0L) != 1L) ||
      !all(fields %in% attr(term, "term.labels")) ||
      !all(vapply(data[fields], function(value) is.numeric(value) && is.null(dim(value)), logical(1)))) {
    stop("Verified predictors must enter directly as numeric additive terms, without interactions or transforms.")
  }

  verified_targets <- lapply(fields, function(field) {
    range <- bounds[[field]]
    audit_target(paste0(spec$name, "Verified", match(field, fields)), field, range,
                 diff(range) * spec$outcome$tolerance, outcome = field)
  })
  response <- spec$outcome
  response$name <- paste0(spec$name, "VerifiedOutcome")
  response$outcome <- outcome_key(spec$outcome)
  model$components <- c(list(response), verified_targets)
  model$component_names <- vapply(model$components, function(x) x$name, character(1))
  model$tolerance <- spec$tolerance
  map <- model$map[match(fields, colnames(x)), , drop = FALSE]
  proxy <- x[, fields, drop = FALSE]
  limits <- do.call(rbind, bounds)
  model$verification <- list(fields = fields, x = proxy, limits = limits, map = map,
                             eta = eta, score = model$z * score)
  population <- seq_len(model$n)
  ranges <- verified_score_ranges(model, population)
  if (!all(is.finite(ranges$lower)) || !all(is.finite(ranges$upper))) {
    stop("The declared predictor bounds yield non-finite scores. Rescale the predictors or set defensible finite bounds.")
  }
  model$verification$ranges <- ranges
  model
}

linear_range <- function(lower, upper, multiplier) {
  positive <- pmax(multiplier, 0)
  negative <- pmin(multiplier, 0)
  list(lower = lower %*% positive + upper %*% negative,
       upper = upper %*% positive + lower %*% negative)
}

verified_score_ranges <- function(model, index, values = NULL) {
  verification <- model$verification
  lower <- matrix(verification$limits[, 1L], length(index), length(verification$fields), byrow = TRUE)
  upper <- matrix(verification$limits[, 2L], length(index), length(verification$fields), byrow = TRUE)
  y_lower <- rep(0, length(index))
  y_upper <- rep(model$cap, length(index))
  if (!is.null(values)) {
    observed <- values[, -1L, drop = FALSE]
    known <- !is.na(observed)
    lower[known] <- upper[known] <- observed[known]
    known <- !is.na(values[, 1L])
    y_lower[known] <- y_upper[known] <- values[known, 1L]
  }
  proxy <- verification$x[index, , drop = FALSE]
  lower <- lower - proxy
  upper <- upper - proxy
  z <- linear_range(lower, upper, verification$map)
  eta <- linear_range(lower, upper, verification$map %*% model$anchor)
  eta_lower <- verification$eta[index] + drop(eta$lower)
  eta_upper <- verification$eta[index] + drop(eta$upper)
  score_lower <- glm_terms(model, eta_lower, y_upper)$score
  score_upper <- glm_terms(model, eta_upper, y_lower)$score
  z_lower <- model$z[index, , drop = FALSE] + z$lower
  z_upper <- model$z[index, , drop = FALSE] + z$upper
  a <- z_lower * score_lower
  b <- z_lower * score_upper
  c <- z_upper * score_lower
  d <- z_upper * score_upper
  list(lower = pmin(a, b, c, d), upper = pmax(a, b, c, d))
}

verified_glm_strata <- function(result) {
  evidence <- result$evidence
  pilot <- evidence$index[evidence$second_stratum == 0L]
  allocation <- evidence$allocation
  active <- which(allocation$n < allocation$remaining)
  lapply(active, function(j) {
    population <- setdiff(result$cohort$rows[[allocation$stratum[j]]], pilot)
    list(population = population, rows = which(evidence$second_stratum == j))
  })
}

verified_glm_interval <- function(result, model, values, strata) {
  e <- result$evidence
  verification <- model$verification
  verified <- verified_score_ranges(model, e$index, values)
  possible <- verification$ranges
  lower <- possible$lower
  upper <- possible$upper
  lower[e$index, ] <- verified$lower
  upper[e$index, ] <- verified$upper
  hard_lower <- colMeans(lower) + model$ridge * model$anchor
  hard_upper <- colMeans(upper) + model$ridge * model$anchor

  proxy <- if (result$estimator == "difference") verification$score else 0 * verification$score
  center <- colMeans(proxy) + model$ridge * model$anchor
  proxy_sample <- proxy[e$index, , drop = FALSE]
  score_lower <- center + colSums(e$expansion * (verified$lower - proxy_sample)) / model$n
  score_upper <- center + colSums(e$expansion * (verified$upper - proxy_sample)) / model$n
  square_ranges <- lapply(strata, function(stratum) {
    population <- stratum$population
    n <- length(stratum$rows)
    size <- length(population)
    minimum <- apply(possible$lower[population, , drop = FALSE] - proxy[population, , drop = FALSE], 2L, min)
    maximum <- apply(possible$upper[population, , drop = FALSE] - proxy[population, , drop = FALSE], 2L, max)
    (size / n / model$n)^2 * min(n, size - n) * (maximum - minimum)^2
  })
  # Apply Hoeffding to the true score and use the known bounds on each
  # incomplete sampled contribution. The same event covers case follow-up.
  alpha <- (1 - result$level) / ncol(model$z)
  sampling_radius <- sqrt(log(2 / alpha) / 2 * Reduce(`+`, square_ranges, init = numeric(ncol(model$z))))
  lower <- pmax(hard_lower, score_lower - sampling_radius)
  upper <- pmin(hard_upper, score_upper + sampling_radius)
  conflict <- any(lower > upper)
  if (conflict) {
    lower <- hard_lower
    upper <- hard_upper
  }
  # The fixed ridge term is a global lower bound on curvature even when
  # the verified predictors differ from the provisional design matrix.
  radius <- sqrt(sum(pmax(abs(lower), abs(upper))^2)) / model$ridge
  contrast_radius <- sqrt(sum(model$direction^2)) * radius
  list(interval = glm_contrast(model, model$anchor) + c(-contrast_radius, contrast_radius),
       radius = radius, conflict = conflict)
}

verified_glm_weights <- function(result, model, strata) {
  evidence <- result$evidence
  weights <- evidence$expansion
  plain <- list(weights = weights, auxiliary = NULL, estimator = "review_weighted")
  if (result$estimator != "difference" || !length(strata)) return(plain)

  score <- model$verification$score
  centered <- lapply(strata, function(stratum) {
    x <- score[stratum$population, , drop = FALSE]
    sweep(x, 2L, colMeans(x), "-")
  })
  x <- do.call(rbind, centered)
  scale <- sqrt(colMeans(x^2))
  keep <- which(is.finite(scale) & scale > 0)
  if (!length(keep)) return(plain)
  x <- sweep(x[, keep, drop = FALSE], 2L, scale[keep], "/")
  rank <- qr(x)
  if (!rank$rank) return(plain)
  x <- x[, rank$pivot[seq_len(rank$rank)], drop = FALSE]
  population <- unlist(lapply(strata, `[[`, "population"), use.names = FALSE)
  rows <- unlist(lapply(strata, `[[`, "rows"), use.names = FALSE)
  auxiliary <- matrix(0, length(weights), ncol(x))
  auxiliary[rows, ] <- x[match(evidence$index[rows], population), , drop = FALSE]
  normalized <- function(beta) {
    linear <- drop(auxiliary %*% beta)
    lapply(strata, function(stratum) {
      indices <- stratum$rows
      eta <- linear[indices]
      shift <- max(eta)
      exponential <- exp(eta - shift)
      list(weights = length(stratum$population) * exponential / sum(exponential),
           loss = length(stratum$population) * (shift + log(mean(exponential))))
    })
  }
  objective <- function(beta) sum(vapply(normalized(beta), `[[`, numeric(1), "loss")) / length(population)
  gradient <- function(beta) {
    calibrated <- unlist(lapply(normalized(beta), `[[`, "weights"), use.names = FALSE)
    drop(crossprod(auxiliary[rows, , drop = FALSE], calibrated)) / length(population)
  }
  fit <- tryCatch(stats::optim(numeric(ncol(x)), objective, gradient, method = "BFGS",
                               control = list(reltol = 1e-12, maxit = 300L)), error = function(e) NULL)
  if (is.null(fit) || fit$convergence != 0L || any(!is.finite(fit$par))) return(plain)
  calibrated <- unlist(lapply(normalized(fit$par), `[[`, "weights"), use.names = FALSE)
  ratio <- calibrated / weights[rows]
  if (max(abs(gradient(fit$par))) > 1e-7 || any(!is.finite(ratio) | ratio < .05 | ratio > 20)) {
    return(plain)
  }
  weights[rows] <- calibrated
  list(weights = weights, auxiliary = auxiliary, estimator = "calibrated_review")
}

verified_glm_radius <- function(result, model, beta, y, weights, strata) {
  eta <- drop(model$z %*% beta) + model$offset
  hessian <- crossprod(model$z, model$z * (weights$weights * glm_curvature(model, eta, y))) / model$n
  diag(hessian) <- diag(hessian) + model$ridge
  direction <- tryCatch(solve(hessian, model$direction), error = function(e) NULL)
  if (is.null(direction) || any(!is.finite(direction))) return(NA_real_)
  influence <- drop(model$z %*% direction) * glm_terms(model, eta, y)$score
  if (!is.null(weights$auxiliary)) {
    auxiliary <- weights$auxiliary
    centered_y <- numeric(length(y))
    for (stratum in strata) {
      rows <- stratum$rows
      w <- weights$weights[rows]
      auxiliary[rows, ] <- sweep(auxiliary[rows, , drop = FALSE], 2L,
                                  drop(crossprod(w, auxiliary[rows, , drop = FALSE])) / sum(w), "-")
      centered_y[rows] <- influence[rows] - stats::weighted.mean(influence[rows], w)
    }
    residuals <- stats::lm.wfit(auxiliary, centered_y, weights$weights)$residuals
    influence <- residuals * weights$weights / result$evidence$expansion
  }
  variances <- vapply(strata, function(stratum) {
    size <- length(stratum$population)
    n <- length(stratum$rows)
    (size / model$n)^2 * (1 - n / size) * stats::var(influence[stratum$rows]) / n
  }, numeric(1))
  dof <- vapply(strata, function(stratum) length(stratum$rows) - 1L, integer(1))
  stratified_t_radius(variances, dof, level = result$level, incomplete = length(strata) > 0L)
}

evaluate_verified_glm <- function(result, model, name) {
  e <- result$evidence
  j <- match(model$component_names, e$names)
  values <- e$values[, j, drop = FALSE]
  missing <- sum(!stats::complete.cases(values))
  strata <- verified_glm_strata(result)
  point <- approx <- NA_real_
  estimator <- "bounds_only"
  if (missing == 0L) {
    weights <- verified_glm_weights(result, model, strata)
    checked <- model
    residual <- values[, -1L, drop = FALSE] - model$verification$x[e$index, , drop = FALSE]
    checked$z <- model$z[e$index, , drop = FALSE] + residual %*% model$verification$map
    checked$offset <- model$offset[e$index]
    fit <- fit_audit_glm(checked, values[, 1L], seq_along(e$index), weights$weights, model$anchor)
    estimator <- if (is.null(fit)) "fit_unavailable" else weights$estimator
    if (!is.null(fit)) {
      point <- glm_contrast(model, fit)
      approx <- if (length(e$index) == model$n) 0 else {
        verified_glm_radius(result, checked, fit, values[, 1L], weights, strata)
      }
    }
  }
  interval <- if (length(e$index) == model$n && is.finite(point)) {
    estimator <- "census"
    list(interval = rep(point, 2L), radius = 0, conflict = FALSE)
  } else verified_glm_interval(result, model, values, strata)
  data.frame(target = name, family = model$family, scale = "linear_predictor",
             naive = glm_contrast(model, model$anchor), estimate = point,
             bounded_lower = interval$interval[1L], bounded_upper = interval$interval[2L],
             approx_lower = point - approx, approx_upper = point + approx,
             sensitivity_lower = NA_real_, sensitivity_upper = NA_real_,
             reviewed_unknown = missing, level = result$level, radius = interval$radius,
             estimator = estimator, evidence_conflict = interval$conflict, row.names = NULL)
}
