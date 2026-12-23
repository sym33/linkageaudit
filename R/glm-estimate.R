audit_glm_estimate <- function(result, name = NULL) {
  stopifnot(inherits(result, "linkage_audit_result"))
  glm_report(result, reporting_bounds(result), name)
}

glm_report <- function(result, bounds, name = NULL) {
  models <- result$cohort$models
  if (!length(models)) stop("Register the GLM with audit_cohort() before reviewing cases.")
  if (is.null(name)) name <- names(models)
  if (!length(name) || anyDuplicated(name) || !all(name %in% names(models))) stop("Unknown GLM target.")
  estimates <- do.call(rbind, lapply(name, function(key) evaluate_audit_glm(result, models[[key]], key, bounds)))
  if (any(vapply(models[name], function(model) !is.null(model$verification), logical(1)))) {
    estimates$verified_predictors <- vapply(models[name], function(model) {
      if (is.null(model$verification)) NA_character_ else paste(model$verification$fields, collapse = ", ")
    }, character(1))
  }
  apply_assessment(estimates, result$material_change, result$reference)
}

evaluate_audit_glm <- function(result, model, name, bounds) {
  if (!is.null(model$verification)) return(evaluate_verified_glm(result, model, name))
  j <- match(model$component_names, result$evidence$names)
  scores <- bounds[j, ]
  e <- result$evidence
  y <- e$values[, j[1L]]
  b <- model$anchor
  full <- length(e$index) == model$n && !anyNA(y)
  estimator <- "bounds_only"
  point <- NULL
  if (full) {
    point <- fit_audit_glm(model, y, e$index, rep(1, model$n), b)
    estimator <- "census"
  } else if (!anyNA(y)) {
    if (model$family != "negbin" && all(is.finite(scores$estimate))) {
      point <- fit_audit_glm(model, model$proxy, seq_len(model$n), rep(1, model$n), b,
                             tilt = scores$estimate - model$proxy_score)
      estimator <- if (result$estimator == "difference") "difference_score" else "review_only_score"
    } else {
      point <- fit_audit_glm(model, y, e$index, e$expansion, b)
      estimator <- "review_weighted"
    }
  }
  if (is.null(point) && estimator != "bounds_only") estimator <- "fit_unavailable"
  center <- b
  if (!is.null(point) && !full && model$family != "negbin") {
    shift <- glm_shift(model, point)
    scores$bounded_lower <- scores$bounded_lower + shift
    scores$bounded_upper <- scores$bounded_upper + shift
    center <- point
  }
  estimate <- if (is.null(point)) NA_real_ else glm_contrast(model, point)
  if (is.null(model$cap)) model$cap <- e$targets[[j[1L]]]$bounds[2L]
  if (full && !is.null(point)) {
    region <- list(interval = rep(estimate, 2L), radius = 0)
  } else {
    known <- rep(NA_real_, model$n)
    known[e$index] <- y
    region <- glm_certify(model, center, scores, known)
  }
  conflict <- any(scores$evidence_conflict)
  previous <- result$previous_glm_bounds
  if (!is.null(previous) && !full) {
    prior <- previous[match(name, previous$target), ]
    overlap <- c(max(region$interval[1L], prior$bounded_lower),
                 min(region$interval[2L], prior$bounded_upper))
    if (overlap[1L] <= overlap[2L]) region$interval <- overlap else conflict <- TRUE
  }
  sensitivity <- if (anyNA(y)) glm_sample_sensitivity(model, e, y, scores) else rep(estimate, 2L)
  approx_radius <- if (is.null(point)) {
    NA_real_
  } else if (full) {
    0
  } else {
    glm_t_radius(model, point, y, e, estimator, result$level)
  }
  data.frame(target = name, family = model$family,
             scale = if (is.null(model$scenarios)) "linear_predictor" else "standardized_difference",
             naive = glm_contrast(model, b),
             estimate = estimate,
             bounded_lower = region$interval[1L], bounded_upper = region$interval[2L],
             approx_lower = estimate - approx_radius, approx_upper = estimate + approx_radius,
             sensitivity_lower = sensitivity[1L], sensitivity_upper = sensitivity[2L],
             reviewed_unknown = sum(is.na(y)), level = result$level, radius = region$radius,
             estimator = estimator, evidence_conflict = conflict,
             row.names = NULL)
}

glm_shift <- function(model, center) {
  b <- model$anchor
  eta_b <- drop(model$z %*% b) + model$offset
  eta <- drop(model$z %*% center) + model$offset
  scores <- glm_terms(model, eta, model$proxy)$score - glm_terms(model, eta_b, model$proxy)$score
  drop(crossprod(model$z, scores)) / model$n + model$ridge * (center - b)
}

glm_sample_sensitivity <- function(model, evidence, y, scores) {
  if (model$family == "negbin") {
    y_mid <- replace(y, is.na(y), model$cap / 2)
    weight <- evidence$expansion
    center <- fit_audit_glm(model, y_mid, evidence$index, weight, model$anchor)
    if (is.null(center)) return(c(NA_real_, NA_real_))
    model$offset <- model$offset[evidence$index]
    model$z <- model$z[evidence$index, , drop = FALSE]
    model$curvature_weight <- weight
    eta <- drop(model$z %*% center) + model$offset
    parts <- glm_terms(model, eta, y_mid)
    score <- drop(crossprod(model$z, weight * parts$score)) / model$n + model$ridge * center
    missing <- is.na(y)
    radius <- colSums(abs(model$z[missing, , drop = FALSE] *
                           (weight * parts$outcome_coefficient)[missing])) * model$cap / (2 * model$n)
    bounds <- data.frame(bounded_lower = score - radius, bounded_upper = score + radius)
    return(glm_certify(model, center, bounds, y)$interval)
  }
  endpoints <- scores[c("sensitivity_lower", "sensitivity_upper")]
  if (any(!is.finite(as.matrix(endpoints)))) return(c(NA_real_, NA_real_))
  tilt <- rowMeans(endpoints) - model$proxy_score
  center <- fit_audit_glm(model, model$proxy, seq_len(model$n), rep(1, model$n), model$anchor, tilt)
  if (is.null(center)) return(c(NA_real_, NA_real_))
  shift <- glm_shift(model, center)
  bounds <- data.frame(bounded_lower = endpoints[[1L]] + shift, bounded_upper = endpoints[[2L]] + shift)
  # In a canonical family curvature depends on the fixed design, not on y.
  glm_certify(model, center, bounds, model$proxy)$interval
}

glm_t_radius <- function(model, point, y, evidence, estimator, level) {
  index <- evidence$index
  z <- model$z[index, , drop = FALSE]
  eta_full <- drop(model$z %*% point) + model$offset
  eta <- eta_full[index]
  if (estimator == "review_weighted") {
    weight <- evidence$expansion * glm_curvature(model, eta, y)
    hessian <- crossprod(z * sqrt(weight)) / model$n
  } else {
    weight <- glm_curvature(model, eta_full)
    hessian <- crossprod(model$z * sqrt(weight)) / model$n
  }
  diag(hessian) <- diag(hessian) + model$ridge
  gradient <- glm_contrast_gradient(model, point)
  if (any(!is.finite(hessian)) || any(!is.finite(gradient))) return(NA_real_)
  direction <- tryCatch(solve(hessian, gradient), error = function(e) NULL)
  if (is.null(direction)) return(NA_real_)
  if (estimator == "difference_score") {
    score <- (model$proxy[index] - y)
  } else if (estimator == "review_only_score") {
    # The proxy contributes a known census term to the tilted likelihood.
    score <- -y
  } else {
    score <- glm_terms(model, eta, y)$score
  }
  influence <- drop(z %*% direction) * score / model$n
  wave <- evidence$second_stratum
  strata <- split(which(wave > 0L), wave[wave > 0L])
  variance <- vapply(strata, function(i) {
    n <- length(i)
    m <- n * evidence$expansion[i[1L]]
    if (m == n) 0 else m^2 * (1 - n / m) * stats::var(influence[i]) / n
  }, numeric(1))
  stratified_t_radius(variance, lengths(strata) - 1L, level,
                      any(evidence$expansion > 1))
}

glm_contrast_gradient <- function(model, gamma) {
  if (is.null(model$scenarios)) return(model$direction)
  gradient <- lapply(model$scenarios, function(scenario) {
    eta <- drop(scenario$z %*% gamma) + scenario$offset
    derivative <- if (model$family == "binomial") logistic_curvature(eta) else exp(eta)
    colMeans(scenario$z * derivative)
  })
  gradient[[2L]] - gradient[[1L]]
}

glm_contrast <- function(model, gamma) {
  if (is.null(model$scenarios)) return(sum(model$direction * gamma))
  prediction <- if (model$family == "binomial") stats::plogis else exp
  mean(prediction(drop(model$scenarios[[2L]]$z %*% gamma) + model$scenarios[[2L]]$offset) -
         prediction(drop(model$scenarios[[1L]]$z %*% gamma) + model$scenarios[[1L]]$offset))
}

