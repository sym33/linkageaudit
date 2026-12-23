audit_glm <- function(name, formula, family = c("binomial", "poisson", "negbin"),
                      contrast = NULL, scenarios = NULL, cap = NULL, size = NULL,
                      ridge = 0.05, score_tolerance = 0.03, tolerance = NULL, outcome = name,
                      verify_predictors = NULL) {
  family <- match.arg(family)
  stopifnot(inherits(formula, "formula"), length(formula) == 3L, is.symbol(formula[[2L]]),
            is.numeric(ridge), length(ridge) == 1L, is.finite(ridge), ridge > 0)
  if (!is.null(tolerance)) {
    stopifnot(is.numeric(tolerance), length(tolerance) == 1L, is.finite(tolerance), tolerance > 0)
  }
  if (!is.null(contrast) && !is.null(scenarios)) stop("Choose a coefficient contrast or two scenarios.")
  if (!is.null(scenarios) && (!is.list(scenarios) || length(scenarios) != 2L ||
      !all(vapply(scenarios, is.list, logical(1))))) stop("Supply two lists of fixed predictor settings.")
  if (!is.null(verify_predictors)) {
    keys <- names(verify_predictors)
    if (!is.list(verify_predictors) || !length(verify_predictors) || is.null(keys) || anyNA(keys) ||
        anyDuplicated(keys) || any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", keys)) || any(outcome %in% keys) ||
        as.character(formula[[2L]]) %in% keys ||
        !all(vapply(verify_predictors, function(bounds) {
          is.numeric(bounds) && length(bounds) == 2L && all(is.finite(bounds)) &&
            is.finite(diff(bounds)) && diff(bounds) > 0
        }, logical(1)))) {
      stop("Supply verify_predictors as a named list of finite lower and upper bounds for numeric predictors.")
    }
    if (!is.null(scenarios)) stop("Use a coefficient contrast when verifying predictors.")
  }
  if (family != "binomial") {
    stopifnot(is.numeric(cap), length(cap) == 1L, is.finite(cap), cap >= 1, cap == floor(cap))
  } else {
    cap <- 1
  }
  if (family == "negbin") {
    stopifnot(is.numeric(size), length(size) == 1L, is.finite(size), size > 0)
  }
  response <- audit_target(name, as.character(formula[[2L]]), c(0, cap), score_tolerance,
                           binary = family == "binomial", outcome = outcome)
  response$count <- family != "binomial"
  structure(list(name = name, formula = formula, family = family, contrast = contrast,
                 scenarios = scenarios, ridge = ridge, size = size, outcome = response,
                 tolerance = tolerance, verify_predictors = verify_predictors),
            class = "linkage_audit_model")
}

compile_audit_glm <- function(spec, data) {
  term <- stats::delete.response(stats::terms(spec$formula, data = data))
  offset_for <- function(frame) {
    offset <- stats::model.offset(frame)
    if (is.null(offset)) return(rep(0, nrow(frame)))
    if (!is.numeric(offset) || any(!is.finite(offset))) stop("Model offsets must be finite.")
    as.numeric(offset)
  }
  mf <- stats::model.frame(term, data, na.action = stats::na.fail)
  term <- attr(mf, "terms")
  x <- stats::model.matrix(term, mf)
  n <- nrow(x)
  p <- ncol(x)
  if (n != nrow(data) || !p || any(!is.finite(x))) stop("The full cohort needs a finite model matrix.")
  decomp <- qr(x)
  if (decomp$rank != p) stop("The model matrix needs full column rank in the source cohort.")
  transform <- matrix(0, p, p, dimnames = list(colnames(x), NULL))
  transform[decomp$pivot, ] <- sqrt(n) * backsolve(qr.R(decomp), diag(p))
  z <- x %*% transform
  if (any(!is.finite(z))) stop("Could not transform the full-cohort model matrix.")
  model <- list(z = z, offset = offset_for(mf), map = transform, n = n,
                family = spec$family, size = spec$size, ridge = spec$ridge,
                cap = spec$outcome$bounds[2L])
  if (!is.null(spec$scenarios)) {
    factors <- mf[vapply(mf, function(v) is.factor(v) || is.character(v), logical(1))]
    xlevels <- lapply(factors, function(v) if (is.factor(v)) levels(v) else sort(unique(v)))
    model$scenarios <- lapply(spec$scenarios, function(settings) {
      if (length(settings) && (is.null(names(settings)) || anyDuplicated(names(settings)) ||
          !all(names(settings) %in% intersect(names(data), all.vars(term))) ||
          !all(lengths(settings) == 1L) || spec$outcome$proxy %in% names(settings))) {
        stop("Each scenario must supply named scalar predictor settings.")
      }
      scenario <- data
      for (key in names(settings)) scenario[[key]] <- rep(settings[[key]], n)
      frame <- stats::model.frame(term, scenario, na.action = stats::na.fail, xlev = xlevels)
      mm <- stats::model.matrix(term, frame, contrasts.arg = attr(x, "contrasts"))
      if (nrow(mm) != n || !identical(colnames(mm), colnames(x)) || any(!is.finite(mm))) {
        stop("Scenario design columns must match the source design.")
      }
      list(z = mm %*% transform, offset = offset_for(frame))
    })
  } else {
    c <- spec$contrast
    if (is.null(c)) c <- colnames(x)[min(2L, p)]
    if (is.character(c) && length(c) == 1L && c %in% colnames(x)) c <- stats::setNames(1, c)
    if (!is.numeric(c) || is.null(names(c)) || anyDuplicated(names(c)) ||
        !all(names(c) %in% colnames(x)) || any(!is.finite(c)) || !any(c != 0)) {
      stop("Supply a design column name or named coefficients for the contrast.")
    }
    contrast <- stats::setNames(numeric(p), colnames(x))
    contrast[names(c)] <- c
    model$direction <- drop(crossprod(transform, contrast))
  }
  outcome <- data[[spec$outcome$proxy]]
  if (!is.numeric(outcome) || length(outcome) != n || any(!is.finite(outcome)) ||
      any(outcome < 0 | outcome > spec$outcome$bounds[2L] | outcome != floor(outcome))) {
    stop("Provisional GLM outcomes must be integers within the declared outcome bounds.")
  }
  model$proxy <- outcome
  anchor <- fit_audit_glm(model, outcome, seq_len(n), rep(1, n), numeric(p))
  if (is.null(anchor)) stop("The penalized GLM for the provisional outcomes did not converge.")
  model$anchor <- anchor
  eta <- drop(z %*% anchor) + model$offset
  parts <- glm_terms(model, eta, outcome)
  if (length(spec$verify_predictors)) {
    return(compile_verified_glm(model, spec, term, data, x, eta, parts$score))
  }
  coefficient <- z * parts$outcome_coefficient / n
  if (!is.null(spec$tolerance)) {
    hessian <- crossprod(z * sqrt(glm_curvature(model, eta, outcome))) / n
    diag(hessian) <- diag(hessian) + model$ridge
    influence <- solve(hessian, glm_contrast_gradient(model, anchor))
    model$planning_weights <- drop(coefficient %*% influence)
    model$tolerance <- spec$tolerance
  }
  constant <- drop(crossprod(z, parts$score - parts$outcome_coefficient * outcome)) / n +
    model$ridge * anchor
  model$proxy_score <- constant + drop(crossprod(coefficient, outcome))
  model$component_names <- paste0(spec$name, "Score", seq_len(p))
  model$components <- lapply(seq_len(p), function(j) {
    target <- spec$outcome
    target$name <- model$component_names[j]
    target$outcome <- outcome_key(spec$outcome)
    target$case_weights <- coefficient[, j]
    target$constant <- constant[j]
    target
  })
  model
}

softplus <- function(x) pmax(x, 0) + log1p(exp(-abs(x)))

logistic_curvature <- function(x) stats::plogis(x) * stats::plogis(-x)

glm_curvature <- function(model, eta, y = 0) {
  switch(model$family,
    binomial = logistic_curvature(eta),
    poisson = exp(eta),
    negbin = (model$size + y) * logistic_curvature(eta - log(model$size))
  )
}

glm_terms <- function(model, eta, y) {
  if (model$family == "binomial") {
    loss <- ifelse(y == 1, softplus(-eta), softplus(eta))
    return(list(loss = loss, score = stats::plogis(eta) - y, outcome_coefficient = -1))
  }
  if (model$family == "poisson") {
    mean <- exp(eta)
    return(list(loss = mean - y * eta, score = mean - y, outcome_coefficient = -1))
  }
  delta <- eta - log(model$size)
  success <- stats::plogis(delta)
  failure <- stats::plogis(-delta)
  list(loss = model$size * softplus(delta) + y * softplus(-delta),
       score = model$size * success - y * failure, outcome_coefficient = -failure)
}

fit_audit_glm <- function(model, y, index, weights, start, tilt = 0) {
  z <- model$z[index, , drop = FALSE]
  offset <- model$offset[index]
  weights <- weights / model$n
  fn <- function(beta) {
    eta <- drop(z %*% beta) + offset
    loss <- glm_terms(model, eta, y)$loss
    sum(weights * loss) + model$ridge * sum(beta^2) / 2 + sum(tilt * beta)
  }
  gr <- function(beta) {
    eta <- drop(z %*% beta) + offset
    drop(crossprod(z, weights * glm_terms(model, eta, y)$score)) + model$ridge * beta + tilt
  }
  fit <- tryCatch(stats::optim(start, fn, gr, method = "BFGS",
                              control = list(reltol = 1e-12, maxit = 1000L)),
                  error = function(e) NULL)
  if (is.null(fit) || fit$convergence != 0 || any(!is.finite(fit$par))) return(NULL)
  fit$par
}
