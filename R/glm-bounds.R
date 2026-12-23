glm_certify <- function(model, center, scores, known) {
  eta <- drop(model$z %*% center) + model$offset
  norms <- sqrt(rowSums(model$z^2))
  minimum_y <- replace(known, is.na(known), 0)
  maximum_y <- replace(known, is.na(known), model$cap)
  size <- sqrt(sum(pmax(abs(scores$bounded_lower), abs(scores$bounded_upper))^2))
  radius <- glm_integrated_radius(model, eta, norms, size, minimum_y)
  interval <- glm_contrast_bounds(model, center, radius)

  # Project the score box along the contrast gradient and account for
  # the change in curvature of the likelihood and of the contrast.
  if (is.finite(radius) && radius > 0) {
    departure <- radius * norms
    limits <- glm_curvature_limits(model, eta - departure, eta + departure,
                                   minimum_y, maximum_y)
    lower <- limits$lower
    upper <- limits$upper
    midpoint <- lower / 2 + upper / 2
    if (all(is.finite(midpoint))) {
      hessian <- crossprod(model$z * sqrt(midpoint)) / model$n
      diag(hessian) <- diag(hessian) + model$ridge
      direction <- tryCatch(solve(hessian, glm_contrast_gradient(model, center)),
                            error = function(e) NULL)
      if (!is.null(direction) && all(is.finite(direction))) {
        # Use the realized linear operator, including any numerical solve error.
        error <- glm_contrast_gradient(model, center) - drop(hessian %*% direction)
        projected <- abs(drop(model$z %*% direction))
        remainder <- radius * (sqrt(sum(error^2)) +
          sum(norms * projected * (upper - lower) / 2) / model$n)
        contrast_error <- glm_contrast_error(model, center, radius)
        a <- -direction * scores$bounded_lower
        b <- -direction * scores$bounded_upper
        linear <- glm_contrast(model, center) +
          c(sum(pmin(a, b)), sum(pmax(a, b))) +
          c(-1, 1) * (remainder + contrast_error)
        if (all(is.finite(linear))) {
          candidate <- c(max(interval[1L], linear[1L]), min(interval[2L], linear[2L]))
          if (candidate[1L] <= candidate[2L]) interval <- candidate
        }
      }
    }
  }
  list(interval = interval, radius = radius)
}

glm_curvature_limits <- function(model, lo, hi, minimum_y, maximum_y) {
  lower <- pmin(glm_curvature(model, lo, minimum_y), glm_curvature(model, hi, minimum_y))
  upper <- pmax(glm_curvature(model, lo, maximum_y), glm_curvature(model, hi, maximum_y))
  if (model$family != "poisson") {
    peak <- if (model$family == "binomial") 0 else log(model$size)
    crosses <- lo <= peak & peak <= hi
    upper[crosses] <- glm_curvature(model, rep(peak, sum(crosses)), maximum_y[crosses])
  }
  weight <- model$curvature_weight
  if (!is.null(weight)) {
    lower <- lower * weight
    upper <- upper * weight
  }
  list(lower = lower, upper = upper)
}

glm_integrated_radius <- function(model, eta, norms, size, minimum_y) {
  outer <- size / model$ridge
  if (!is.finite(outer) || outer == 0) return(outer)
  supports <- function(radius) {
    d <- (radius * norms) %o% (seq_len(8L) / 8)
    # The lower curvature envelope decreases with distance. Right endpoints
    # of the eight segments bound its integral from below.
    curvature <- pmin(glm_curvature(model, eta - d, minimum_y),
                      glm_curvature(model, eta + d, minimum_y))
    average <- rowMeans(curvature)
    if (!is.null(model$curvature_weight)) average <- average * model$curvature_weight
    gram <- crossprod(model$z * sqrt(average)) / model$n
    least <- min(eigen(gram, symmetric = TRUE, only.values = TRUE)$values)
    lower <- model$ridge + max(0, least - 1e-12 * max(1, abs(gram)))
    radius * lower > size * (1 + 1e-10)
  }
  last <- 0
  for (radius in outer * 2^seq(-10, -1)) {
    if (supports(radius)) {
      for (step in seq_len(8L)) {
        mid <- (last + radius) / 2
        if (supports(mid)) radius <- mid else last <- mid
      }
      return(radius)
    }
    last <- radius
  }
  for (step in seq_len(8L)) {
    mid <- (last + outer) / 2
    if (supports(mid)) outer <- mid else last <- mid
  }
  outer
}

glm_contrast_bounds <- function(model, center, radius) {
  deviation <- function(matrix) {
    half <- radius * sqrt(rowSums(matrix^2))
    half[is.nan(half)] <- 0
    half
  }
  if (is.null(model$scenarios)) {
    half <- radius * sqrt(sum(model$direction^2))
    return(glm_contrast(model, center) + c(-half, half))
  }
  inverse <- if (model$family == "binomial") stats::plogis else exp
  first <- model$scenarios[[1L]]
  second <- model$scenarios[[2L]]
  a <- drop(first$z %*% center) + first$offset
  b <- drop(second$z %*% center) + second$offset
  d_a <- deviation(first$z)
  d_b <- deviation(second$z)
  lower <- inverse(b - d_b) - inverse(a + d_a)
  upper <- inverse(b + d_b) - inverse(a - d_a)
  lower[is.nan(lower)] <- -Inf
  upper[is.nan(upper)] <- Inf
  if (model$family == "binomial") {
    d_gap <- deviation(second$z - first$z)
    common_lower <- b - a - d_gap
    common_upper <- b - a + d_gap
    # The maximum change for a fixed log-odds gap g is tanh(|g| / 4).
    lower <- pmax(lower, tanh(pmin(0, common_lower) / 4))
    upper <- pmin(upper, tanh(pmax(0, common_upper) / 4))
  }
  c(mean(lower), mean(upper))
}

glm_contrast_error <- function(model, center, radius) {
  if (is.null(model$scenarios)) return(0)
  curvature <- lapply(model$scenarios, function(scenario) {
    norm_squared <- rowSums(scenario$z^2)
    max_second <- if (model$family == "binomial") {
      sqrt(3) / 18
    } else {
      exp(drop(scenario$z %*% center) + scenario$offset + radius * sqrt(norm_squared))
    }
    mean(norm_squared * max_second)
  })
  radius^2 * sum(unlist(curvature)) / 2
}
