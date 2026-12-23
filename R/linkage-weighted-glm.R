linkage_weighted_glm <- function(formula, data, precision, source_id, linked_id,
                                 block = NULL, family = c("gaussian", "binomial"), ridge = 0) {
  family <- match.arg(family)
  if (!inherits(formula, "formula") || length(formula) != 3L || !is.symbol(formula[[2L]])) {
    stop("Supply a model formula with a single linked outcome column on the left.")
  }
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data))) {
    stop("Supply a nonempty data frame with unique column names.")
  }
  if (!is.numeric(ridge) || length(ridge) != 1L || !is.finite(ridge) || ridge < 0) {
    stop("ridge must be a finite nonnegative number.")
  }
  if (identical(source_id, linked_id)) stop("Supply distinct source and linked ID columns.")
  for (field in list(source_id, linked_id)) {
    id <- linkage_weighted_column(data, field, "ID")
    if (anyDuplicated(id)) stop("IDs must be unique on each side of the one-to-one linkage.")
  }
  groups <- if (is.null(block)) rep("all", nrow(data)) else linkage_weighted_column(data, block, "Block")
  rows <- split(seq_len(nrow(data)), groups)
  groups <- names(rows)
  if (!is.numeric(precision) || any(!is.finite(precision)) || any(precision <= 0.5 | precision > 1)) {
    stop("precision must be greater than 0.5 and at most 1.")
  }
  if (length(precision) == 1L && is.null(names(precision))) {
    precision <- rep(precision, length(groups))
  } else {
    if (anyDuplicated(names(precision)) || !setequal(names(precision), groups)) {
      stop("Supply one common precision or name one precision for every observed block.")
    }
    precision <- precision[groups]
  }
  size <- lengths(rows)
  if (any(size == 1L & precision != 1)) stop("A singleton block requires precision = 1.")
  # The exchangeable matrix is the identity on block means and has
  # eigenvalue q - (1 - q)/(m - 1) on contrasts within a block of size m.
  contrast_scale <- precision - (1 - precision) / pmax(size - 1L, 1L)
  if (any(contrast_scale <= sqrt(.Machine$double.eps))) {
    stop("The assumed linkage matrix is too close to singular.")
  }

  frame <- stats::model.frame(formula, data, na.action = stats::na.fail)
  y <- stats::model.response(frame)
  if (!(is.numeric(y) || is.logical(y)) || !is.null(dim(y)) || any(!is.finite(y)) ||
      (family == "binomial" && any(!y %in% c(0, 1)))) {
    stop("Supply a finite numeric outcome, coded as 0/1 for binomial regression.")
  }
  x <- stats::model.matrix(attr(frame, "terms"), frame)
  offset <- stats::model.offset(frame)
  n <- nrow(data)
  if (is.null(offset)) offset <- numeric(n)
  if (nrow(x) != n || !ncol(x) || any(!is.finite(x)) || any(!is.finite(offset))) {
    stop("Supply a finite model matrix and offset for every linked row.")
  }
  decomp <- qr(x)
  if (decomp$rank != ncol(x)) stop("The model matrix needs full column rank.")

  adjusted <- as.numeric(y)
  for (b in seq_along(rows)) {
    if (precision[b] == 1) next
    i <- rows[[b]]
    center <- mean(y[i])
    adjusted[i] <- center + (y[i] - center) / contrast_scale[b]
  }
  if (any(!is.finite(adjusted))) stop("The adjusted outcome is non-finite.")

  if (family == "gaussian") {
    coefficients <- qr.coef(decomp, adjusted - offset) / (1 + ridge)
  } else {
    z <- sqrt(n) * qr.Q(decomp)
    model <- list(z = z, offset = offset, family = family, ridge = ridge, n = n)
    # Changing the responses modifies only the linear term of the logit loss.
    tilt <- drop(crossprod(z, y - adjusted)) / n
    beta <- fit_audit_glm(model, y, seq_len(n), rep(1, n), numeric(ncol(x)), tilt = tilt)
    if (is.null(beta)) stop("Could not solve the adjusted binomial score equation.")
    eta <- drop(z %*% beta) + offset
    score <- drop(crossprod(z, stats::plogis(eta) - adjusted)) / n + ridge * beta
    information <- crossprod(z * sqrt(logistic_curvature(eta))) / n
    if (max(abs(score)) > 1e-6 ||
        (ridge == 0 && min(eigen(information, symmetric = TRUE, only.values = TRUE)$values) <= 1e-8)) {
      stop("The adjusted binomial score has no numerically stable finite fit at this precision and ridge.")
    }
    coefficients <- stats::setNames(numeric(ncol(x)), colnames(x))
    coefficients[decomp$pivot] <- backsolve(qr.R(decomp), sqrt(n) * beta)
  }
  if (any(!is.finite(coefficients))) stop("The adjusted coefficients are non-finite.")
  list(coefficients = coefficients, adjusted_response = adjusted, family = family, ridge = ridge,
       diagnostics = data.frame(block = groups, n = unname(size), precision = unname(precision),
                                amplification = unname(1 / contrast_scale)))
}

linkage_weighted_column <- function(data, field, label) {
  if (!is.character(field) || length(field) != 1L || !field %in% names(data)) {
    stop(label, " must name one column in data.")
  }
  value <- data[[field]]
  if (!(is.character(value) || is.factor(value) || is.numeric(value)) || !is.null(dim(value)) ||
      anyNA(value) || any(!nzchar(as.character(value))) || (is.numeric(value) && any(!is.finite(value)))) {
    stop(label, " column must contain finite, nonmissing, nonempty values.")
  }
  as.character(value)
}
