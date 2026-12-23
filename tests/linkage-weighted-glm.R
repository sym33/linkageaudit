library(linkageaudit)

linked <- data.frame(source = 1:12, target = 13:24, block = rep(c("B", "A"), each = 6),
                     x = rep(0:5, 2), exposure = rep(c(1, 1.1), 6),
                     y = c(0, 1, 0, 0, 1, 0, 0, 1, 0, 1, 1, 1))
fit <- function(data = linked, precision = c(A = .8, B = .9), family = "gaussian", ridge = 0) {
  linkage_weighted_glm(y ~ block + x + offset(log(exposure)), data, precision,
                       "source", "target", block = "block", family = family, ridge = ridge)
}

# Compare the fast block calculation with a direct solve of Equation 13.
exchangeable <- function(q, n) {
  m <- matrix((1 - q) / (n - 1), n, n)
  diag(m) <- q
  m
}
q <- matrix(0, 12, 12)
q[1:6, 1:6] <- exchangeable(.9, 6)
q[7:12, 7:12] <- exchangeable(.8, 6)
expected <- drop(solve(q, linked$y))
x <- model.matrix(~ block + x, linked)
offset <- log(linked$exposure)
stopifnot(isTRUE(all.equal(fit()$adjusted_response, expected, tolerance = 1e-12)),
          isTRUE(all.equal(coef(fit()), coef(lm.fit(x, expected - offset)), tolerance = 1e-12)),
          isTRUE(all.equal(coef(fit(precision = 1)), coef(lm(y ~ block + x + offset(log(exposure)), linked)))),
          any(expected < 0), any(expected > 1))
logit <- fit(family = "binomial")
stopifnot(max(abs(crossprod(x, plogis(drop(x %*% coef(logit)) + offset) - expected))) < 2e-5,
          isTRUE(all.equal(coef(fit(precision = 1, family = "binomial")),
                           coef(glm(y ~ block + x + offset(log(exposure)), linked, family = binomial())),
                           tolerance = 1e-5)))
for (family in c("gaussian", "binomial")) {
  fitted <- fit(family = family, ridge = .05)
  mean <- drop(x %*% coef(fitted)) + offset
  if (family == "binomial") mean <- plogis(mean)
  score <- crossprod(x, mean - expected + .05 * drop(x %*% coef(fitted)))
  stopifnot(max(abs(score)) < 2e-5)
}
permutation <- c(6:1, 12:7)
stopifnot(isTRUE(all.equal(coef(fit(linked[permutation, ])), coef(fit()), tolerance = 1e-12)))

reject <- function(expr, pattern) {
  error <- tryCatch(expr, error = identity)
  stopifnot(inherits(error, "error"), grepl(pattern, conditionMessage(error), fixed = TRUE))
}
reject(fit(precision = c(A = .8, C = .9)), "every observed block")
reject(fit(precision = .5), "greater than 0.5")
reject(fit(transform(linked, target = replace(target, 1L, NA))), "nonmissing")
reject(fit(transform(linked, target = 1L)), "IDs must be unique")
reject(fit(linked[c(1, 7:12), ]), "singleton block")
reject(fit(linked[c(1:2, 7:8), ], precision = .5 + 1e-10), "close to singular")
reject(fit(transform(linked, y = 2), family = "binomial"), "coded as 0/1")
separated <- transform(linked, y = as.integer(x > 2))
reject(fit(separated, precision = 1, family = "binomial"), "adjusted binomial score")
stopifnot(all(is.finite(coef(fit(separated, precision = .75, family = "binomial", ridge = .05)))))

# The three possible swaps have the same probability. Averaging the
# corrected responses over the swaps and identity recovers the true y.
small <- data.frame(source = 1:3, target = 4:6, x = c(0, 1, 4), y = c(0, 2, 7))
permutations <- list(1:3, c(2, 1, 3), c(3, 2, 1), c(1, 3, 2))
corrected <- vapply(permutations, function(i) {
  d <- transform(small, y = y[i], target = target[i])
  linkage_weighted_glm(y ~ x, d, 0.8, "source", "target")$adjusted_response
}, numeric(3))
stopifnot(max(abs(drop(corrected %*% c(.7, .1, .1, .1)) - small$y)) < 1e-12)
