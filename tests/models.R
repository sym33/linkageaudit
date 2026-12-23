library(linkageaudit)

set.seed(812)
n <- 96L
d <- data.frame(id = sprintf("id%03d", seq_len(n)), group = rep(c("A", "B"), n / 2),
                status = rep(rep(c("secure", "check"), each = 2), n / 4),
                proposed_id = paste0("ref", seq_len(n)), minutes = 3,
                x = rnorm(n, sd = 2), exposure = runif(n, 0.75, 1.25))
y <- rbinom(n, 1, plogis(-0.2 + 0.7 * (d$group == "B") + 0.5 * d$x))
count <- pmin(rnbinom(n, size = 2, mu = d$exposure * exp(0.3 + 0.5 * (d$group == "B"))), 8)
d$proxy_y <- abs(y - as.integer(seq_len(n) %% 9 == 0))
d$proxy_count <- ifelse(seq_len(n) %% 7 == 0, 0, count)
d$p <- plogis(d$x)
d$q <- plogis(0.2 + 0.5 * d$x + (d$group == "B"))
specs <- list(
  audit_glm("binary", proxy_y ~ group + scale(x),
            scenarios = list(list(group = "A", x = -1), list(group = "B", x = 1))),
  audit_glm("poisson", proxy_count ~ group + x + offset(log(exposure)),
            family = "poisson", cap = 8, contrast = "groupB"),
  audit_glm("nb", proxy_count ~ group + x + offset(log(exposure)),
            family = "negbin", cap = 8, size = 2, contrast = c(groupB = 1, x = 0.3)),
  audit_brier("paired", "proxy_y", "p", 0.02, compare = "q", outcome = "binary"),
  audit_brier("single", "proxy_y", "p", 0.02, outcome = "binary")
)
cohort <- audit_cohort(d, specs)
verified <- function(sample, open = character()) {
  sheet <- audit_sheet(sample)
  stopifnot(identical(grep("^value_", names(sheet), value = TRUE),
                      c("value_binary", "value_poisson", "value_nb")))
  i <- match(sheet$id, d$id)
  sheet$verified_id <- sheet$proposed_id
  sheet$decision <- "correct_link"
  sheet$minutes <- 3
  sheet$value_binary <- y[i]
  sheet$value_poisson <- sheet$value_nb <- count[i]
  sheet[sheet$id %in% open, "value_binary"] <- NA
  audit_read(sample, sheet)
}

pilot <- audit_pilot(cohort, 3L)
census <- audit_draw(audit_plan(verified(pilot), n))
complete <- audit_estimate(verified(census))
prediction <- complete$estimates[match(c("paired", "single"), complete$estimates$target), ]
brier <- c(mean((d$p - y)^2 - (d$q - y)^2), mean((d$p - y)^2))
proxy_brier <- c(mean((d$p - d$proxy_y)^2 - (d$q - d$proxy_y)^2), mean((d$p - d$proxy_y)^2))
close_enough <- function(a, b, tolerance = 1e-10) all(abs(a - b) < tolerance)
stopifnot(close_enough(prediction$naive, proxy_brier), close_enough(prediction$estimate, brier),
          close_enough(prediction$bounded_lower, brier), close_enough(prediction$bounded_upper, brier))

# Independent census objectives in the original coefficient coordinates.
X <- model.matrix(~ group + scale(x), d)
W <- model.matrix(~ group + x, d)
penalized <- function(design, objective) {
  optim(rep(0, ncol(design)), function(beta) {
    eta <- drop(design %*% beta)
    objective(eta) + 0.05 * mean(eta^2) / 2
  }, method = "BFGS", control = list(reltol = 1e-13))$par
}
logit <- penalized(X, function(eta) -mean(dbinom(y, 1, plogis(eta), log = TRUE)))
poisson <- penalized(W, function(eta) -mean(dpois(count, d$exposure * exp(eta), log = TRUE)))
nb <- penalized(W, function(eta) -mean(dnbinom(count, size = 2, mu = d$exposure * exp(eta), log = TRUE)))
sc <- (-1 - mean(d$x)) / sd(d$x)
sc2 <- (1 - mean(d$x)) / sd(d$x)
truth <- c(plogis(sum(c(1, 1, sc2) * logit)) - plogis(sum(c(1, 0, sc) * logit)),
           poisson[2L], nb[2L] + 0.3 * nb[3L])
model <- audit_glm_estimate(complete)
stopifnot(close_enough(model$estimate, truth, 2e-5),
          close_enough(model$bounded_upper, model$bounded_lower),
          close_enough(model$approx_lower, model$estimate),
          all(model$estimator == "census"))

open <- d$id[census$index[1:4]]
partial <- audit_estimate(verified(census, open))
follow <- audit_followup(partial, length(open), targets = "binary")
sheet <- audit_sheet(follow)
stopifnot(setequal(sheet$id, open), all(sheet$open_targets == "binary"))
sheet$minutes <- 2
sheet$evidence <- "Simulated reference"
sheet$value_binary <- y[match(sheet$id, d$id)]
resolved <- audit_refine(follow, sheet)
stopifnot(close_enough(audit_glm_estimate(resolved)$estimate, truth, 2e-5),
          close_enough(resolved$estimates$estimate[match(c("paired", "single"), resolved$estimates$target)], brier))
file <- tempfile(fileext = ".csv")
write.csv(sheet, file, row.names = FALSE, na = "")
stopifnot(close_enough(audit_glm_estimate(audit_refine(follow, file))$estimate, model$estimate, 2e-5))
unlink(file)

draw <- audit_draw(audit_plan(verified(pilot), 52L))
partial <- audit_estimate(verified(draw))
p <- audit_glm_estimate(partial)
stopifnot(all(is.finite(p$estimate)), all(is.finite(p$approx_lower)),
          all(p$bounded_lower <= model$estimate & p$bounded_upper >= model$estimate),
          identical(p$estimator, c("difference_score", "difference_score", "review_weighted")))
ro <- audit_glm_estimate(audit_estimate(verified(draw), estimator = "review_only"))
stopifnot(all(is.finite(ro$estimate)),
          identical(ro$estimator, c("review_only_score", "review_only_score", "review_weighted")))
continued <- audit_estimate(verified(audit_draw(audit_continue(partial, n - 52L))))
stopifnot(close_enough(audit_glm_estimate(continued)$estimate, model$estimate, 2e-5))
stopifnot(inherits(try(audit_budget(partial, 12), silent = TRUE), "try-error"))
bad <- d
bad$p[1] <- Inf
stopifnot(inherits(try(audit_cohort(bad, specs), silent = TRUE), "try-error"))
bad <- d
bad$proxy_count[1] <- 9
stopifnot(inherits(try(audit_cohort(bad, specs), silent = TRUE), "try-error"))

# After the final open outcome is resolved, use the original sample weights.
reported <- audit_estimate(verified(draw, d$id[draw$index[1L]]),
                           material_change = c(paired = .02, binary = .05),
                           reference = c(paired = 0))
stopifnot(is.na(audit_glm_estimate(reported, "binary")$estimate))
next_review <- audit_followup(reported, 1, targets = "binary")
form <- audit_sheet(next_review)
form$evidence <- "Simulated reference"
form$value_binary <- y[match(form$id, d$id)]
completed <- audit_refine(next_review, form)
report <- audit_results(completed)
stopifnot(identical(report$target, c("binary", "poisson", "nb", "paired", "single")),
          identical(report$type, c("glm", "glm", "glm", "prediction", "prediction")),
          close_enough(report$estimate[1L], p$estimate[1L]),
          close_enough(report$approx_lower[1L], p$approx_lower[1L]),
          close_enough(report$estimate[4L], partial$estimates$estimate[partial$estimates$target == "paired"]),
          is.na(report$assessment[2L]), report$reference[4L] == 0,
          close_enough(report$reference[1L], report$naive[1L]),
          report$material_change[4L] == .02, report$material_change[1L] == .05)
more <- audit_estimate(verified(audit_draw(audit_continue(completed, 8))))
stopifnot(identical(more$material_change, c(paired = .02, binary = .05)),
          identical(more$reference, c(paired = 0)))
stopifnot(inherits(try(audit_estimate(verified(draw), reference = c(paired = 0)),
                           silent = TRUE), "try-error"))

# Two identical scenarios determine zero, even with unresolved audit outcomes.
same <- audit_cohort(d, audit_glm("binary", proxy_y ~ group + x,
                     scenarios = list(list(group = "A"), list(group = "A")), tolerance = .05))
read_binary <- function(sample) {
  sheet <- audit_sheet(sample)
  sheet$decision <- "correct_link"
  sheet$verified_id <- sheet$proposed_id
  sheet$value_binary <- y[match(sheet$id, d$id)]
  audit_read(sample, sheet)
}
same_pilot <- read_binary(audit_pilot(same, 2L))
same_fit <- audit_glm_estimate(audit_estimate(read_binary(audit_draw(audit_plan(same_pilot, 32)))))
stopifnot(same_fit$bounded_lower == 0, same_fit$bounded_upper == 0, same_fit$estimate == 0)

# Sample sensitivity includes every fit for a possible completion of the
# two unresolved reviewed outcomes. It is separate from population coverage.
review <- verified(draw)
open <- seq_len(2L)
keys <- match(c("binaryScore1", "nbScore1"), cohort$names)
outcomes <- cohort$outcomes
binary_columns <- which(outcomes == "binary")
nb_columns <- which(outcomes == "nb")
review$values[open, c(binary_columns, nb_columns)] <- NA
limits <- audit_glm_estimate(audit_estimate(review), c("binary", "nb"))
for (k in seq_len(nrow(limits))) {
  columns <- list(binary_columns, nb_columns)[[k]]
  endpoints <- if (k == 1L) c(0, 1) else c(0, 8)
  possibilities <- expand.grid(endpoints, endpoints)
  done <- review
  other <- list(nb_columns, binary_columns)[[k]]
  done$values[open, other] <- 0
  for (i in seq_len(nrow(possibilities))) {
    done$values[open, columns] <- as.numeric(possibilities[i, ])
    fitted <- audit_glm_estimate(audit_estimate(done), limits$target[k])$estimate
    stopifnot(limits$sensitivity_lower[k] - 1e-9 <= fitted,
              limits$sensitivity_upper[k] + 1e-9 >= fitted)
  }
}
stopifnot(identical(audit_diagnose(completed)$target, report$target),
          "binaryScore1" %in% audit_diagnose(completed, components = TRUE)$target)
