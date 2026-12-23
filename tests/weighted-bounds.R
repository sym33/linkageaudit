library(linkageaudit)

n <- 8L
frame <- data.frame(id = seq_len(n), group = "all", proposed_id = NA_character_,
                    status = "no_candidate", minutes = 1, proxy = rep(0:1, each = 4),
                    p = seq(.1, .8, length.out = n), q = .4)
truth <- c(0, 1, 0, 0, 1, 0, 1, 1)
target <- audit_brier("pair", "proxy", "p", .02, compare = "q")
cohort <- audit_cohort(frame, target)
initial <- audit_pilot(cohort, 0)
pilot <- audit_read(initial, audit_sheet(initial))
plan <- audit_plan(pilot, 4L)
sample <- audit_draw(plan)
covered <- vapply(combn(n, 4, simplify = FALSE), function(indices) {
  sample$index <- indices
  sheet <- audit_sheet(sample)
  values <- truth[indices]
  sheet$decision <- ifelse(values == 1L, "missed_link", "no_link")
  sheet$verified_id <- ifelse(values == 1L, paste0("ref", indices), NA)
  sheet$value_pair <- values
  sheet$minutes <- 1
  open <- which(indices %in% c(2L, 7L))
  sheet[open, c("verified_id", "value_pair")] <- NA
  sheet$decision[open] <- "unresolved"
  reviewed <- audit_read(sample, sheet)
  result <- audit_estimate(reviewed, level = 0.9, material_change = .02)
  estimate <- audit_results(result)
  stopifnot(identical(estimate, result$estimates))
  legacy <- result
  legacy$estimates <- legacy$components
  legacy$components <- NULL
  stopifnot(identical(audit_results(legacy), estimate))
  stopifnot(estimate$reference == estimate$naive, estimate$level == .9,
            identical(estimate$prediction, "p"), identical(estimate$compare, "q"))
  reference <- mean((frame$p - truth)^2 - (frame$q - truth)^2)
  first <- estimate$bounded_lower <= reference + 1e-12 && estimate$bounded_upper >= reference - 1e-12
  follow <- audit_followup(result, 1L, targets = "pair")
  completed <- audit_sheet(follow)
  completed$value_pair <- truth[as.integer(completed$id)]
  completed$minutes <- rep(1, nrow(completed))
  completed$evidence <- rep("Separate test source", nrow(completed))
  refined <- audit_refine(follow, completed)
  last <- audit_results(refined)
  stopifnot(identical(last, refined$estimates))
  !first || (last$bounded_lower <= reference + 1e-12 && last$bounded_upper >= reference - 1e-12)
}, logical(1))
stopifnot(all(covered))

# Coarsened thresholds for high caps bound values between consecutive grid points.
project <- getFromNamespace("count_projection", "linkageaudit")
cuts <- c(1, 5, 12, 25)
grid <- expand.grid(a = 0:25, b = 0:25)
for (i in seq_len(nrow(grid))) {
  y <- as.numeric(grid[i, ])
  counts <- vapply(cuts, function(k) rep(sum(y >= k), 2), numeric(2))
  domain <- list(cap = 25, cuts = cuts, pilot = integer(), groups = list(1:2),
                 limits = list(counts))
  for (weights in list(c(-.2,.3), c(.2,.3), c(-.2,-.3))) {
    total <- sum(weights * y)
    range <- project(domain, weights, rep(NA_real_, 2))
    stopifnot(range[1] <= total + 1e-12, range[2] >= total - 1e-12)
  }
}
