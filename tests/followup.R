library(linkageaudit)

frame <- data.frame(id = sprintf("id%02d", 1:8), group = rep(c("A", "B"), c(2, 6)),
                    proposed_id = NA_character_, status = "no_candidate",
                    minutes = 1, proxy = 0)
target <- audit_target("rate", "proxy", c(0, 1), 0.05, c(B = 1, A = -1), binary = TRUE)
cohort <- audit_cohort(frame, target)
truth <- c(1, 0, 0, 0, 1, 0, 1, 0)
unknown <- c(1L, 3L, 5L)
review <- function(sample) {
  sheet <- audit_sheet(sample)
  index <- match(sheet$id, frame$id)
  open <- index %in% unknown
  sheet$decision <- ifelse(open, "unresolved",
                          ifelse(truth[index] == 1, "missed_link", "no_link"))
  sheet$verified_id <- ifelse(sheet$decision == "missed_link", paste0("ref", index),
                             NA_character_)
  sheet$value_rate <- ifelse(open, NA, truth[index])
  audit_read(sample, sheet)
}
resolutions <- function(plan) {
  sheet <- audit_sheet(plan)
  sheet$value_rate <- truth[match(sheet$id, frame$id)]
  sheet$minutes <- rep(2, nrow(sheet))
  sheet$evidence <- rep("Independent reference", nrow(sheet))
  sheet
}
eq <- function(x, y) isTRUE(all.equal(x, y, tolerance = 1e-10))
initial <- review(audit_pilot(cohort, 0))
complete <- audit_estimate(review(audit_draw(audit_plan(initial, 8))),
                           material_change = 0.25)
diagnosis <- audit_diagnose(complete)
stopifnot(eq(diagnosis$known_open_width, 5 / 6),
          eq(diagnosis$unreviewed_max_width, 0),
          diagnosis$next_source_of_evidence == "known_open_cases_limit_precision")
follow <- audit_followup(complete, 1)
stopifnot(identical(follow$cases$id, frame$id[1L]), eq(unname(follow$maximum_width_gain), 0.5))
for (strategy in c("targeted", "random", "cheapest")) {
  none <- audit_followup(complete, 3, resolution_chance = 0, strategy = strategy)
  stopifnot(nrow(audit_sheet(none)) == 0, none$planned == 0)
  available <- audit_followup(complete, 3, resolution_chance = c(id01 = 0),
                              strategy = strategy)
  stopifnot(setequal(available$cases$id, frame$id[unknown[-1L]]),
            available$planned == 2)
}
refined <- audit_refine(follow, resolutions(follow))
stopifnot(eq(refined$estimates$bounded_lower, complete$estimates$bounded_lower),
          eq(refined$estimates$bounded_upper, complete$estimates$bounded_upper - 0.5),
          eq(audit_diagnose(refined)$known_open_width, 1 / 3),
          refined$followup_rounds$observed_minutes == 2)
last <- audit_followup(refined, 3, targets = "rate")
done <- audit_refine(last, resolutions(last))
real <- mean(truth[frame$group == "B"]) - mean(truth[frame$group == "A"])
stopifnot(eq(done$estimates$estimate, real), eq(done$estimates$bounded_lower, real),
          eq(done$estimates$bounded_upper, real),
          nrow(done$followup_rounds) == 2, !anyDuplicated(done$followup_log$id),
          identical(complete$estimates, done$initial_estimates))
empty <- audit_followup(done, 1)
stopifnot(nrow(audit_sheet(empty)) == 0L, identical(audit_refine(empty, audit_sheet(empty)), done))
blank <- audit_sheet(follow)
stopifnot(inherits(try(audit_refine(follow, blank), silent = TRUE), "try-error"))
wrong_id <- resolutions(follow)
wrong_id$id <- "unreviewed"
stopifnot(inherits(try(audit_refine(follow, wrong_id), silent = TRUE), "try-error"))
failed <- resolutions(follow)
failed$value_rate <- NA
failed$evidence <- "Source was inconclusive"
still_open <- audit_refine(follow, failed)
stopifnot(!frame$id[1L] %in% audit_followup(still_open, 5)$cases$id,
          frame$id[1L] %in% audit_followup(still_open, 5, retry = TRUE)$cases$id)
named <- audit_followup(complete, 2.5, "minutes",
                        minutes = stats::setNames(c(3, 2, 2), frame$id[unknown]))
stopifnot(nrow(named$cases) == 1L, named$planned == 2,
          !frame$id[1L] %in% named$cases$id)
csv <- tempfile(fileext = ".csv")
write.csv(resolutions(follow), csv, row.names = FALSE, na = "")
stopifnot(eq(audit_refine(follow, csv)$estimates, refined$estimates))
unlink(csv)

# All equally likely second-wave draws. The decision to follow up a
# sampled open outcome may depend on the particular draw and report.
plan <- audit_plan(initial, 4L)
draws <- combn(which(frame$group == "B"), 2L, simplify = FALSE)
actual_lower <- sum(pmin(cohort$weights[unknown, 1L], 0)) +
  sum((cohort$weights[, 1L] * truth)[-unknown])
actual_upper <- sum(pmax(cohort$weights[unknown, 1L], 0)) +
  sum((cohort$weights[, 1L] * truth)[-unknown])
covered <- vapply(draws, function(b) {
  sample <- audit_draw(plan)
  sample$index <- c(1L, 2L, b)
  first <- audit_estimate(review(sample), level = 0.90, material_change = 0.01)
  chosen <- audit_followup(first, if (first$estimates$bounded_lower < -0.25) 1 else 2,
                           targets = "rate")
  out <- audit_refine(chosen, resolutions(chosen))
  success <- first$estimates$bounded_lower <= actual_lower + 1e-10 &&
    first$estimates$bounded_upper >= actual_upper - 1e-10
  if (success) {
    stopifnot(out$estimates$bounded_lower <= real + 1e-10,
              out$estimates$bounded_upper >= real - 1e-10)
  }
  success
}, logical(1))
stopifnot(mean(covered) >= 0.90)
