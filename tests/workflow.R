library(linkageaudit)

d <- data.frame(id = sprintf("%03d", 1:12), group = rep(c("A", "B"), each = 6L),
                proposed_id = rep(c("X", NA, NA, "Y", NA, NA), 2L),
                status = "review", minutes = rep(c(2, 5, 5, 2, 5, 5), 2L),
                proxy = rep(c(1, 0, 0, 1, 0, 0), 2L))
truth <- data.frame(id = d$id,
                    verified_id = c("X", "H", NA, NA, NA, NA, "X", "K", "J", "Y", NA, NA),
                    value_rate = c(1, 1, 0, 0, 0, 0, 1, 1, 1, 1, 0, 0))
truth$value_total <- 100 * truth$value_rate
d$proxy_total <- 100 * d$proxy
targets <- list(audit_target("rate", "proxy", c(0, 1), .1, c(B = 1, A = -1), binary = TRUE),
                audit_target("total", "proxy_total", c(0, 100), 10))
cohort <- audit_cohort(d, targets)
fill <- function(sample, unknown = character(), file = NULL) {
  form <- audit_sheet(sample)
  i <- match(form$id, truth$id)
  form$verified_id <- truth$verified_id[i]
  accepted <- !is.na(form$proposed_id)
  found <- !is.na(form$verified_id)
  correct <- accepted & found & form$verified_id == form$proposed_id
  form$decision <- ifelse(accepted, ifelse(correct, "correct_link", "wrong_link"),
                          ifelse(found, "missed_link", "no_link"))
  form$minutes <- d$minutes[i]
  form$value_rate <- truth$value_rate[i]
  form$value_total <- truth$value_total[i]
  mask <- form$id %in% unknown
  form$decision[mask] <- "unresolved"
  form[mask, c("verified_id", "value_rate", "value_total")] <- NA
  if (!is.null(file)) {
    write.csv(form, file, row.names = FALSE, na = "")
    return(audit_read(sample, file))
  }
  audit_read(sample, form)
}

set.seed(16)
file <- tempfile(fileext = ".csv")
pilot <- audit_pilot(cohort, 1L)
initial <- fill(pilot, file = file)
unlink(file)
stopifnot(identical(initial$sample$index, pilot$index),
          length(pilot$index) == 2L,
          length(audit_pilot(cohort, budget = 37, unit = "minutes")$index) == 0L,
          inherits(try(audit_pilot(cohort, budget = 27, unit = "minutes"), silent = TRUE), "try-error"),
          inherits(try(audit_plan(initial, 12, "minutes"), silent = TRUE), "try-error"))

census_plan <- audit_plan(initial, 48, "minutes")
census <- audit_draw(census_plan)
complete <- audit_estimate(fill(census))
target_values <- c(mean(truth$value_rate[d$group == "B"]) - mean(truth$value_rate[d$group == "A"]),
                   mean(truth$value_total))
e <- complete$estimates
equal <- function(x, y) max(abs(x - y)) < 1e-10
stopifnot(complete$reviewed == nrow(d), complete$observed_minutes == 48,
          equal(e$estimate, target_values), equal(e$bounded_lower, target_values),
          equal(e$bounded_upper, target_values), equal(e$approx_lower, target_values),
          equal(e$approx_upper, target_values))
direct <- audit_estimate(fill(census), estimator = "review_only",
                       material_change = c(total = 20, rate = 0.1))
stopifnot(equal(direct$estimates$estimate, target_values),
          equal(direct$estimates$naive, e$naive),
          identical(direct$estimates$assessment, c("material_increase", "within_margin")))

longer <- initial
longer$minutes <- initial$minutes * 1.4
calibrated <- audit_plan(longer, 60, "minutes", calibrate_minutes = TRUE)
costs <- calibrated$allocation
stopifnot(calibrated$planned <= 60 + 1e-9,
          all(costs$minutes_per_case[costs$pilot_times_recorded > 0] == (5 * 2 + 7) / 3),
          all(costs$minutes_per_case[costs$pilot_times_recorded == 0] == 2))

unknown <- d$id[c(1, 7)]
initial <- fill(pilot, unknown)
plan <- audit_plan(initial, 48, "minutes")
partial <- audit_estimate(fill(audit_draw(plan), unknown))
e <- partial$estimates
stopifnot(all(is.na(e$estimate)), all(e$reviewed_unknown == 2L),
          equal(e$sensitivity_upper - e$sensitivity_lower, c(1 / 3, 100 / 6)),
          equal(e$sensitivity_lower, e$bounded_lower),
          equal(e$sensitivity_upper, e$bounded_upper),
          all(e$bounded_lower - 1e-12 <= target_values & e$bounded_upper + 1e-12 >= target_values))

plan <- audit_plan(fill(pilot), 38, "minutes", "unmatched")
sample <- audit_draw(plan)
sheet <- audit_sheet(sample)
bad <- sheet[-1L, ]
stopifnot(inherits(try(audit_read(sample, bad), silent = TRUE), "try-error"),
          inherits(try(audit_read(sample, sheet), silent = TRUE), "try-error"),
          plan$planned <= 38, length(unique(c(pilot$index, sample$index))) ==
            length(pilot$index) + length(sample$index))

# A rejected proposal uses wrong_link even when no replacement exists.
verified <- fill(sample)
sheet$verified_id <- verified$verified_id
sheet$decision <- verified$decision
sheet$value_rate <- verified$values[, 1L]
sheet$value_total <- verified$values[, 2L]
sheet$minutes <- verified$minutes
row <- which(!is.na(sheet$proposed_id))[1L]
sheet <- sheet[c(setdiff(seq_len(nrow(sheet)), row), row), ]
row <- nrow(sheet)
sheet[row, c("value_rate", "value_total")] <- 0
sheet$verified_id[row] <- NA_character_
sheet$decision[row] <- "no_link"
problem <- tryCatch(audit_read(sample, sheet), error = conditionMessage)
stopifnot(grepl(paste("data row(s)", row), problem, fixed = TRUE),
          grepl("Use wrong_link", problem, fixed = TRUE))
sheet$decision[row] <- "wrong_link"
stopifnot(inherits(audit_read(sample, sheet), "linkage_audit_reviews"))

# Exhaust all second draws in the two strata with three remaining units.
initial <- fill(pilot)
plan <- audit_plan(initial, 10L)
stopifnot(all(plan$allocation$n == 2L))
pairs <- lapply(plan$remaining, function(x) combn(x, 2L, simplify = FALSE))
choices <- do.call(expand.grid, lapply(pairs, seq_along))
estimates <- lapply(seq_len(nrow(choices)), function(i) {
  sample <- audit_draw(plan)
  sample$index <- unlist(Map(`[[`, pairs, as.integer(choices[i, ])), use.names = FALSE)
  audit_estimate(fill(sample))$estimates
})
points <- do.call(rbind, lapply(estimates, `[[`, "estimate"))
stopifnot(equal(colMeans(points), target_values))

if (requireNamespace("optimall", quietly = TRUE)) {
  targeted <- audit_plan(initial, 11L, strategy = "targeted")
  reference <- audit_plan(initial, 11L, strategy = "optimall")
  stopifnot(identical(targeted$allocation$n, reference$allocation$n))
  quality <- audit_plan(initial, 11L, strategy = "link_errors")
  changed_targets <- initial
  changed_targets$sample$cohort$targets[[1L]]$tolerance <- 1e-7
  same_quality <- audit_plan(changed_targets, 11L, strategy = "link_errors")
  stopifnot(identical(quality$allocation$n, same_quality$allocation$n))
}

# Check the hypergeometric inversion against a direct search for every
# possible observation in small strata, with either sign of a contrast.
invert <- getFromNamespace("binary_stratum_bounds", "linkageaudit")
for (n in c(2L, 4L, 5L)) {
  for (x in 0:n) {
    for (w in c(-0.25, 0.33)) {
      observed <- c(rep(1, x), rep(0, n - x))
      totals <- seq.int(x, x + 7L - n)
      compatible <- phyper(x, totals, 7L - totals, n) >= 0.025 &
        phyper(x - 1L, totals, 7L - totals, n, lower.tail = FALSE) >= 0.025
      expected <- range(totals[compatible] * w)
      stopifnot(equal(invert(cbind(observed, observed) * w, w, 7L, 0.025), expected))
    }
  }
}
