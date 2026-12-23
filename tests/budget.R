library(linkageaudit)

data <- data.frame(id = sprintf("id%02d", seq_len(24)), group = "A",
                   proposed_id = NA_character_, status = "no_candidate",
                   minutes = rep(3, 24), proxy = rep(c(0, 1), 12))
cohort <- audit_cohort(data, audit_target("rate", "proxy", c(0, 1), .15, binary = TRUE))
truth <- as.integer(seq_len(24) %% 3 == 0)
fill <- function(sample, open = integer()) {
  sheet <- audit_sheet(sample)
  i <- match(sheet$id, data$id)
  sheet$decision <- ifelse(i %in% open, "unresolved", ifelse(truth[i] == 1, "missed_link", "no_link"))
  sheet$verified_id <- ifelse(sheet$decision == "missed_link", paste0("ref", i), NA_character_)
  sheet$value_rate <- ifelse(i %in% open, NA, truth[i])
  sheet$minutes <- rep(3, nrow(sheet))
  audit_read(sample, sheet)
}

set.seed(49)
pilot <- fill(audit_pilot(cohort, 0))
sample <- audit_draw(audit_plan(pilot, 10L))
old_ids <- sample$index
first <- audit_estimate(fill(sample, old_ids[1:2]), material_change = c(rate = .15))
no_inputs <- audit_budget(first, 3, simulations = 8)
stopifnot("sample_more" %in% no_inputs$actions,
          all(c("followup_targeted", "followup_cheapest") %in% names(no_inputs$unavailable)))
mixed <- data.frame(status = "no_candidate", minutes = c(4, 12, 4, 12), resolved = c(TRUE, FALSE, TRUE, FALSE))
set.seed(18)
comparison <- audit_budget(first, 9, "minutes", calibration = mixed, simulations = 30)
set.seed(18)
again <- audit_budget(first, 9, "minutes", calibration = mixed, simulations = 30)
stopifnot(identical(comparison$projections, again$projections),
          identical(comparison$actions, c("report_now", "sample_more", "followup_targeted", "followup_cheapest")),
          all(comparison$projections$all_correct_within_budget <= comparison$projections$all_targets_decided),
          comparison$projections$mean_additional_cost[comparison$projections$action == "report_now"] == 0)
buffered <- audit_budget(first, 9, "minutes", calibration = mixed, simulations = 8, reserve = 3)
stopifnot(identical(buffered$actions, c("report_now", "sample_more")),
          buffered$plans$sample_more$continuation$budget == 6,
          buffered$additional_budget == 9, buffered$reserve == 3)
partial <- audit_budget(first, 3, resolution_chance = stats::setNames(0.8, "id01"),
                         simulations = 8)
stopifnot("followup_targeted" %in% names(partial$unavailable))

followup <- audit_followup(first, 1, targets = "rate")
sheet <- audit_sheet(followup)
sheet$value_rate <- truth[match(sheet$id, data$id)]
sheet$evidence <- "Second independently verified source"
sheet$minutes <- 2
refined <- audit_refine(followup, sheet)
extra <- audit_continue(refined, 14L)
new <- audit_draw(extra)
stopifnot(length(new$index) == 14L, !any(new$index %in% old_ids),
          extra$planned - extra$pilot_cost == 14)
result <- audit_estimate(fill(new))
stopifnot(result$reviewed == 24L, length(result$primary_history) == 1L,
          result$estimates$material_change == .15, nrow(result$followup_log) == 1L,
          result$evidence$attempted[match(sheet$id, result$evidence$cases$id)] == 1L,
          result$evidence$values[match(sheet$id, result$evidence$cases$id), 1L] == sheet$value_rate)
remaining_open <- setdiff(old_ids[1:2], match(sheet$id, data$id))
reference <- mean(truth)
stopifnot(result$estimates$bounded_lower <= reference,
          result$estimates$bounded_upper >= reference,
          abs(result$estimates$bounded_upper - result$estimates$bounded_lower - 1 / 24) < 1e-10,
          inherits(try(audit_continue(result, 1), silent = TRUE), "try-error"),
          length(remaining_open) == 1)

# On an already decided audit, retain the current report and skip spending.
census <- audit_estimate(fill(audit_draw(audit_plan(pilot, 24L))), material_change = 1)
stopifnot(identical(audit_budget(census, 4, simulations = 3)$actions, "report_now"))

second <- audit_estimate(fill(sample, old_ids), material_change = .1)
blocked <- audit_budget(second, 4, resolution_chance = .5, simulations = 4)
stopifnot(is.null(blocked$projections), grepl("No verified outcomes", blocked$projection_issue))

# Within this calibration, success and an 11-minute budget are incompatible.
small <- data[1:10, ]
small$proxy <- 0
cohort <- audit_cohort(small, audit_target("rate", "proxy", c(0, 1), .05, binary = TRUE))
pilot <- audit_pilot(cohort, 0)
draw <- audit_draw(audit_plan(audit_read(pilot, audit_sheet(pilot)), 10L))
form <- audit_sheet(draw)
form$decision <- ifelse(form$id == small$id[10L], "unresolved", "no_link")
form$value_rate <- ifelse(form$decision == "unresolved", NA_real_, 0)
observed <- audit_estimate(audit_read(draw, form), material_change = .05)
paired <- data.frame(status = "no_candidate", minutes = c(2, 18, 2, 18),
                     resolved = c(FALSE, TRUE, FALSE, TRUE))
set.seed(92)
tested <- audit_budget(observed, 11, "minutes", calibration = paired, simulations = 50)
stages <- tested$projections[tested$projections$action != "report_now", ]
stopifnot(nrow(stages) == 2L, all(stages$all_correct_within_budget == 0),
          all(stages$over_budget == stages$all_targets_decided),
          isTRUE(all.equal(stages[1L, -1L], stages[2L, -1L], check.attributes = FALSE)))

# Preserve outcome-specific times when pooling across statuses.
pooled <- data.frame(status = c("no_candidate", "other"),
                     minutes = c(2, 18), resolved = c(FALSE, TRUE))
tested <- audit_budget(observed, 11, "minutes", calibration = pooled,
                       resolution_chance = .5, simulations = 15)
stopifnot(tested$timing_diagnostics$source[tested$timing_diagnostics$resolved] == "pooled_same_outcome",
          all(tested$projections$all_correct_within_budget == 0))

# Swapping the durations lets every successful attempt fit within budget.
paired$minutes <- 20 - paired$minutes
set.seed(91)
tested <- audit_budget(observed, 11, "minutes", calibration = paired, simulations = 50)
stages <- tested$projections[tested$projections$action != "report_now", ]
stopifnot(all(stages$all_correct_within_budget > 0),
          identical(stages$all_correct_within_budget, stages$all_targets_decided))

# A case budget can compare options with outcomes alone, including follow-up.
small$minutes <- NULL
case_cohort <- audit_cohort(small, audit_target("rate", "proxy", c(0, 1), .05, binary = TRUE))
case_pilot <- audit_pilot(case_cohort, 0)
case_draw <- audit_draw(audit_plan(audit_read(case_pilot, audit_sheet(case_pilot)), 10L))
case_form <- audit_sheet(case_draw)
case_form$decision <- ifelse(case_form$id == small$id[10L], "unresolved", "no_link")
case_form$value_rate <- ifelse(case_form$decision == "unresolved", NA_real_, 0)
case_form$minutes <- NULL
case_report <- audit_estimate(audit_read(case_draw, case_form), material_change = .05)
case_plan <- audit_budget(case_report, 1, calibration = paired[c("status", "resolved")], simulations = 10)
stopifnot(case_report$minutes_recorded == 0L, "followup_targeted" %in% case_plan$actions,
          nrow(case_plan$projections) == 3L,
          inherits(try(audit_followup(case_report, 10, "minutes", targets = "rate"), silent = TRUE), "try-error"))

# With verified outcomes and provisional values all zero, every simulated
# truth is zero. A meaningful decrease is defined against 0.2 in this audit.
zero <- data
zero$proxy <- 0
zero_cohort <- audit_cohort(zero, audit_target("rate", "proxy", c(0, 1), .05,
                                            binary = TRUE))
empty <- audit_pilot(zero_cohort, 0)
base <- audit_read(empty, audit_sheet(empty))
draw <- audit_draw(audit_plan(base, 5L))
form <- audit_sheet(draw)
form$decision <- "no_link"
form$value_rate <- 0
current <- audit_estimate(audit_read(draw, form), material_change = .05, reference = .2)
set.seed(208L)
extra <- audit_budget(current, 19L, simulations = 30)
prospect <- extra$projections[extra$projections$action == "sample_more", ]
stopifnot(current$estimates$assessment == "undetermined", nrow(prospect) == 1L,
          prospect$all_correct_within_budget > 0, prospect$any_wrong_decision == 0)
