library(linkageaudit)

n <- 60L
index <- seq_len(n)
group <- rep(c("A", "B", "C"), each = 20L)
truth <- sprintf("%03d", index)
truth[group == "C" | index %% 7L == 0] <- NA_character_
strict <- replace(truth, group == "B" | index %% 4L == 0, NA_character_)
broad <- replace(truth, index %% 5L == 0, "999")
attribute <- as.integer(index %% 3L == 0 & !is.na(truth))
published <- function(id) as.integer(ifelse(is.na(id), 0, ifelse(id == "999", 1, attribute)))
data <- data.frame(id = sprintf("s%03d", index), group = group, status = "normal",
                   strict, broad, y_strict = published(strict),
                   y_broad = published(broad), without = 0L, with_release = 1L)
contrast <- audit_target("attribute", "y_strict", c(0, 1), .10, c(A = 1, B = -1), TRUE)
gain <- audit_brier("gain", "y_strict", "without", .10, "with_release", outcome = "attribute")
model <- audit_glm("model", y_strict ~ group, tolerance = .10, outcome = "attribute")
columns <- c(strict = "y_strict", broad = "y_broad")
cohort <- audit_linkage(data, c(strict = "strict", broad = "broad"), list(contrast, gain, model),
                       outcomes = list(attribute = columns, model = columns, gain = columns),
                       subgroups = c("A", "B", "C"))

fill_review <- function(sample, open = character()) {
  form <- audit_sheet(sample)
  stopifnot(!"proposed_id" %in% names(form),
            identical(grep("^value_", names(form), value = TRUE), "value_attribute"))
  i <- match(form$id, data$id)
  form$verified_id <- truth[i]
  form$reference_status <- ifelse(is.na(truth[i]), "no_match", "matched")
  form$value_attribute <- attribute[i]
  form$minutes <- NULL
  unresolved <- form$id %in% open
  form$reference_status[unresolved] <- "unresolved"
  form$verified_id[unresolved] <- NA_character_
  form
}

set.seed(250)
pilot <- audit_pilot(cohort, per_stratum = 2)
path <- tempfile(fileext = ".csv")
pilot_form <- fill_review(pilot)
utils::write.csv(pilot_form[nrow(pilot_form):1L, ], path, row.names = FALSE, na = "")
first <- audit_read(pilot, path)
stopifnot(identical(first$verified_id, pilot_form$verified_id))
unlink(path)
stopifnot(inherits(try(audit_pilot(cohort, budget = 100, unit = "minutes"), silent = TRUE), "try-error"),
          inherits(try(audit_plan(first, budget = 100, unit = "minutes"), silent = TRUE), "try-error"))

main <- audit_draw(audit_plan(first, budget = nrow(data)))
main_form <- fill_review(main)
bad_form <- main_form
bad_form$reference_status[1] <- "matched"
bad_form$verified_id[1] <- NA_character_
stopifnot(inherits(try(audit_read(main, bad_form), silent = TRUE), "try-error"))

full <- audit_estimate(audit_read(main, main_form), material_change = c(attribute = .1))
comparison <- audit_compare(full)
stopifnot(comparison$simultaneous_level == .95, comparison$level > .95, full$minutes_recorded == 0L)
metrics <- comparison$linkage
for (i in seq_len(nrow(metrics))) {
  m <- metrics[i, ]
  g <- is.na(m$group) | group == m$group
  claimed <- data[[m$variant]]
  correct <- !is.na(claimed) & !is.na(truth) & claimed == truth
  denominator <- if (m$metric == "false_link") !is.na(claimed) else !is.na(truth)
  errors <- sum(g & denominator & !correct)
  count <- sum(g & denominator)
  rate <- if (count > 0L) errors / count else NA_real_
  stopifnot(isTRUE(all.equal(m$cohort_rate, errors / sum(g))),
            isTRUE(all.equal(m$estimate, rate)), isTRUE(all.equal(m$lower, rate)),
            isTRUE(all.equal(m$upper, rate)), isTRUE(all.equal(m$denominator_estimate, as.numeric(count))))
}

group_gap <- function(y) mean(y[group == "A"]) - mean(y[group == "B"])
analyses <- subset(comparison$analysis, target == "attribute")
stopifnot(isTRUE(all.equal(analyses$provisional, c(group_gap(data$y_strict), group_gap(data$y_broad)))),
          all(abs(analyses$audited - group_gap(attribute)) < 1e-12),
          isTRUE(all.equal(analyses$difference, analyses$lower)))
brier <- subset(comparison$analysis, target == "gain")
stopifnot(isTRUE(all.equal(brier$provisional, 2 * c(mean(data$y_strict), mean(data$y_broad)) - 1)),
          all(abs(brier$audited - (2 * mean(attribute) - 1)) < 1e-12))
alternative_model <- audit_glm("standalone", y_broad ~ group, tolerance = .10)
data$proposed_id <- broad
standalone <- audit_cohort(data, alternative_model)
bare_pilot <- audit_pilot(standalone, per_stratum = 0L)
legacy_review <- function(sample) {
  form <- audit_sheet(sample)
  i <- match(form$id, data$id)
  form$verified_id <- truth[i]
  accepted <- !is.na(form$proposed_id)
  found <- !is.na(form$verified_id)
  same <- accepted & found & form$proposed_id == form$verified_id
  form$decision <- ifelse(same, "correct_link", ifelse(accepted, "wrong_link",
    ifelse(found, "missed_link", "no_link")))
  form$value_standalone <- attribute[i]
  audit_read(sample, form)
}
bare_main <- audit_draw(audit_plan(legacy_review(bare_pilot), nrow(data)))
bare_result <- audit_glm_estimate(audit_estimate(legacy_review(bare_main)))
model_result <- subset(comparison$analysis, target == "model" & variant == "broad")
stopifnot(isTRUE(all.equal(model_result$provisional, bare_result$naive, tolerance = 1e-6)),
          isTRUE(all.equal(model_result$audited, bare_result$estimate, tolerance = 1e-6)))

open_id <- main_form$id[which(main_form$reference_status == "matched")[1L]]
incomplete <- audit_estimate(audit_read(main, fill_review(main, open = open_id)))
stopifnot(any(audit_compare(incomplete)$linkage$reviewed_unknown > 0),
          all(is.finite(audit_compare(incomplete)$analysis$audited)))
diagnosis <- audit_diagnose(incomplete)
follow <- audit_followup(incomplete, 1, targets = diagnosis$target[diagnosis$open_cases > 0])
form <- audit_sheet(follow)
stopifnot(identical(as.character(form$id), open_id), !"proposed_id" %in% names(form))
form$reference_status <- "matched"
form$verified_id <- truth[match(form$id, data$id)]
form$evidence <- "Independent register search"
form$minutes <- NULL
refined <- audit_refine(follow, form)
stopifnot(all(audit_compare(refined)$linkage$reviewed_unknown == 0),
          isTRUE(all.equal(audit_compare(refined)$linkage$estimate, metrics$estimate)))

partial <- audit_draw(audit_plan(first, 36L, strategy = "proportional"))
early <- audit_estimate(audit_read(partial, fill_review(partial)), level = .90)
stopifnot(inherits(try(audit_continue(early, 100, unit = "minutes"), silent = TRUE), "try-error"))
next_draw <- audit_draw(audit_continue(early, 24L))
finished <- audit_estimate(audit_read(next_draw, fill_review(next_draw)))
stopifnot(finished$simultaneous_level == .90, finished$level == early$level,
          isTRUE(all.equal(audit_compare(finished)$linkage$estimate, metrics$estimate)))

variants <- data.frame(release = "wide", disclosure_target = "gain", utility_target = "attribute",
                       published = group_gap(data$y_broad))
release <- audit_release(full, variants, disclosure_limit = 0, utility_margin = 1)
stopifnot(isTRUE(all.equal(release$gain, 2 * mean(attribute) - 1)),
          isTRUE(all.equal(release$error, variants$published - group_gap(attribute))),
          release$meets_both, release$simultaneous_level == .95)

# Compare observed outcomes per rule while keeping the verified cohort fixed.
with_missing <- data
with_missing$y_strict[is.na(strict)] <- NA_integer_
with_missing$y_broad[is.na(broad)] <- NA_integer_
with_missing$aux <- data$y_strict
contrast$proxy <- "aux"
gain$proxy <- "aux"
proposals <- c(strict = "strict", broad = "broad")
rejected <- function(expr, message) {
  error <- tryCatch(expr, error = identity)
  stopifnot(inherits(error, "error"), grepl(message, conditionMessage(error), fixed = TRUE))
}
rejected(audit_linkage(with_missing, proposals, contrast, list(attribute = columns)),
         "Missing provisional outcomes")
rejected(audit_linkage(with_missing, proposals, gain, list(gain = columns),
                       missing_outcomes = "complete_case"), "available for means and group contrasts")
rejected(audit_linkage(with_missing, proposals, contrast, list(attribute = columns),
                       missing_outcomes = "complete_case"), "required group")

single_group <- audit_target("attribute", "aux", c(0, 1), .10, c(A = 1, C = 0), TRUE)
overall <- audit_target("overall", "aux", c(0, 1), .10, binary = TRUE, outcome = "attribute")
cc <- audit_linkage(with_missing, proposals, list(single_group, overall),
                    list(attribute = columns, overall = columns), missing_outcomes = "complete_case")
pilot <- audit_pilot(cc, per_stratum = 1)
reviewed <- audit_read(pilot, fill_review(pilot))
main <- audit_draw(audit_plan(reviewed, nrow(data)))
cc_table <- audit_compare(audit_estimate(audit_read(main, fill_review(main))))$analysis
expected <- c(vapply(with_missing[columns], function(y) mean(y[group == "A"], na.rm = TRUE), numeric(1)),
              vapply(with_missing[columns], function(y) mean(y, na.rm = TRUE), numeric(1)))
stopifnot(max(abs(cc_table$provisional - expected)) < 1e-12,
          max(abs(cc_table$audited - rep(c(mean(attribute[group == "A"]), mean(attribute)), each = 2))) < 1e-12)
