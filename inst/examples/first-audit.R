## ----synthetic-registers
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"),
       local = TRUE)

set.seed(220)
group <- rep(c("A", "B"), each = 300)
id <- sprintf("trainee%03d", seq_along(group))
registered <- rbinom(length(id), 1, ifelse(group == "A", .25, .78))
accepted <- registered == 1 & runif(length(id)) < ifelse(group == "A", .9, .6)
verified_id <- ifelse(registered == 1, paste0("job-", id), NA_character_)
demo <- list(
  source = data.frame(id, group,
                      proposed_id = ifelse(accepted, verified_id, NA_character_),
                      status = ifelse(accepted, "linked", "needs_search"),
                      employed = as.integer(accepted)),
  reference = data.frame(id, verified_id, value_employment = registered)
)

## ----cohort
target <- audit_target("employment", "employed", c(0, 1), tolerance = .10,
                       contrast = c(B = 1, A = -1), binary = TRUE)
cohort <- audit_cohort(demo$source, target)

## ----pilot
audit_dir <- tempfile("training-audit-")
dir.create(audit_dir)
total_cases <- 150L
set.seed(603)
pilot <- audit_pilot(cohort, per_stratum = 4, budget = total_cases)
saveRDS(pilot, file.path(audit_dir, "pilot.rds"))
invisible(audit_sheet(pilot, file.path(audit_dir, "pilot-blank.csv")))

## ----review
# For this demonstration only, fill the review form from the synthetic reference.
review_csv <- function(sample, stage) {
  returned <- file.path(audit_dir, paste0(stage, "-reviewed.csv"))
  write.csv(demo_review(sample, demo), returned, row.names = FALSE, na = "")
  returned
}
pilot_review <- audit_read(readRDS(file.path(audit_dir, "pilot.rds")),
                           review_csv(pilot, "pilot"))

## ----main
plan <- audit_plan(pilot_review, budget = total_cases)
main_sample <- audit_draw(plan)
saveRDS(main_sample, file.path(audit_dir, "main.rds"))
invisible(audit_sheet(main_sample, file.path(audit_dir, "main-blank.csv")))
main_review <- audit_read(readRDS(file.path(audit_dir, "main.rds")),
                          review_csv(main_sample, "main"))

## ----results
decide <- function(margin) {
  report <- audit_estimate(main_review, reference = c(employment = 0),
                           material_change = c(employment = margin))
  audit_results(report)
}
results <- rbind(decide(.10), decide(.40))
print(results[c("naive", "estimate", "bounded_lower", "bounded_upper",
                "material_change", "assessment")],
      digits = 3, row.names = FALSE)
write.csv(results, file.path(audit_dir, "results.csv"), row.names = FALSE)
