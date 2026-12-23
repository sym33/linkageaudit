library(linkageaudit)

source(system.file("examples/review-fixture.R", package = "linkageaudit"), local = TRUE)
demo <- model_demo()
data <- demo$source

cohort <- audit_cohort(data, list(
  audit_glm("employment", linked_y ~ group + age,
            scenarios = list(list(group = "A"), list(group = "B")), tolerance = 0.05),
  audit_brier("paired", "linked_y", "p_age", 0.02, compare = "p_group", outcome = "employment")
))

# Simulated verification. In a real audit exchange sheets with the review team.
fill <- function(sample, open_id = character()) {
  audit_read(sample, demo_review(sample, demo, open_id))
}

set.seed(831)
pilot <- fill(audit_pilot(cohort, 3))
sample <- audit_draw(audit_plan(pilot, budget = 230, unit = "minutes"))
ids <- audit_sheet(sample)$id
open_id <- ids[data$group[match(ids, data$id)] == "B"][1L]
report <- audit_estimate(fill(sample, open_id),
                         material_change = c(employment = 0.05, paired = 0.02),
                         reference = c(paired = 0))
print(audit_results(report))

followup <- audit_followup(report, budget = 1, targets = "employment")
sheet <- audit_sheet(followup)
sheet$evidence <- "Independent simulated reference"
sheet$value_employment <- demo$reference$value_employment[match(sheet$id, demo$reference$id)]
final <- audit_refine(followup, sheet)
print(audit_results(final))
