library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"), local = TRUE)
demo <- employment_demo()
cohort_data <- demo$source
reference <- demo$reference

contrast <- c(B = 1, A = -1)
cohort <- audit_cohort(cohort_data, list(
  audit_target("employment", "employed", c(0, 1), 0.05, contrast, binary = TRUE),
  audit_target("income", "income", c(0, 80000), 1500, contrast)
))

# The supplied reference stands in for independent review of synthetic data.
set.seed(901L)
open <- cohort_data$id[runif(nrow(cohort_data)) < 0.08]
verify <- function(sample) audit_read(sample, demo_review(sample, demo, open))

set.seed(603L)
pilot <- audit_pilot(cohort, budget = 600, unit = "minutes")
plan <- audit_plan(verify(pilot), budget = 600, unit = "minutes")
sample <- audit_draw(plan)
result <- audit_estimate(verify(sample), material_change = c(employment = 0.05, income = 1500))
print(result)

print(audit_diagnose(result))

# A new check finds documented values for selected open cases.
followup <- audit_followup(result, budget = 24, unit = "minutes", minutes = 4)
form <- audit_sheet(followup)
i <- match(form$id, reference$id)
form$value_employment <- reference$value_employment[i]
form$value_income <- reference$value_income[i]
form$minutes <- rep(4, nrow(form))
form$evidence <- rep("Synthetic example reference", nrow(form))
refined <- audit_refine(followup, form)
print(refined)

# Scenario comparison with declared, illustrative follow-up inputs.
# The calculation is for planning. The estimates above use the completed audit.
set.seed(609L)
comparison <- audit_budget(refined, budget = 120, unit = "minutes", reserve = 12,
                           followup_minutes = 6, resolution_chance = 0.7, simulations = 48)
print(comparison)
