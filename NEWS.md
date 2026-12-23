# linkageaudit 0.12.2

- The first guide starts with a 150-case CSV audit and shows what the same
  estimate supports at two decision thresholds.

# linkageaudit 0.12.0

- `audit_linkage(missing_outcomes = "complete_case")` compares the means
  or group contrasts calculated from each rule's observed outcomes with
  the same audit estimate for the entire source cohort.

# linkageaudit 0.11.0

- `linkage_weighted_glm()` implements Chipperfield's adjusted score for
  Gaussian and binomial regression with complete one-to-one linkage and
  supplied precision under an exchangeable error model. It can correct
  within disjoint linkage blocks without forming a dense weight matrix.
  The regression vignette compares the estimate across precision values.

# linkageaudit 0.10.0

- `audit_glm(..., verify_predictors = ...)` verifies bounded numeric predictors
  and outcomes on the same sample. It fits a design-weighted or calibrated
  GLM and reports approximate and conservative limits for a coefficient
  contrast. The regression vignette shows a complete worked example.

# linkageaudit 0.9.2

- The package description and help explain the applications of sampled
  verification across linkage, analysis, prediction and data release.

# linkageaudit 0.9.1

- Case budgets work without a planned `minutes` column or recorded review
  durations. Review sheets can be returned without the timing column.
- The first-audit guide uses a budget in cases. Minute-based planning remains
  available when estimated costs are supplied.

# linkageaudit 0.9.0

- `audit_linkage()` and `audit_compare()` compare linkage rules using one
  independent review per source ID. Reports include error rates overall and
  by subgroup and signed differences from the verified analysis target.
- `audit_release()` reports attribute disclosure and utility for fixed release
  variants. `audit_estimate()` can cover the registered targets simultaneously.
- Means, GLM contrasts and Brier targets can share one verification field.
- A vignette compares three linkage rules and three release granularities in
  one audit, including a comparison with proportional allocation.

# linkageaudit 0.8.2

- An executable vignette compares three synthetic release granularities using
  one audit of attribute disclosure and a prespecified group difference.

# linkageaudit 0.8.1

- All five vignettes show the setup needed to run their code in a fresh R session.
- The first audit guide shows how to save each draw, exchange review CSVs and resume the audit.
- Review import errors identify affected data rows and explain how to record a rejected proposal.
- The first audit and Brier guides interpret the results produced by their examples.

# linkageaudit 0.8.0

- Five executable vignettes cover the first audit, open outcomes, prediction comparisons, regression and additional review time.
- New audits store a single report table in the result. The table returned by audit_results() matches the estimates field and can also be reconstructed from older audits.
- Cohorts, samples and imported reviews have compact console summaries.
- Budget projections preserve the comparison reference supplied for each target.

# linkageaudit 0.7.0

- Result exports include the confidence level, analysis reference and names of frozen prediction columns.
- Conservative bounds for weighted binary outcomes and capped counts combine concentration with exact count constraints.

# linkageaudit 0.6.0

- `audit_results()` reports means, contrasts and prediction comparisons in one table.
- Set margins by analysis target and optionally specify a comparison reference.
- Follow-up restores estimates under the original design when the sampled outcomes are complete. Sample sensitivity limits describe the impact of open outcomes.
- GLM bounds use integrated curvature and paired scenario predictions. Primary sampling can target a tolerance on the contrast scale.
