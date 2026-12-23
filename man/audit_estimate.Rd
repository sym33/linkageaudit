\name{audit_estimate}
\alias{audit_estimate}
\title{Estimate full-cohort means and contrasts after review}
\usage{
audit_estimate(reviews, level = 0.95,
               estimator = c("difference", "review_only"), material_change = NULL,
               reference = NULL, weighted_bounds = c("hybrid", "concentration"),
               simultaneous = NULL)
}
\arguments{
  \item{reviews}{Validated second-wave review object returned by
  \code{audit_read()}. It carries its pilot and plan.}
  \item{level}{Confidence level between zero and one. It applies jointly
  to the registered targets when \code{simultaneous} is true.}
  \item{estimator}{The difference estimator uses provisional values as
  auxiliary information. The review-only estimator uses the same probability
  sample to estimate the target directly from audited outcomes.}
  \item{material_change}{Optional nonnegative margin in the target's units.
  Use a common scalar or a named vector specifying the targets to assess.
  Use the GLM contrast name to assess a model contrast.}
  \item{reference}{Optional value relative to which a margin is defined for
  a target. By default each target is compared to its provisional estimate.
  For example, give a paired Brier target a reference of zero to assess
  which model has a meaningfully smaller prediction error.}
  \item{weighted_bounds}{Method for conservative bounds of weighted binary
  or bounded count contributions. The hybrid method combines concentration
  and exact constraints on the numbers of outcomes above prespecified
  thresholds. The concentration option uses the version 0.6.0 method.}
  \item{simultaneous}{Use Bonferroni-adjusted conservative bounds across
  registered targets. With \code{NULL}, inherit the setting of a continued
  audit or use simultaneous coverage for cohorts from \code{audit_linkage()}
  and per-target coverage for other cohorts.}
}
\value{An audit result with review evidence, costs and one row per analysis
target in \code{$estimates}. Use \code{\link{audit_results}} to read or
export the table.}
\description{Estimates the target statistics with sampling uncertainty
under stratified random review, and accounts for unresolved outcomes.}
\details{
The estimator adds exact pilot corrections and expands the within-stratum
mean corrections from the independent second draw. This is design-unbiased
conditional on the pilot when the reference outcomes are available.
The review-only option uses zero auxiliary contributions for this computation.
The analysis concerns the finite source cohort. The design-unbiasedness
statement applies to linear targets and the estimated GLM scores.

When an audited outcome is missing, its contribution is allowed to vary
over that target's specified bounds. In that case the single adjusted
estimate is omitted and the two estimated sensitivity endpoints are
reported. Unverified outcomes may exist outside the sample. The
conservative intervals account for uncertainty from sampling the endpoint
values as well as uncertainty within the specified outcome bounds.

Approximate intervals use finite population corrections and
Satterthwaite degrees of freedom. If there is no sampled variation and a
relevant stratum was not fully reviewed, the approximate interval is
omitted. Conservative intervals invert hypergeometric probabilities
and use a union bound for binary contributions with constant weights
within strata. For bounded contributions with varying weights, including
paired Brier scores, they use concentration bounds for sampling without replacement.
For weighted binary and integer count outcomes the hybrid method also
bounds the numbers of threshold exceedances within strata and provisional
outcome groups. It projects these counts through the case weights and
intersects the result with a concentration interval, using half the error
allowance for each interval construction.
The conservative interval is intersected with the finite cohort's
hard bounds given all verified values and admissible ranges. In case of
an empty intersection, only the hard bounds are reported and a conflict
is flagged. These intervals can be wide. Coverage assumes the prespecified bounds,
the executed probability design and correct resolved review decisions.
The tolerance flag compares the width of the conservative interval to
twice the specified tolerance. The reported level for each row describes
that target. When requested, the result also records the simultaneous level
of its conservative bounds at this audit stage. A sequence of additional
draws with repeated decisions needs prespecified error allocations across
stages for a single joint guarantee over time.
A material-change margin classifies increases and decreases beyond the margin,
results within the margin, or undetermined cases. The assessment uses the
conservative interval. Sample sensitivity limits show how the estimate could
change under different admissible completions of the reviewed outcomes.
They omit uncertainty from drawing the sample.

The result applies count constraints to the current verified data.
Use \code{\link{audit_glm_estimate}} for additional GLM details.
}
\seealso{\code{\link{audit_results}}, \code{\link{audit_read}},
  \code{\link{audit_diagnose}}, \code{\link{audit_refine}}}
