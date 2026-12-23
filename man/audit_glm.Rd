\name{audit_glm}
\alias{audit_glm}
\alias{audit_glm_estimate}
\title{Audit a generalized linear model contrast}
\usage{
audit_glm(name, formula, family = c("binomial", "poisson", "negbin"),
          contrast = NULL, scenarios = NULL, cap = NULL, size = NULL,
          ridge = 0.05, score_tolerance = 0.03, tolerance = NULL, outcome = name,
          verify_predictors = NULL)
audit_glm_estimate(result, name = NULL)
}
\arguments{
  \item{name}{Unique model target name. With \code{audit_glm_estimate()},
    select one or more registered names. By default all models are returned.}
  \item{formula}{Model formula whose left side is the provisional outcome column.
    Supply provisional predictors and known offsets for all source units.
    The provisional design must have full column rank.}
  \item{family}{Bernoulli with logit link, Poisson with log link, or negative
    binomial with log link and a fixed size.}
  \item{contrast}{A design column name or a named numeric vector representing
    a linear combination of coefficients. The default selects the second
    design column if present and the first otherwise.}
  \item{scenarios}{Alternative to \code{contrast}. Supply two lists of named,
    scalar predictor settings. Other predictors keep their values for each
    source unit. The target is the second standardized mean prediction minus
    the first on the outcome scale.}
  \item{cap}{Integer upper bound for both provisional and reference counts
    in Poisson and negative binomial targets.}
  \item{size}{Positive, prespecified negative binomial size.}
  \item{ridge}{Positive penalty on the mean squared fitted linear predictor,
    excluding offsets and including the intercept.}
  \item{score_tolerance}{Positive planning tolerance for model score
    components with fixed predictors. With verified predictors, it sets
    planning tolerances for the reviewed fields relative to their ranges.}
  \item{tolerance}{Optional positive half-width goal in the reported contrast
    units. With fixed predictors, primary sample allocation can also use
    the provisional contrast influence.}
  \item{outcome}{Name appended to \code{value_} in the review form. Use a
  shared outcome name and the same bounds to collect the value once for a
  GLM, a mean or contrast, and other compatible analysis targets.}
  \item{verify_predictors}{Named list of hard bounds on the true values of
    numeric predictors to verify along with the outcome. For example,
    \code{list(exposure = c(0, 1), age = c(18, 100))} adds the review fields
    \code{value_exposure} and \code{value_age}. Audited predictors enter
    as additive terms. Use a coefficient contrast with this option.}
  \item{result}{An audit result from \code{audit_estimate()} or \code{audit_refine()}.}
}
\description{Estimates model contrasts from a probability sample with
verified outcomes and, optionally, verified predictors. The estimand is
the prespecified penalized model fitted to the verified source cohort.}
\details{
The model minimizes the mean negative log likelihood plus \code{ridge} times
half the mean squared linear predictor evaluated on the provisional design,
excluding offsets. The penalty stays fixed when verification changes a
predictor. Coefficient contrasts refer to the original model matrix and,
for logit and log links, are expressed on the link scale. Standardized contrasts
average predictions over the same fixed source units under both sets of
predictor settings. They describe model-adjusted associations.
The count families fit working likelihoods to the prespecified bounded
outcome. If the scientific outcome is a capped count, apply the cap
consistently to the provisional and reference measurements before analysis.

With fixed predictors, survey estimates of the likelihood score at the provisional fit determine
a conservative confidence region using curvature of the penalized likelihood.
The package integrates a lower bound on likelihood curvature along each
possible departure from the provisional or adjusted fit. It projects the
score intervals along the contrast with an explicit curvature remainder.
For standardized binary contrasts it also accounts for the paired
predictions made on each person. The resulting bounds can be wide.
The confidence level covers the score coordinates jointly within a model.
Use \code{audit_estimate(..., simultaneous = TRUE)} to cover several
registered targets jointly.

For binomial and Poisson the point estimate uses the audit score to correct
the penalized fit. For negative binomial the point comes from a design-weighted
penalized fit with the prespecified size. Approximate intervals use the
linearized design variance, with a finite-population correction within
each second-wave stratum. They can be unavailable when the sample provides
no positive variance estimate. When reviewed outcomes remain open, the
sample sensitivity limits bound how the point estimate would vary if those
outcomes were completed within their declared bounds. They are conditional
on the drawn sample and exclude sampling uncertainty. Once the last reviewed
outcome is verified, the point and approximate interval use the original
sample design. A fully verified census determines the contrast to numerical
precision.
}
\value{\code{audit_glm()} returns a target for \code{audit_cohort()}.
\code{audit_glm_estimate()} returns one row per selected model with the target
name, family, contrast scale, provisional and audited point estimates,
conservative and approximate interval limits, sample sensitivity limits, unresolved-case count,
confidence level, conservative radius in orthonormalized coordinates,
estimator and evidence conflict flag.}
\seealso{\code{\link{audit_brier}}, \code{\link{audit_cohort}},
  \code{\link{audit_estimate}}}
\examples{
audit_glm("employment", registered ~ group + age,
          scenarios = list(list(group = "A"), list(group = "B")))
audit_glm("visits", visits_registered ~ group + offset(log(exposure)),
          family = "negbin", contrast = "groupB", cap = 12, size = 2.5)
audit_glm("training", registered ~ group + qualification,
          contrast = "qualification", outcome = "employment",
          verify_predictors = list(qualification = c(0, 1)))
}
\section{Verifying predictors and outcomes together}{
For \code{verify_predictors}, the verified fields enter a two-phase
weighted GLM. With the default difference option in \code{audit_estimate()},
the fit uses positive calibration weights when they can match the totals
of the provisional score variables and preserve the stratum counts. The
pilot and any fully sampled strata contribute with weight one. The fit
uses the original sampling weights when calibration is infeasible or
produces ratios outside 0.05 to 20 relative to the original weights. The
review-only option always uses the original sampling weights.

Approximate intervals use linearized sampling variance with stratum-level
finite population corrections. Their coverage relies on the usual
linearization approximation for a fully verified probability sample.
Conservative bounds project the
finite-population bounds for the score at the fixed provisional fit through
the ridge lower bound on curvature. They use the declared predictor and
outcome ranges and can be much wider than the approximate intervals.
When a sampled outcome or verified predictor is open, the report provides
conservative bounds. Once all sampled inputs are verified, it can also
report the point estimate and the approximate interval. With a complete
verified cohort, both intervals collapse to the fitted contrast.

Use \code{audit_followup()} and \code{audit_refine()} to resolve sampled
values or \code{audit_continue()} for an additional draw. The guide
\emph{Audit adjusted regression contrasts} includes a worked example.
}
