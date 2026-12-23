\name{audit_followup}
\alias{audit_followup}
\alias{audit_diagnose}
\alias{audit_refine}
\title{Diagnose uncertainty and incorporate evidence from open cases}
\usage{
audit_diagnose(result, components = FALSE)

audit_followup(result, budget, unit = c("cases", "minutes"),
               targets = NULL, minutes = NULL, resolution_chance = 1,
               strategy = c("targeted", "random", "cheapest"), retry = FALSE)

audit_refine(plan, reviews)
}
\arguments{
  \item{components}{Show individual score diagnostics for a GLM. The default
    reports diagnostics on the scale of the analysis target.}
  \item{result}{An audit result from \code{audit_estimate()} or
  \code{audit_refine()}.}
  \item{budget}{Additional planned budget for this follow-up round.
  May be zero.}
  \item{unit}{Budget in cases or minutes.}
  \item{targets}{Optional subset of target names. The default is the
  undecided targets when a material-change margin is specified, or
  targets wider than their precision goal otherwise.}
  \item{minutes}{Estimated cost per follow-up for a time budget. A scalar applies to all
  cases, and a named vector overrides estimates by reviewed ID. The
  original planned cost is used for cases without overrides.}
  \item{resolution_chance}{Assumed probability of resolving an open case
  with available evidence. A scalar or named vector. Unspecified
  cases have assumption one. A zero chance excludes a case from the queue
  for every strategy. Other probabilities affect the targeted ranking.}
  \item{strategy}{The targeted strategy ranks by possible reduction in
  interval width, scaled by target tolerances and resolution chance,
  per unit of planned cost. The cheapest strategy orders by cost.
  The random strategy orders cases in a random permutation.}
  \item{retry}{Whether to reconsider cases attempted in earlier
  follow-up rounds. Use when pursuing new evidence.}
  \item{plan}{A follow-up plan returned by \code{audit_followup()}.}
  \item{reviews}{A filled \code{audit_sheet(plan)} data frame or its CSV
  path. Record what evidence was checked for each selected ID and enter
  newly verified values in the previously open outcome fields. Leave
  fields blank if the second review remains inconclusive. In a shared
  linkage audit, complete \code{reference_status} and \code{verified_id}
  only for newly resolved identity reviews. The elapsed \code{minutes}
  field is optional.}
}
\value{
\code{audit_diagnose()} returns one row per target with interval width,
the range contributed by known open cases, the maximum range still
associated with unreviewed cases and which source of uncertainty remains.
The field \code{best_width_after_known_followup} gives the potential
interval width if all presently known open contributions were verified.
Targets using the hybrid bounds omit that diagnostic because their
count constraints couple case contributions.
For a GLM contrast, the width from open outcomes and the width from
unreviewed units do not add linearly. The default contrast row therefore
gives the interval width and evidence route. Score-level widths are available
with \code{components = TRUE}.
\code{audit_followup()} returns a plan and the maximum range of the
chosen case contributions, including score components for GLMs.
The range is used for ranking the open cases.
\code{audit_refine()} returns the updated result with an evidence log,
round costs and separate primary estimates.
}
\description{Separates already observed gaps in the evidence from the
uncertainty about unreviewed units and plans re-examination of open cases.}
\details{
With individual outcomes bounded as specified at setup, the known
open width is the sum of the ranges of their weighted contributions.
This is a lower bound on the remaining hard-bound width if all other
cases were verified. It is a statement about the reviewed cases and
their verified inputs, with no extrapolation to the unreviewed units.
The unreviewed maximum width is also a hard-bound quantity, rather than
an estimate of how much narrower a confidence interval would become.

When a missing contribution with bounds \eqn{[l_i,u_i]} becomes known
to equal \eqn{z_i}, the lower and upper limits shift by
\eqn{z_i-l_i} and \eqn{z_i-u_i}, respectively. This uses only the newly
verified contribution to the finite cohort, even with an adaptively
selected or incomplete follow-up. The same primary confidence event
applies to any subset of correctly resolved cases. Unreviewed units retain
their original uncertainty. The primary audit's coverage setting and
assumptions continue to apply.

The updated result retains the primary sampling estimates in
\code{initial_estimates}. Updated sample sensitivity limits use the
original sample design. Once all sampled contributions for a target
are verified, the point and approximate interval are recomputed with
the original design weights. These approximate intervals apply as
ordinary design-based intervals when complete verification is achieved
by design. Reporting only selectively completed audits can affect their
coverage. The conservative interval uses the case-level update described
above. Existing verified values cannot be
replaced. Resolution must refer to the same analysis target and data
version. An evidence reference documents an adjudication but does not
establish its truth. The plan is for the additional stage alone.
}
\seealso{\code{\link{audit_results}}, \code{\link{audit_sheet}},
  \code{\link{audit_continue}}}
