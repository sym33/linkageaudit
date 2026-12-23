\name{audit_plan}
\alias{audit_pilot}
\alias{audit_plan}
\alias{audit_draw}
\title{Draw and budget a two-wave audit}
\usage{
audit_pilot(cohort, per_stratum = 3L, budget = NULL, unit = c("cases", "minutes"))

audit_plan(pilot, budget, unit = c("cases", "minutes"),
           strategy = c("targeted", "proportional", "unmatched",
                        "optimall", "link_errors"),
           unmatched_weight = 4, calibrate_minutes = FALSE)

audit_draw(plan)
}
\arguments{
  \item{cohort}{A cohort prepared by \code{audit_cohort()}.}
  \item{per_stratum}{Maximum number to draw in each stratum for the pilot.
  At least two units are reserved for the second wave when possible.}
  \item{pilot}{Completed pilot review returned by \code{audit_read()}.}
  \item{budget}{Combined budget for the pilot and second wave.
  Optionally set this before drawing the pilot to reserve the minimum
  second-wave budget and reduce the pilot size where necessary.}
  \item{unit}{Counting cases uses a common cost and needs no duration inputs. Counting
  minutes uses the recorded pilot duration where available and estimated
  costs per stratum for the second wave.}
  \item{strategy}{Allocation rule. The targeted rule uses the estimated
  variance of the corrections for all targets. Proportional allocation
  uses stratum size and the unmatched rule increases the weight of strata
  with no accepted link. The optimall rule uses the same pilot information
  as the targeted rule in a fixed-size Wright allocation. The link_errors
  rule allocates for the variance of the linkage-error indicator instead
  of the variances of target corrections.}
  \item{unmatched_weight}{Relative case weight for strata without an
  accepted link under the unmatched strategy.}
  \item{calibrate_minutes}{Whether to estimate second-wave costs by averaging
  the recorded pilot times and two copies of the original planned cost per
  stratum. Available for minute budgets.}
  \item{plan}{Allocation object as returned by \code{audit_plan()}.}
}
\value{The draw functions return a sample for \code{audit_sheet()}.
\code{audit_plan()} returns the allocation, cost and review budget.}
\description{Draws a pilot and a disjoint stratified random second sample
from the remaining source units.}
\details{
Two reviews are reserved per nonempty stratum in wave two, or the whole
stratum where only one unit remains. Use \code{set.seed()} to reproduce draws.

The targeted rule allocates additional reviews by marginal reduction in
weighted design variance per case or estimated minute. Pilot variances are pooled
toward the overall variance with a positive floor. Unresolved outcomes
are excluded when estimating the planning variances and stay in the analysis
as bounded values. For unequal costs the greedy allocation is approximate.
The optimall strategy divides standard deviations by square roots of
estimated costs and searches for a feasible fixed-size Wright allocation.
Any unallocated minutes are spent using the targeted rule. Both methods
use the same objective when all costs are equal.

The time cap applies to planned costs. Actual durations may be recorded in
the review sheet when available. Final analysis assumes every selected row was reviewed or marked
unresolved, regardless of realized cost.

If the budget cannot cover the minimum allocation, the error reports
the minimum required. Specify a budget when drawing the pilot to leave
room for the second wave. If recorded pilot time exceeds its estimate,
review the total budget before drawing the remaining units.
}
\seealso{\code{\link{audit_cohort}}, \code{\link{audit_sheet}},
  \code{\link{audit_estimate}}, \code{\link{audit_continue}}}
