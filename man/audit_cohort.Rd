\name{audit_cohort}
\alias{audit_cohort}
\alias{audit_target}
\title{Define the cohort and its analysis targets}
\usage{
audit_cohort(data, targets)
audit_target(name, proxy, bounds, tolerance, contrast = NULL, binary = FALSE,
             outcome = name)
}
\arguments{
  \item{data}{Data frame with one row per source unit, including units without a
  proposed link. Supply unique \code{id}, \code{group}, \code{proposed_id} (missing
  for unaccepted links), and \code{status}. The
  group, status and acceptance indicator together define the sampling strata.
  For a time budget, supply estimated \code{minutes} as positive numbers
  constant within each stratum. Omit them when budgeting by cases.}
  \item{targets}{One target or a list of analysis targets created by
  \code{audit_target()}, \code{audit_brier()} or \code{audit_glm()}. Give each target a distinct name.}
  \item{name}{Short name used in results and review column names.}
  \item{proxy}{Column of \code{data} with a finite provisional outcome for
  every source unit, within \code{bounds}.}
  \item{bounds}{Two finite hard bounds for a reference outcome. If an
  outcome is capped by definition, apply the same cap to the proxy and
  reference.}
  \item{tolerance}{Positive target-specific precision in the units of the
  estimate. The targeted allocation sums design variances divided by
  squared tolerances.}
  \item{contrast}{Optional named numeric coefficients for a linear combination
  of group means. Unlisted groups get weight zero. The default is the
  overall cohort mean.}
  \item{binary}{Whether reference outcomes are binary. Requires bounds
  \code{c(0, 1)} and enables hypergeometric confidence bounds.}
  \item{outcome}{Name appended to \code{value_} in the review form. Give
  several targets the same outcome name and bounds to collect it once.}
}
\value{An analysis target or the prepared cohort used in \code{audit_pilot()}.}
\description{Prepares a finite source population, provisional outcomes and
the means or contrasts the audit should estimate.}
\details{Use one common group for an overall mean. If planned costs vary
within a stratum, add cost bands to \code{status} before drawing.
Define what absence from the second register means for each target.
For a register-presence indicator a confirmed absence is zero. A substantive
outcome unavailable outside that register may require a separate reference
or explicit bounds. A missing proposed ID alone provides no verification.
Shared outcomes must satisfy the most restrictive of the registered type
requirements, such as integer values for a count model.}
\seealso{\code{\link{audit_pilot}}, \code{\link{audit_sheet}},
  \code{\link{audit_estimate}}}
\examples{
d <- data.frame(id = as.character(1:6), group = "all",
                proposed_id = c("a", "b", "c", NA, NA, NA),
                status = rep(c("accepted", "unmatched"), each = 3),
                minutes = rep(c(2, 6), each = 3),
                provisional = rep(c(1, 0), each = 3))
target <- audit_target("registered", "provisional", c(0, 1), 0.05,
                       binary = TRUE)
cohort <- audit_cohort(d, target)
nrow(audit_sheet(audit_pilot(cohort)))
}
