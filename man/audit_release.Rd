\name{audit_release}
\alias{audit_release}
\title{Compare release variants against disclosure and utility limits}
\usage{
audit_release(result, releases, disclosure_limit, utility_margin)
}
\arguments{
  \item{result}{An audit result with the preregistered disclosure and utility
    targets evaluated on the same set of independently verified outcomes.}
  \item{releases}{Data frame with unique \code{release} names, a
    \code{disclosure_target} and a \code{utility_target} from the audit,
    and the numeric \code{published} estimate for the utility analysis
    computed from each release.}
  \item{disclosure_limit}{Maximum accepted value of the registered disclosure
    gain, in that target's units.}
  \item{utility_margin}{Maximum absolute error in the published estimate
    relative to the verified analysis target, in that target's units.}
}
\description{Reports the additional disclosure and the signed statistical
error of each fixed release using the same verified cases.}
\details{
Higher values of the disclosure target must represent more disclosure. One
example for binary attribute disclosure uses \code{audit_brier()} with hard
guesses, scoring the baseline guess first and the release-informed guess
second. Their paired loss difference is the gain in correct guesses
attributable to the release under the specified rule.

The utility error is the published statistic minus the verified source-cohort
statistic. The two bounds subtract the verified interval endpoints in reverse
order. A release meets both criteria when its disclosure upper bound is at
most the limit and its full utility error interval lies within the utility
margin. The recorded simultaneous level can be set with
\code{audit_estimate(..., simultaneous = TRUE)}. A blank level indicates that
the result does not carry a simultaneous level for the comparison.
}
\value{A data frame with a row per release, the disclosure estimate and
interval, the utility error and interval, each assessment, and
\code{meets_both}.}
\seealso{\code{\link{audit_linkage}}, \code{\link{audit_compare}},
  \code{\link{audit_brier}}}
