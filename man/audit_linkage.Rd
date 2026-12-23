\name{audit_linkage}
\alias{audit_linkage}
\alias{audit_compare}
\title{Compare linkage rules with a shared audit}
\usage{
audit_linkage(data, proposals, targets = list(), outcomes = list(),
              subgroups = NULL, tolerance = 0.05,
              missing_outcomes = c("error", "complete_case"))

audit_compare(result, margin = result$material_change)
}
\arguments{
  \item{data}{One row per source person, with \code{id}, \code{group},
    \code{status}, and the proposal and analysis columns.
    Include all eligible source IDs, even those without any accepted proposal.
    A time budget also needs \code{minutes}, with constant planned costs
    within strata as in \code{audit_cohort()}.}
  \item{proposals}{Character vector named by variant. Each value names a
    column containing a proposed target ID as text or a blank for no proposal.
    Target IDs from all variants must use the same namespace.}
  \item{targets}{Optional analysis specifications from \code{audit_target()},
    \code{audit_brier()} or \code{audit_glm()}. The provisional column in each
    specification is the auxiliary value used to plan the audit and estimate
    the verified target.}
  \item{outcomes}{Optional list keyed by the analysis target names. Each entry
    names one provisional outcome column per variant, as a character
    vector named by variant. The analysis uses its registered definition,
    predictors, weights and, where applicable, penalty for every variant.
    Define how to code nonmatches before comparing outcomes.}
  \item{subgroups}{Optional labels from \code{group} for separate linkage
    rates. Cohort-wide rates are included automatically.}
  \item{tolerance}{Positive desired half-width on the cohort-rate scale for
    planning checks of linkage rates. It does not set a pass threshold.}
  \item{missing_outcomes}{Use \code{"complete_case"} to calculate a mean or
    group contrast from observed provisional outcomes for each variant. Code
    unavailable outcomes as \code{NA}. Each required group must contain an
    observed outcome. The default requires complete provisional columns.}
  \item{result}{Completed audit result from \code{audit_estimate()} or
    \code{audit_refine()} on the shared cohort.}
  \item{margin}{Maximum absolute deviation from the verified analysis target.
    A scalar or named vector. Omit to use the result's material-change margins.}
}
\description{Audits different linkage rules or acceptance thresholds
on the same source cohort and with one independent adjudication per case.}
\details{
Use the ordinary pilot, plan, draw, review, and estimation functions. The
design splits each group and status by agreement between proposals and by
whether any variant accepts a link. The shared review form asks for
\code{reference_status} (\code{matched}, \code{no_match} or \code{unresolved})
and the confirmed target ID if present. It keeps proposals out of the form.
The verifier must search beyond the proposed candidates to establish that a
target record is absent. The comparison assumes at most one valid target ID
per source person. Report unknown reference values as open cases.

A false link is an accepted proposal different from the verified ID, or a
proposal when no true link exists. A missed link is a verified match that the
variant did not recover. A wrong proposal can count in both categories when
the true match exists. Each error is reported as a rate over the specified
source population and as a conditional rate. The latter divides false links
by accepted proposals and missed links by people with a true match. The
missed-link ratio interval propagates uncertainty in both counts. A known
zero denominator yields an undefined conditional rate. If the lower bound
includes zero, the ratio bounds apply when the denominator is positive.

For an analysis with supplied variant outcomes, the reported difference is
the variant's statistic minus the fixed-cohort statistic under verified
outcomes. A single conservative interval for the verified statistic yields
all variant-specific intervals. A complete-case comparison changes the
provisional statistic and keeps the verified target defined over the
entire source cohort. The auxiliary value in \code{targets} must be complete.
By default, \code{audit_estimate()} uses a
Bonferroni adjustment over the registered linkage and analysis targets for
simultaneous coverage at the chosen audit stage. Register the comparisons
before drawing the sample. See \code{audit_estimate()} for repeated draws.
}
\value{\code{audit_linkage()} returns an audit cohort.
  \code{audit_compare()} returns a list containing a long \code{linkage}
  table (\code{NA} under \code{group} denotes the full cohort), an \code{analysis}
  table when variant outcomes were supplied, the per-target level, the
  simultaneous level when used, and the number of reviewed people.
  The \code{cohort_rate} columns use the source cohort or subgroup as denominator.
  The \code{estimate}, \code{lower} and \code{upper} columns use the denominator
  printed in that row. If simultaneous coverage is disabled, an interval
  formed from two target intervals is covered when both constituent intervals
  cover, with a Bonferroni lower bound on the resulting coverage.}
\seealso{\code{\link{audit_cohort}}, \code{\link{audit_read}},
  \code{\link{audit_estimate}}, \code{\link{audit_release}}}
\examples{
d <- data.frame(id = c("s1", "s2", "s3", "s4"), group = "all",
                status = "standard", minutes = 2,
                strict = c("t1", NA, NA, NA), broad = c("t1", "t2", "t3", NA))
cohort <- audit_linkage(d, c(strict = "strict", broad = "broad"))
audit_sheet(audit_pilot(cohort, per_stratum = 0))
}
