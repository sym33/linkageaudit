\name{audit_results}
\alias{audit_results}
\title{Read and export the audit results}
\usage{
audit_results(result)
}
\arguments{
  \item{result}{An audit result from \code{\link{audit_estimate}} or
    \code{\link{audit_refine}}.}
}
\description{Returns one row per registered analysis target, in registration
order. The table is ready to export with \code{write.csv()}.}
\value{A data frame. The following columns describe the estimate and
the evidence from the current audit.
\describe{
  \item{\code{target}, \code{type}, \code{scale}}{Registered target
    and its units or scale. GLM rows also give the \code{family}.
    Prediction rows identify \code{prediction} and, for a paired
    Brier target, \code{compare}. The difference is first minus second.}
  \item{\code{naive}, \code{estimate}}{Provisional and audited point
    estimates. The audited estimate can be missing while sampled
    outcomes are unresolved.}
  \item{\code{level}, \code{bounded_lower}, \code{bounded_upper}}{Nominal
    confidence level and conservative interval. The level applies
    to each target.}
  \item{\code{approx_lower}, \code{approx_upper}}{Approximate design-based
    limits where available. Rare corrections, small samples and incomplete
    outcomes can limit their use.}
  \item{\code{sensitivity_lower}, \code{sensitivity_upper}}{Range of
    sample-based estimates under admissible completions of the open
    reviewed outcomes. These limits describe sensitivity within the sample.}
  \item{\code{tolerance}, \code{meets_tolerance}}{Optional planning
    half-width and whether the conservative interval is at most twice
    that width.}
  \item{\code{support_lower}, \code{support_upper}}{Deterministic limits
    based on the verified values and ranges for the rest of the cohort.
    Available for linear targets.}
  \item{\code{reviewed_unknown}, \code{estimator}, \code{evidence_conflict}}{
    Number of missing sampled outcomes relevant to the target, estimation
    method and indicator of inconsistent interval evidence. If a
    conflict is flagged, check the review data, outcome ranges and design.}
  \item{\code{reference}, \code{material_change}, \code{assessment}}{The
    comparison value, the margin around it and the assessment from the
    conservative interval, when a margin is supplied. \code{change_lower}
    and \code{change_upper} give the interval relative to the reference.}
}}
\details{
With a margin, \code{material_increase} and \code{material_decrease} mean
that the interval lies wholly beyond the corresponding edge of the
margin. \code{within_margin} means the whole interval lies inside the
margin, including its boundaries. \code{undetermined} means that the
interval spans a decision boundary.

Results created in version 0.8.0 or later store this same table in
\code{$estimates}. Use \code{audit_results()} with older saved audits to
obtain the reported results, including any applicable hybrid bounds.
}
\seealso{\code{\link{audit_estimate}}, \code{\link{audit_diagnose}},
  \code{\link{audit_glm_estimate}}}
\examples{
# Run a short example that produces and prints audit result tables:
source(system.file("examples/models.R", package = "linkageaudit"), local = TRUE)
}
