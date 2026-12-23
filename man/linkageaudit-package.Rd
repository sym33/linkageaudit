\name{linkageaudit-package}
\alias{linkageaudit}
\alias{linkageaudit-package}
\docType{package}
\title{Statistical audits for linked data}
\description{
Assess whether linked data support a planned statistical analysis when
reference outcomes can be independently verified for a sample. Estimate
the impact of false and missed links for the source population. Use the
same verified cases for several questions and account for sampling and
unresolved cases when reporting the results.
}
\section{Applications}{
\describe{
  \item{Choosing a linkage rule}{Compare false and missed links across
    acceptance rules or thresholds, overall and in relevant groups.}
  \item{Checking a statistical conclusion}{Assess how errors affect an
    estimated rate, group difference or regression contrast. For example,
    check whether linked education and employment records support the
    intended comparison of employment rates. A regression audit can check
    both the outcome and linked numeric predictors.}
  \item{Evaluating fixed predictions}{Score two sets of predictions
    against the same verified binary outcomes when the linked outcome
    used for evaluation is provisional.}
  \item{Comparing data releases}{Assess how variants, such as several
    levels of age detail in a synthetic release, preserve a chosen
    statistic and affect attribution of a confidential attribute under
    a specified disclosure scenario.}
}
These applications concern a defined source population of people,
establishments or other units. Specify the intended analysis before
drawing the sample and use independent evidence to verify sampled cases.
}
\details{
Start with \code{vignette("first-audit", package = "linkageaudit")}.
It follows two rounds of case review and shows which statements about
an employment-rate difference the resulting interval supports.
\code{browseVignettes("linkageaudit")} lists the installed guides.

\describe{
  \item{Prepare the cohort and targets}{Use \code{\link{audit_cohort}}
    with \code{\link{audit_target}} for means or group contrasts,
    \code{\link{audit_glm}} for adjusted contrasts, or
    \code{\link{audit_brier}} for fixed predictions.}
  \item{Sample and review}{Draw a pilot with \code{\link{audit_pilot}}.
    Use \code{\link{audit_sheet}} and \code{\link{audit_read}} to
    exchange CSVs. Draw the main sample with \code{\link{audit_plan}}
    and \code{\link{audit_draw}}.}
  \item{Estimate and report}{Pass the completed main-wave review to
    \code{\link{audit_estimate}}. Read or export the target table using
    \code{\link{audit_results}}.}
  \item{Compare variants}{Use \code{\link{audit_linkage}} for a shared
    audit of several linkage rules. Use \code{\link{audit_compare}} to report
    their error rates and analysis results and \code{\link{audit_release}}
    to assess fixed releases.}
  \item{Obtain more evidence}{Use \code{\link{audit_diagnose}} to inspect
    uncertainty. Use \code{\link{audit_followup}} and \code{\link{audit_refine}}
    for cases already reviewed, or \code{\link{audit_continue}} for
    a new probability sample.}
  \item{Use a linkage error model}{With complete one-to-one links and an
    external estimate of linkage precision, use
    \code{\link{linkage_weighted_glm}} to assess how incorrect links affect
    Gaussian or binomial regression coefficients.}
}

The guide \emph{Diagnose and resolve open outcomes} covers incomplete
reviews. \emph{Compare fixed predictions with a Brier audit} and
\emph{Audit adjusted regression contrasts} cover model-based uses.
\emph{Use an additional review budget} explains continuation and budget options.
\emph{Audit release granularity for attribute disclosure and utility} uses
the same verified outcomes to compare three synthetic releases against a
specified disclosure rule and analysis margin.
\emph{Compare linkage rules with one audit} connects the two comparisons.

Run the first audit with
\code{source(system.file("examples/first-audit.R", package = "linkageaudit"))}.
The installed scripts \code{examples/employment.R} and
\code{examples/models.R} cover open outcomes and model-based audits.
}
\seealso{\code{\link{audit_cohort}}, \code{\link{audit_plan}},
  \code{\link{audit_read}}, \code{\link{audit_results}}}
