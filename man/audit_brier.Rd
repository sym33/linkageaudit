\name{audit_brier}
\alias{audit_brier}
\title{Audit the Brier score of fixed binary predictions}
\usage{
audit_brier(name, proxy, prediction, tolerance, compare = NULL,
            outcome = name)
}
\arguments{
  \item{name}{Unique result name.}
  \item{proxy}{Column with the provisional binary outcome coded as zero or one.}
  \item{prediction}{Column of fixed predicted probabilities for the whole source cohort.}
  \item{tolerance}{Positive precision target in Brier score units for sample allocation.}
  \item{compare}{Optional column of fixed probabilities from a second model.}
  \item{outcome}{Name of the review outcome. Share a name with another target,
    for example a binary target from \code{audit_glm()}, to record that outcome once in the review sheet.}
}
\description{Estimates finite-cohort prediction error when the outcome available
before verification comes from a potentially erroneous record linkage.}
\details{With one prediction column the target is the mean squared error of the
probability predictions against the verified zero-or-one outcome. With two
columns the target is the first mean squared error minus the second. A negative
difference favours the first model on the Brier scale. The paired calculation
uses the same reference outcomes and sample for both prediction vectors.

Provide both prediction vectors before drawing the audit sample. Predictions
may come from any algorithm. Their interpretation as validation performance
requires a training and evaluation design that supports that interpretation.
Since the loss is affine in the binary outcome, the audit estimates the same
quantity as a full comparison on this source cohort. Use \code{audit_estimate()}
to obtain the point estimate, approximate interval, and conservative interval.
}
\value{An analysis target for \code{audit_cohort()}.}
\seealso{\code{\link{audit_glm}}, \code{\link{audit_estimate}}}
\examples{
audit_brier("paired", "registered", "p_gbm", 0.02, compare = "p_glm")
}
