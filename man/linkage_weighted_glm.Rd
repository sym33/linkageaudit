\name{linkage_weighted_glm}
\alias{linkage_weighted_glm}
\title{Fit a regression corrected for incorrect links}
\description{
Estimate Gaussian or binomial regression coefficients under an
exchangeable linkage-error model with supplied precision. The response
comes from the linked file and the predictors belong to the source file.
}
\usage{
linkage_weighted_glm(formula, data, precision, source_id, linked_id,
                     block = NULL, family = c("gaussian", "binomial"),
                     ridge = 0)
}
\arguments{
  \item{formula}{A regression formula with a single linked response
    column on the left. Specify source predictors on the right.}
  \item{data}{Data frame with one row per source unit and one linked
    response for every row. The response must be finite and must be coded
    as 0/1 for binomial regression. Model variables must be complete.}
  \item{precision}{One unnamed probability or a numeric vector named by
    block. Each value is the probability of a correct assignment and
    must be greater than 0.5 and at most 1. Singleton blocks require 1.}
  \item{source_id, linked_id}{Names of two columns with complete and unique
    IDs on each side of the linkage.}
  \item{block}{Optional name of a column specifying disjoint sets of
    eligible records. Every assignment, including an incorrect one, must
    stay within its block.}
  \item{family}{\code{"gaussian"} for linear regression or
    \code{"binomial"} for logistic regression.}
  \item{ridge}{A nonnegative penalty. Zero gives the published point
    estimating equation. A positive value adds the same penalty as
    \code{\link{audit_glm}}, including on the intercept when present.}
}
\details{
The source and outcome files must contain the same units within each
block. Uniqueness checks establish whether the supplied links are
one-to-one. The data provider must establish that both files cover the
same units and that assignments stay within their blocks.

In a block of size \eqn{m}, the model sets the diagonal of the expected
permutation matrix \eqn{Q} to the supplied precision \eqn{q} and each
off-diagonal entry to \eqn{(1 - q)/(m - 1)}. Conditional on the source
design and the true outcomes, this must be the expected assignment
matrix. In particular, incorrect destinations must be equally likely
within a block. The correction in Chipperfield (2019, Section 4,
Equation 13) uses \eqn{Q^{-1}y^*} in the score in place of the linked
response \eqn{y^*}. The blockwise implementation preserves block means
and divides deviations from those means by \eqn{q - (1 - q)/(m - 1)}.

Adjusted binary responses can lie outside \eqn{[0, 1]}. The binomial
solver uses the adjusted score directly. The function reports an error
when it cannot find a numerically stable finite solution. A positive
penalty changes the target to a penalized regression coefficient.
With model matrix \eqn{X} and coefficient vector \eqn{b}, a positive
\code{ridge} adds \eqn{\mathrm{ridge}\,\|Xb\|^2/(2n)} to the average loss.

The estimates condition on the supplied precision and the included
units. Standard errors require additional information about the joint
linkage process. For a precision sensitivity analysis, refit at several
plausible input values. Use a probability-sample \code{\link{audit_glm}}
when the question concerns how incorrect and missed links affect a
specified source-population analysis and independent review is feasible.
}
\value{
A list with named \code{coefficients}, the \code{adjusted_response} in
input row order, the \code{family} and \code{ridge}, and a
\code{diagnostics} data frame giving the block size, assumed precision and
amplification of within-block deviations.
}
\references{
Chipperfield, J. (2019). A weighting approach to making inference with
probabilistically linked data. \emph{Statistica Neerlandica}, 73, 333--350.
\doi{10.1111/stan.12172}.
}
\seealso{\code{\link{audit_glm}}}
\examples{
linked <- data.frame(source = letters[1:6], target = 11:16,
                     age = 21:26, linked_score = c(3, 5, 6, 5, 9, 10))
fit <- linkage_weighted_glm(linked_score ~ age, linked, precision = .85,
                           source_id = "source", linked_id = "target")
coef(fit)
fit$diagnostics
}
