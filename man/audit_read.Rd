\name{audit_read}
\alias{audit_sheet}
\alias{audit_read}
\title{Exchange review sheets}
\usage{
audit_sheet(sample, file = NULL)

audit_read(sample, reviews)
}
\arguments{
  \item{sample}{Sample from \code{audit_pilot()} or \code{audit_draw()}, or a follow-up
  plan from \code{audit_followup()} for \code{audit_sheet()}.}
  \item{file}{Optional file path for CSV export.}
  \item{reviews}{A filled review sheet data frame or the path to its CSV file.}
}
\value{A blank data frame or a validated review object, respectively.}
\description{Exports a sheet with the sampled source IDs and imports an
independently completed review for the same sample.}
\details{
Generate the sheet with \code{audit_sheet()} and keep the same sample for
import. \code{saveRDS()} can preserve it between sessions. Each sampled ID
must appear once. Row order may change. Retain the \code{decision},
\code{verified_id} and \code{value_} columns even when some fields stay
blank. The \code{minutes} column is optional. Enter positive elapsed minutes
when measured.
Shared analysis outcomes appear once in the form.

A shared audit from \code{audit_linkage()} replaces \code{decision} with
\code{reference_status} and omits the proposals. Record \code{matched} with
a verified ID, \code{no_match} for confirmed absence, or \code{unresolved}
when the reference identity is still open. An independently verified analysis
outcome may be entered even when the identity remains unresolved.

Match source and reference IDs within the review environment and preserve
them as text in CSV files. For a single-rule audit, record the decision
using these codes.
\describe{
  \item{\code{correct_link}}{The accepted proposal is correct. Enter the
    proposed ID as \code{verified_id}.}
  \item{\code{wrong_link}}{The accepted proposal was rejected. Enter the
    verified replacement ID if found. Leave \code{verified_id} blank
    when no replacement was found.}
  \item{\code{missed_link}}{There was no accepted proposal and a match
    was found. Enter the verified ID.}
  \item{\code{no_link}}{There was no accepted proposal and the reviewer
    confirmed absence from the target register. Leave \code{verified_id}
    blank.}
  \item{\code{unresolved}}{The link could not be adjudicated. Leave
    \code{verified_id} and all verified outcomes blank.}
}
For a register-presence target, enter zero after the reviewer confirms
absence. Use the \code{wrong_link} decision if this required rejecting
an accepted proposal. A resolved link can have missing outcomes. Leave
those outcome fields blank when their values remain unverified.
Decision errors identify the data rows in the submitted form, excluding
the header.
A search limited to the original candidate set cannot verify whether a
blocking step missed a link. The review protocol determines the reference.
}
\seealso{\code{\link{audit_pilot}}, \code{\link{audit_draw}}, \code{\link{audit_linkage}},
  \code{\link{audit_estimate}}, \code{\link{audit_refine}}}
\examples{
d <- data.frame(id = paste0("S0", 1:6), group = "all",
                proposed_id = NA_character_, status = "search",
                minutes = 4, linked = 0)
cohort <- audit_cohort(d, audit_target("listed", "linked", c(0, 1), 0.1,
                                     binary = TRUE))
pilot <- audit_pilot(cohort, per_stratum = 1)
form <- audit_sheet(pilot)
form$decision <- "no_link"
form$value_listed <- 0
form$minutes <- 4
audit_read(pilot, form)
}
