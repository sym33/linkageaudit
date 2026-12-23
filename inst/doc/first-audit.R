## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
knitr::read_chunk(system.file("examples/first-audit.R", package = "linkageaudit"))

## ----synthetic-registers, include=FALSE---------------------------------------
library(linkageaudit)
source(system.file("examples/review-fixture.R", package = "linkageaudit"),
       local = TRUE)

set.seed(220)
group <- rep(c("A", "B"), each = 300)
id <- sprintf("trainee%03d", seq_along(group))
registered <- rbinom(length(id), 1, ifelse(group == "A", .25, .78))
accepted <- registered == 1 & runif(length(id)) < ifelse(group == "A", .9, .6)
verified_id <- ifelse(registered == 1, paste0("job-", id), NA_character_)
demo <- list(
  source = data.frame(id, group,
                      proposed_id = ifelse(accepted, verified_id, NA_character_),
                      status = ifelse(accepted, "linked", "needs_search"),
                      employed = as.integer(accepted)),
  reference = data.frame(id, verified_id, value_employment = registered)
)

## ----rows, echo=FALSE---------------------------------------------------------
knitr::kable(head(demo$source, 3))

## ----cohort-------------------------------------------------------------------
target <- audit_target("employment", "employed", c(0, 1), tolerance = .10,
                       contrast = c(B = 1, A = -1), binary = TRUE)
cohort <- audit_cohort(demo$source, target)

## ----pilot--------------------------------------------------------------------
audit_dir <- tempfile("training-audit-")
dir.create(audit_dir)
total_cases <- 150L
set.seed(603)
pilot <- audit_pilot(cohort, per_stratum = 4, budget = total_cases)
saveRDS(pilot, file.path(audit_dir, "pilot.rds"))
invisible(audit_sheet(pilot, file.path(audit_dir, "pilot-blank.csv")))

## ----review-------------------------------------------------------------------
# For this demonstration only, fill the review form from the synthetic reference.
review_csv <- function(sample, stage) {
  returned <- file.path(audit_dir, paste0(stage, "-reviewed.csv"))
  write.csv(demo_review(sample, demo), returned, row.names = FALSE, na = "")
  returned
}
pilot_review <- audit_read(readRDS(file.path(audit_dir, "pilot.rds")),
                           review_csv(pilot, "pilot"))

## ----main---------------------------------------------------------------------
plan <- audit_plan(pilot_review, budget = total_cases)
main_sample <- audit_draw(plan)
saveRDS(main_sample, file.path(audit_dir, "main.rds"))
invisible(audit_sheet(main_sample, file.path(audit_dir, "main-blank.csv")))
main_review <- audit_read(readRDS(file.path(audit_dir, "main.rds")),
                          review_csv(main_sample, "main"))

## ----results------------------------------------------------------------------
decide <- function(margin) {
  report <- audit_estimate(main_review, reference = c(employment = 0),
                           material_change = c(employment = margin))
  audit_results(report)
}
results <- rbind(decide(.10), decide(.40))
print(results[c("naive", "estimate", "bounded_lower", "bounded_upper",
                "material_change", "assessment")],
      digits = 3, row.names = FALSE)
write.csv(results, file.path(audit_dir, "results.csv"), row.names = FALSE)

## ----own-pilot, eval=FALSE----------------------------------------------------
# library(linkageaudit)
# source_data <- read.csv("source-register.csv", na.strings = "",
#                         colClasses = c(id = "character", proposed_id = "character"))
# target <- audit_target("employment", "employed", c(0, 1), tolerance = .10,
#                        contrast = c(B = 1, A = -1), binary = TRUE)
# cohort <- audit_cohort(source_data, target)
# 
# audit_dir <- "training-audit"
# if (!dir.create(audit_dir, showWarnings = FALSE)) {
#   stop("Choose a new audit directory.")
# }
# set.seed(603)
# pilot <- audit_pilot(cohort, per_stratum = 4, budget = 150)
# saveRDS(pilot, file.path(audit_dir, "pilot.rds"))
# invisible(audit_sheet(pilot, file.path(audit_dir, "pilot-blank.csv")))

## ----own-main, eval=FALSE-----------------------------------------------------
# library(linkageaudit)
# audit_dir <- "training-audit"
# pilot <- readRDS(file.path(audit_dir, "pilot.rds"))
# pilot_review <- audit_read(pilot, file.path(audit_dir, "pilot-reviewed.csv"))
# 
# main_rds <- file.path(audit_dir, "main.rds")
# if (file.exists(main_rds)) stop("The main sample is already saved. Resume at the next step.")
# set.seed(604)
# plan <- audit_plan(pilot_review, budget = 150)
# main_sample <- audit_draw(plan)
# saveRDS(main_sample, main_rds)
# invisible(audit_sheet(main_sample, file.path(audit_dir, "main-blank.csv")))

## ----own-results, eval=FALSE--------------------------------------------------
# library(linkageaudit)
# audit_dir <- "training-audit"
# main_sample <- readRDS(file.path(audit_dir, "main.rds"))
# main_review <- audit_read(main_sample, file.path(audit_dir, "main-reviewed.csv"))
# report <- audit_estimate(main_review, reference = c(employment = 0),
#                          material_change = c(employment = .10))
# utils::write.csv(audit_results(report), file.path(audit_dir, "results.csv"),
#                  row.names = FALSE, na = "")
# saveRDS(report, file.path(audit_dir, "audit.rds"))

