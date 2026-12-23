# Helpers for the synthetic examples. Real reviewers supply verified outcomes
# independently of the original linkage.

employment_demo <- function() {
  read <- function(name) utils::read.csv(system.file("extdata", name, package = "linkageaudit"),
                                        na.strings = "")
  list(source = read("employment-cohort.csv"), reference = read("employment-reference.csv"))
}

model_demo <- function() {
  set.seed(519)
  n <- 240L
  group <- rep(c("A", "B"), each = n / 2L)
  age <- rnorm(n)
  exposure <- exp(runif(n, -.4, .4))
  p_age <- stats::plogis(-.2 + (group == "B") + .45 * age)
  p_group <- stats::plogis(-.2 + (group == "B"))
  outcome <- stats::rbinom(n, 1L, p_age)
  events <- pmin(stats::rnbinom(n, size = 2, mu = exposure * exp(.2 + .4 * (group == "B"))), 8L)
  missing <- stats::runif(n) < ifelse(group == "B", .4, .1)
  id <- sprintf("source%03d", seq_len(n))
  verified_id <- paste0("register_", id)
  source <- data.frame(id, group, age, exposure,
                       proposed_id = ifelse(missing, NA_character_, verified_id),
                       status = ifelse(missing, "needs_search", "linked"),
                       minutes = ifelse(missing, 5, 2), linked_y = ifelse(missing, 0, outcome),
                       linked_events = ifelse(missing, 0, events), p_age, p_group)
  reference <- data.frame(id, verified_id, value_employment = outcome, value_events = events)
  list(source = source, reference = reference)
}

predictor_review_demo <- function() {
  set.seed(243)
  n <- 1200L
  rows <- seq_len(n)
  group <- rep(c("A", "B"), each = n / 2L)
  qualification <- stats::rbinom(n, 1L, ifelse(group == "A", .3, .65))
  employment <- stats::rbinom(n, 1L, stats::plogis(-1.7 + .45 * (group == "B") + 2 * qualification))
  donor <- sample.int(n)
  wrong_qualification <- stats::runif(n) < ifelse(group == "A", .35, .45)
  missing_employment <- stats::runif(n) < ifelse(group == "A", .08, .15)
  id <- sprintf("case%04d", rows)
  verified_id <- paste0("register_", id)
  source <- data.frame(id, group, proposed_id = replace(verified_id, missing_employment, NA_character_),
                       status = ifelse(missing_employment, "needs_search", "linked"),
                       qualification = ifelse(wrong_qualification, qualification[donor], qualification),
                       linked_employment = replace(employment, missing_employment, 0L))
  reference <- data.frame(id, verified_id, value_employment = employment,
                          value_qualification = qualification)
  list(source = source, reference = reference)
}

demo_review <- function(sample, demo, open = character()) {
  form <- audit_sheet(sample)
  i <- match(form$id, demo$reference$id)
  form$verified_id <- demo$reference$verified_id[i]
  found <- !is.na(form$verified_id)
  accepted <- !is.na(form$proposed_id)
  matched <- accepted & found & form$verified_id == form$proposed_id
  form$decision <- ifelse(accepted, ifelse(matched, "correct_link", "wrong_link"),
                           ifelse(found, "missed_link", "no_link"))
  fields <- grep("^value_", names(form), value = TRUE)
  form[fields] <- demo$reference[i, fields, drop = FALSE]
  form$minutes <- demo$source$minutes[match(form$id, demo$source$id)]
  missing <- form$id %in% open
  form$decision[missing] <- "unresolved"
  form[missing, c("verified_id", fields)] <- NA
  form
}
