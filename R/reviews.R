sample_rows <- function(rows, count) {
  unlist(Map(function(i, n) i[sample.int(length(i), n)], rows, count), use.names = FALSE)
}

audit_pilot <- function(cohort, per_stratum = 3L, budget = NULL, unit = c("cases", "minutes")) {
  unit <- match.arg(unit)
  stopifnot(inherits(cohort, "linkage_audit_cohort"), is.numeric(per_stratum),
            length(per_stratum) == 1L, is.finite(per_stratum),
            per_stratum >= 0, per_stratum == floor(per_stratum))
  size <- lengths(cohort$rows)
  max_pilot <- pmax(size - 2L, 0L)
  if (!is.null(budget)) {
    stopifnot(is.numeric(budget), length(budget) == 1L, is.finite(budget),
              budget > 0, unit == "minutes" || budget == floor(budget))
    first <- vapply(cohort$rows, `[`, integer(1), 1L)
    cost <- if (unit == "minutes") cohort$data$minutes[first] else rep(1, length(size))
    if (anyNA(cost)) stop("Supply planned minutes for each stratum or use a case budget.")
    reserve <- sum(pmin(size, 2L) * cost)
    if (budget + 1e-9 < reserve) {
      stop("The budget cannot cover even the minimum second-wave allocation (",
           format(reserve), " ", unit, ").")
    }
    low <- 0
    high <- min(per_stratum, max(max_pilot))
    while (low < high) {
      cap <- ceiling((low + high) / 2)
      if (sum(pmin(cap, max_pilot) * cost) + reserve <= budget + 1e-9) {
        low <- cap
      } else {
        high <- cap - 1
      }
    }
    per_stratum <- low
  }
  count <- pmin(per_stratum, max_pilot)
  structure(list(cohort = cohort, index = as.integer(sample_rows(cohort$rows, count)),
                 phase = "pilot"), class = "linkage_audit_sample")
}

audit_sheet <- function(sample, file = NULL) {
  if (inherits(sample, "linkage_audit_followup")) {
    sheet <- followup_sheet(sample)
    if (!is.null(file)) utils::write.csv(sheet, file, row.names = FALSE, na = "")
    return(sheet)
  }
  stopifnot(inherits(sample, "linkage_audit_sample"))
  cohort <- sample$cohort
  rows <- cohort$data[sample$index, , drop = FALSE]
  n <- nrow(rows)
  sheet <- if (is.null(cohort$linkage)) {
    data.frame(id = rows$id, proposed_id = rows$proposed_id, decision = rep(NA_character_, n))
  } else {
    data.frame(id = rows$id, reference_status = rep(NA_character_, n))
  }
  sheet$verified_id <- rep(NA_character_, n)
  sheet$minutes <- rep(NA_real_, n)
  for (name in review_outcomes(cohort)) {
    sheet[[paste0("value_", name)]] <- rep(NA_real_, n)
  }
  if (!is.null(file)) utils::write.csv(sheet, file, row.names = FALSE, na = "")
  sheet
}

audit_read <- function(sample, reviews) {
  stopifnot(inherits(sample, "linkage_audit_sample"))
  if (is.character(reviews) && length(reviews) == 1L) {
    reviews <- utils::read.csv(reviews, colClasses = "character", check.names = FALSE,
                               na.strings = "", strip.white = TRUE)
  }
  sheet <- audit_sheet(sample)
  required <- setdiff(names(sheet), c("proposed_id", "minutes"))
  if (!is.data.frame(reviews) || anyDuplicated(names(reviews))) {
    stop("Supply a review data frame or CSV with unique column names.")
  }
  absent <- setdiff(required, names(reviews))
  if (length(absent)) stop("Missing review columns: ", paste(absent, collapse = ", "), ".")
  if (anyDuplicated(reviews$id) || anyNA(reviews$id) ||
      !setequal(sheet$id, as.character(reviews$id))) {
    stop("Provide exactly one review per sampled ID. Mark open cases as unresolved.")
  }
  input_rows <- match(sheet$id, as.character(reviews$id))
  reviews <- reviews[input_rows, c(required, intersect("minutes", names(reviews))), drop = FALSE]
  verified <- as.character(reviews$verified_id)
  verified[!is.na(verified) & !nzchar(verified)] <- NA_character_
  cohort <- sample$cohort
  if (is.null(cohort$linkage)) {
    decision <- check_review_decisions(sheet$proposed_id, verified, reviews$decision, input_rows)
    derived <- list()
  } else {
    known <- read_linkage_reference(reviews$reference_status, verified)
    decision <- reference_decision(cohort$data$proposed_id[sample$index], verified, known)
    derived <- linkage_review_values(cohort, sample$index, verified, known)
  }

  minutes <- review_minutes(reviews)
  values <- lapply(cohort$targets, function(target) {
    outcome <- outcome_key(target)
    if (outcome %in% names(derived)) return(derived[[outcome]])
    field <- paste0("value_", outcome)
    value <- numeric_field(reviews[[field]], field)
    if (any(value < target$bounds[1L] | value > target$bounds[2L], na.rm = TRUE) ||
        ((target$binary || isTRUE(target$count)) && any(value != floor(value), na.rm = TRUE)) ||
        (is.null(cohort$linkage) && any(!is.na(value) & decision == "unresolved"))) {
      stop("Review value outside bounds or supplied for an unresolved case: ", field, ".")
    }
    value
  })
  structure(list(sample = sample, decision = decision, verified_id = verified,
                 minutes = minutes, values = do.call(cbind, values)),
            class = "linkage_audit_reviews")
}

check_review_decisions <- function(proposed, verified, decision, input_rows) {
  decision <- as.character(decision)
  accepted <- !is.na(proposed)
  found <- !is.na(verified)
  same <- accepted & found & proposed == verified
  valid <- (decision == "correct_link" & same) |
    (decision == "wrong_link" & accepted & !same) |
    (decision == "missed_link" & !accepted & found) |
    (decision == "no_link" & !accepted & !found) |
    (decision == "unresolved" & !found)
  invalid <- which(is.na(valid) | !valid)
  if (length(invalid)) {
    rows <- paste(utils::head(sort(input_rows[invalid]), 5L), collapse = ", ")
    more <- if (length(invalid) > 5L) ", ..." else ""
    hint <- if (any(decision[invalid] == "no_link" & accepted[invalid], na.rm = TRUE)) {
      " Use wrong_link to reject an accepted proposal and leave verified_id blank if no replacement was found."
    }
    stop("A review decision conflicts with its proposed or verified ID in data row(s) ",
         rows, more, " (excluding the header).", hint, call. = FALSE)
  }
  decision
}

numeric_field <- function(x, name) {
  raw <- as.character(x)
  raw[!is.na(raw) & !nzchar(raw)] <- NA_character_
  value <- suppressWarnings(as.numeric(raw))
  if (any(!is.na(raw) & !is.finite(value))) stop("Invalid numeric values in ", name, ".")
  value
}

review_minutes <- function(reviews) {
  if (!"minutes" %in% names(reviews)) return(rep(NA_real_, nrow(reviews)))
  minutes <- numeric_field(reviews$minutes, "review minutes")
  if (any(minutes <= 0, na.rm = TRUE)) stop("Review minutes must be positive.")
  minutes
}
