# Fictional employment registers and a synthetic release for the vignette.
release_demo <- function() {
  set.seed(503)
  cells <- expand.grid(decade = c(20L, 30L, 40L, 50L), area = c("A", "B"),
                       stringsAsFactors = FALSE)
  # Eligibility for training support varies by age and area.
  cells$probability <- c(.40, .96, .21, .67, .05, .59, .15, .73)
  cell <- rep(seq_len(nrow(cells)), each = 300L)
  source <- cells[cell, c("area", "decade")]
  rownames(source) <- NULL
  source$id <- sprintf("person%04d", seq_len(nrow(source)))
  source$group <- ifelse(source$decade < 40L, source$area, "older")

  attribute <- stats::rbinom(nrow(source), 1L, cells$probability[cell])
  verified_id <- paste0("training_", source$id)
  missing <- stats::runif(nrow(source)) < ifelse(source$area == "A", .05, .13)
  incorrect <- sample(which(!missing), 60L)
  candidate <- seq_len(nrow(source))
  candidate[incorrect] <- c(incorrect[-1L], incorrect[1L])
  candidate[missing] <- NA_integer_
  source$proposed_id <- verified_id[candidate]
  source$status <- ifelse(missing, "needs_search", "linked")
  source$minutes <- ifelse(missing, 5, 2)
  source$linked_support <- replace(attribute[candidate], missing, 0L)

  # Fit cell rates to the observed links. Generate new records from these
  # rates, using the source registry's known distribution across cells.
  linked <- source[!missing, ]
  rates <- stats::aggregate(linked_support ~ area + decade, linked, mean)
  synthetic <- rates[rep(seq_len(nrow(rates)), each = 2000L), c("area", "decade")]
  rownames(synthetic) <- NULL
  synthetic$support <- stats::rbinom(nrow(synthetic), 1L, rep(rates$linked_support, each = 2000L))
  reference <- data.frame(id = source$id, verified_id, value_training_support = attribute)
  list(source = source, reference = reference, synthetic = synthetic)
}

linkage_demo <- function() {
  demo <- release_demo()
  set.seed(504)
  people <- demo$source
  reference <- demo$reference
  target_ids <- reference$verified_id
  proposed <- !is.na(people$proposed_id)
  # Lower-quality identifiers are more common among younger people in area A.
  drop <- stats::runif(nrow(people)) < ifelse(people$group == "A", .35, .10)
  people$strict_id <- replace(people$proposed_id, drop, NA_character_)
  people$balanced_id <- people$proposed_id
  people$inclusive_id <- people$proposed_id
  # Marginal proposals disproportionately point to records of young workers.
  marginal_candidates <- which(!proposed)
  pool <- which(people$area == "A" & people$decade == 30L)
  people$inclusive_id[marginal_candidates] <- sample(target_ids[pool], length(marginal_candidates))
  people$strict_support <- replace(people$linked_support, drop, 0L)
  people$balanced_support <- people$linked_support
  people$inclusive_support <- reference$value_training_support[match(people$inclusive_id, target_ids)]
  demo$source <- people
  demo
}

release_comparison_demo <- function(demo, proxy = "linked_support", limit = .10) {
  age_band <- function(decade, width) 20L + width * ((decade - 20L) %/% width)
  widths <- c(decades = 10L, two_bands = 20L, pooled = 40L)
  labels <- c("Ten-year bands", "Two wider bands", "Pooled age")
  source <- demo$source
  source$baseline <- as.integer(source$area == "A")
  targets <- vector("list", length(widths))
  published <- numeric(length(widths))
  for (i in seq_along(widths)) {
    release <- demo$synthetic
    release$age <- age_band(release$decade, widths[i])
    rates <- with(release, tapply(support, list(area, age), mean))
    band <- age_band(source$decade, widths[i])
    rate <- rates[cbind(match(source$area, rownames(rates)), match(band, colnames(rates)))]
    guess <- paste0("guess_", names(widths)[i])
    source[[guess]] <- ifelse(is.na(rate) | rate == .5, source$baseline, as.integer(rate > .5))
    targets[[i]] <- audit_brier(paste0("gain_", names(widths)[i]), proxy, "baseline", limit,
                                compare = guess, outcome = "training_support")
    # For pooled age the single band starts at 20 and includes all ages.
    area_rate <- with(release[release$age < 40, ], tapply(support, area, mean))
    published[i] <- area_rate[["A"]] - area_rate[["B"]]
  }
  releases <- data.frame(release = labels, published,
                         disclosure_target = vapply(targets, function(x) x$name, character(1)),
                         utility_target = "training_support")
  list(data = source, targets = targets, releases = releases)
}

demo_linkage_review <- function(sample, demo) {
  form <- audit_sheet(sample)
  i <- match(form$id, demo$reference$id)
  form$verified_id <- demo$reference$verified_id[i]
  form$reference_status <- ifelse(is.na(form$verified_id), "no_match", "matched")
  form$value_training_support <- demo$reference$value_training_support[i]
  form
}
