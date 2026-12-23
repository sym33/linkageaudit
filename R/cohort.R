audit_target <- function(name, proxy, bounds, tolerance, contrast = NULL, binary = FALSE,
                         outcome = name) {
  stopifnot(is.character(name), length(name) == 1L, !is.na(name),
            grepl("^[A-Za-z][A-Za-z0-9_]*$", name),
            is.character(proxy), length(proxy) == 1L, !is.na(proxy),
            is.numeric(bounds), length(bounds) == 2L, all(is.finite(bounds)),
            bounds[1L] < bounds[2L],
            is.numeric(tolerance), length(tolerance) == 1L,
            is.finite(tolerance), tolerance > 0,
            is.logical(binary), length(binary) == 1L, !is.na(binary),
            !binary || all(bounds == c(0, 1)),
            is.character(outcome), length(outcome) == 1L, !is.na(outcome),
            grepl("^[A-Za-z][A-Za-z0-9_]*$", outcome))
  if (!is.null(contrast)) {
    stopifnot(is.numeric(contrast), length(contrast) > 0L,
              !is.null(names(contrast)), all(nzchar(names(contrast))),
              !anyDuplicated(names(contrast)), all(is.finite(contrast)),
              any(contrast != 0))
  }
  target <- structure(list(name = name, proxy = proxy, bounds = bounds, tolerance = tolerance,
                           contrast = contrast, binary = binary), class = "linkage_audit_target")
  if (!identical(outcome, name)) target$outcome <- outcome
  target
}

audit_cohort <- function(data, targets) {
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data))) {
    stop("Supply a nonempty data frame with unique column names.")
  }
  missing <- setdiff(c("id", "group", "proposed_id", "status"), names(data))
  if (length(missing)) stop("Missing cohort columns: ", paste(missing, collapse = ", "), ".")
  if (inherits(targets, c("linkage_audit_target", "linkage_audit_model"))) targets <- list(targets)
  stopifnot(is.list(targets), length(targets) > 0L,
            all(vapply(targets, inherits, logical(1), c("linkage_audit_target", "linkage_audit_model"))))
  visible_names <- vapply(targets, function(x) x$name, character(1))
  stopifnot(!anyDuplicated(visible_names))
  for (field in c("id", "group", "proposed_id", "status")) {
    data[[field]] <- as.character(data[[field]])
  }
  if (!"minutes" %in% names(data) || all(is.na(data$minutes))) {
    data$minutes <- rep(NA_real_, nrow(data))
  }
  stopifnot(!anyNA(data$id), all(nzchar(data$id)), !anyDuplicated(data$id),
            !anyNA(data$group), all(nzchar(data$group)),
            !anyNA(data$status), all(nzchar(data$status)))
  if (!is.numeric(data$minutes) ||
      any(!is.na(data$minutes) & (!is.finite(data$minutes) | data$minutes <= 0))) {
    stop("Planned minutes must be positive numbers or missing.")
  }
  data$proposed_id[!is.na(data$proposed_id) & !nzchar(data$proposed_id)] <- NA_character_
  data$accepted <- !is.na(data$proposed_id)
  data$stratum <- as.integer(interaction(match(data$group, unique(data$group)),
                                         match(data$status, unique(data$status)),
                                         data$accepted, drop = TRUE, lex.order = TRUE))
  rows <- split(seq_len(nrow(data)), data$stratum)
  constant_cost <- vapply(rows, function(i) length(unique(data$minutes[i])) == 1L, logical(1))
  if (any(!constant_cost)) {
    stop("Planned minutes must be constant within each group/status/acceptance stratum. Add cost bands to status.")
  }
  is_model <- vapply(targets, inherits, logical(1), "linkage_audit_model")
  models <- stats::setNames(lapply(targets[is_model], compile_audit_glm, data = data), visible_names[is_model])
  compiled <- lapply(targets, function(target) {
    if (inherits(target, "linkage_audit_model")) return(models[[target$name]]$components)
    if (!is.null(target$brier)) target <- compile_brier(target, data)
    list(target)
  })
  targets <- do.call(c, compiled)
  target_names <- vapply(targets, function(x) x$name, character(1))
  if (anyDuplicated(target_names)) stop("Target names conflict with generated model components.")
  outcomes <- vapply(targets, outcome_key, character(1))
  for (group in split(targets, outcomes)) {
    specs <- lapply(group, function(target) as.numeric(target$bounds))
    if (!all(vapply(specs, identical, logical(1), specs[[1L]]))) {
      stop("Targets sharing a review outcome must have the same bounds.")
    }
  }
  weights <- function(target) {
    if (!is.null(target$case_weights)) return(target$case_weights)
    if (is.null(target$contrast)) return(rep(1 / nrow(data), nrow(data)))
    if (!all(names(target$contrast) %in% data$group)) stop("A target refers to an absent group.")
    sizes <- table(data$group)
    coefficients <- target$contrast[data$group]
    coefficients[is.na(coefficients)] <- 0
    as.numeric(coefficients / sizes[data$group])
  }
  proxy <- function(target) {
    x <- data[[target$proxy]]
    if (!is.numeric(x) || !is.null(dim(x)) || length(x) != nrow(data) || !all(is.finite(x)) ||
        any(x < target$bounds[1L] | x > target$bounds[2L])) {
      stop("Each proxy must be numeric, complete and within its target bounds: ", target$proxy)
    }
    as.numeric(x)
  }
  columns <- c("id", "group", "proposed_id", "status", "minutes", "accepted", "stratum")
  weights <- do.call(cbind, lapply(targets, weights))
  constant_by_stratum <- vapply(seq_along(targets), function(j) {
    all(vapply(rows, function(i) length(unique(weights[i, j])) == 1L, logical(1)))
  }, logical(1))
  structure(list(data = data[columns], rows = rows, targets = targets, visible_names = visible_names,
                 names = target_names, weights = weights, outcomes = outcomes, models = models,
                 constants = vapply(targets, function(t) if (is.null(t$constant)) 0 else t$constant, numeric(1)),
                 binary_exact = constant_by_stratum,
                 proxy = do.call(cbind, lapply(targets, proxy))),
            class = "linkage_audit_cohort")
}

outcome_key <- function(target) {
  if (is.null(target$outcome)) target$name else target$outcome
}
