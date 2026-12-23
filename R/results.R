audit_results <- function(result) {
  stopifnot(inherits(result, "linkage_audit_result"))
  if (!is.null(result[["components"]])) return(result$estimates)
  build_audit_results(result)
}

component_estimates <- function(result) {
  if (is.null(result[["components"]])) result$estimates else result$components
}

build_audit_results <- function(result) {
  cohort <- result$cohort
  estimates <- reporting_bounds(result)
  j <- which(!estimates$target %in% model_components(cohort))
  scalar <- estimates[j, , drop = FALSE]
  if (nrow(scalar)) {
    targets <- result$evidence$targets[j]
    if (!length(targets)) targets <- vector("list", nrow(scalar))
    brier <- vapply(targets, function(target) !is.null(target$brier), logical(1))
    paired <- vapply(targets, function(target) !is.null(target$brier$compare), logical(1))
    contrast <- vapply(targets, function(target) !is.null(target$contrast), logical(1))
    scalar$type <- ifelse(brier, "prediction", ifelse(contrast, "group_contrast", "mean"))
    scalar$scale <- ifelse(paired, "brier_difference", ifelse(brier, "brier", "outcome"))
    scalar$estimator <- rep(result$estimator, nrow(scalar))
    scalar$level <- rep(result$level, nrow(scalar))
    scalar$prediction <- vapply(targets, function(target) {
      if (is.null(target$brier$prediction)) NA_character_ else target$brier$prediction
    }, character(1))
    scalar$compare <- vapply(targets, function(target) {
      if (is.null(target$brier$compare)) NA_character_ else target$brier$compare
    }, character(1))
  }
  models <- if (length(cohort$models)) glm_report(result, estimates)
  if (!is.null(models)) {
    models$type <- "glm"
    models$tolerance <- vapply(cohort$models, function(model) {
      if (is.null(model$tolerance)) NA_real_ else model$tolerance
    }, numeric(1))
    models$meets_tolerance <- models$bounded_upper - models$bounded_lower <= 2 * models$tolerance
  }
  tables <- Filter(function(x) !is.null(x) && nrow(x) > 0L, list(scalar, models))
  columns <- c("target", "type", "scale", "family", "verified_predictors", "prediction", "compare", "level", "naive", "estimate",
               "bounded_lower", "bounded_upper", "approx_lower", "approx_upper",
               "sensitivity_lower", "sensitivity_upper",
               "reviewed_unknown", "estimator", "evidence_conflict", "tolerance", "meets_tolerance",
               "support_lower", "support_upper",
               "material_change", "reference", "change_lower", "change_upper", "assessment")
  columns <- columns[columns %in% unique(unlist(lapply(tables, names)))]
  combined <- do.call(rbind, lapply(tables, function(table) {
    for (column in setdiff(columns, names(table))) table[[column]] <- NA
    table[columns]
  }))
  if ("material_change" %in% names(combined)) {
    if (!"reference" %in% names(combined)) combined$reference <- NA_real_
    set <- !is.na(combined$material_change) & is.na(combined$reference)
    combined$reference[set] <- combined$naive[set]
    columns <- append(setdiff(columns, "reference"), "reference", match("material_change", columns))
    combined <- combined[columns]
  }
  if (!is.null(cohort)) combined <- combined[match(report_names(cohort), combined$target), , drop = FALSE]
  rownames(combined) <- NULL
  combined
}

model_results <- function(result) {
  results <- audit_results(result)
  results[results$type == "glm", , drop = FALSE]
}
