audit_linkage <- function(data, proposals, targets = list(), outcomes = list(),
                          subgroups = NULL, tolerance = 0.05,
                          missing_outcomes = c("error", "complete_case")) {
  missing_outcomes <- match.arg(missing_outcomes)
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)) ||
      !all(c("id", "group", "status") %in% names(data))) {
    stop("Supply one row per source ID with group, status and proposal columns.")
  }
  if (!is.character(proposals) || length(proposals) < 2L || is.null(names(proposals)) ||
      anyNA(names(proposals)) || any(!nzchar(names(proposals))) || anyDuplicated(names(proposals)) ||
      !all(proposals %in% names(data))) {
    stop("Supply a named vector of proposal columns, one for each of at least two variants.")
  }
  if (!is.null(subgroups) && (!is.character(subgroups) || anyDuplicated(subgroups) ||
      anyNA(subgroups) || !all(subgroups %in% data$group))) {
    stop("Supply distinct subgroups from the group column.")
  }
  if (inherits(targets, c("linkage_audit_target", "linkage_audit_model"))) targets <- list(targets)
  variants <- names(proposals)
  ids <- lapply(unname(proposals), function(column) {
    x <- data[[column]]
    if (!is.character(x) && !is.factor(x)) stop("Proposal IDs must be text: ", column, ".")
    x <- as.character(x)
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  })
  ids <- do.call(cbind, ids)
  colnames(ids) <- variants
  data$proposed_id <- Reduce(function(x, y) ifelse(is.na(x), y, x), as.data.frame(ids))
  agrees <- Reduce(`&`, lapply(as.data.frame(ids), function(id) {
    both_blank <- is.na(id) & is.na(ids[, 1L])
    both_blank | (!is.na(id) & !is.na(ids[, 1L]) & id == ids[, 1L])
  }))
  # Preserve the user's status (including cost bands) while splitting on disagreement.
  data$status <- ifelse(is.na(data$status) | !nzchar(data$status), NA_character_,
                        paste0(data$status, ifelse(agrees, " / agree", " / disagree")))
  group_rows <- c(list(seq_len(nrow(data))), lapply(subgroups, function(group) which(data$group == group)))
  groups <- c(NA_character_, subgroups)
  metrics <- expand.grid(group_no = seq_along(groups), variant_no = seq_along(variants),
                         metric = c("false", "missed"), stringsAsFactors = FALSE)
  metrics <- rbind(metrics, data.frame(group_no = seq_along(groups), variant_no = NA_integer_,
                                       metric = "exists"))
  metrics$outcome <- paste0("linkage_", metrics$metric,
                            ifelse(is.na(metrics$variant_no), "", metrics$variant_no))
  metrics$target <- paste0(metrics$outcome, "_", metrics$group_no)
  proxy <- paste0(metrics$outcome, "_proxy")
  if (any(proxy %in% names(data))) stop("Columns named by the linkage audit are reserved.")
  data[unique(proxy)] <- 0
  counts <- lapply(seq_len(nrow(metrics)), function(i) {
    row <- metrics[i, ]
    eligible <- group_rows[[row$group_no]]
    denominator <- length(eligible)
    if (row$metric == "false") eligible <- eligible[!is.na(ids[eligible, row$variant_no])]
    target <- audit_target(row$target, proxy[i], c(0, 1), tolerance, binary = TRUE)
    target$case_weights <- numeric(nrow(data))
    target$case_weights[eligible] <- if (length(eligible)) 1 / denominator else numeric()
    target$outcome <- row$outcome
    target
  })
  cohort <- audit_cohort(data, c(targets, counts))
  if (any(cohort$outcomes[!cohort$names %in% metrics$target] %in% metrics$outcome)) {
    stop("Analysis outcomes beginning with the generated linkage field names are reserved.")
  }
  statistics <- linkage_statistics(cohort, data, outcomes, variants, metrics$target, missing_outcomes)
  cohort$linkage <- list(ids = ids, groups = groups, group_rows = group_rows,
                         metrics = metrics, statistics = statistics)
  cohort
}

linkage_statistics <- function(cohort, data, outcomes, variants, metric_targets, missing_outcomes) {
  if (is.list(outcomes) && !length(outcomes)) return(NULL)
  if (!is.list(outcomes) || is.null(names(outcomes)) || anyDuplicated(names(outcomes)) ||
      !all(names(outcomes) %in% setdiff(report_names(cohort), metric_targets))) {
    stop("Supply outcome columns in a list named by analysis target.")
  }
  tables <- lapply(names(outcomes), function(name) {
    columns <- outcomes[[name]]
    if (!is.character(columns) || anyDuplicated(names(columns)) ||
        !setequal(names(columns), variants) || !all(columns %in% names(data))) {
      stop("Supply one outcome column per variant for target ", name, ".")
    }
    model <- cohort$models[[name]]
    j <- match(if (is.null(model)) name else model$component_names[1L], cohort$names)
    specification <- cohort$targets[[j]]
    value <- vapply(variants, function(variant) {
      y <- data[[columns[[variant]]]]
      if (!is.numeric(y) || !is.null(dim(y)) || any(is.nan(y)) ||
          any(y < specification$bounds[1L] | y > specification$bounds[2L], na.rm = TRUE) ||
          ((specification$binary || isTRUE(specification$count)) && any(y != floor(y), na.rm = TRUE))) {
        stop("Invalid provisional outcomes for target ", name, " and variant ", variant, ".")
      }
      if (anyNA(y)) {
        if (missing_outcomes != "complete_case" || !is.null(model) || !is.null(specification$case_weights)) {
          stop("Missing provisional outcomes for target ", name, " and variant ", variant,
               ". Complete-case comparison is available for means and group contrasts.")
        }
        return(linkage_complete_case(y, data$group, specification$contrast, name, variant))
      }
      if (is.null(model)) return(cohort$constants[j] + sum(cohort$weights[, j] * y))
      fit <- fit_audit_glm(model, y, seq_along(y), rep(1, length(y)), model$anchor)
      if (is.null(fit)) stop("The GLM did not converge for target ", name, " and variant ", variant, ".")
      glm_contrast(model, fit)
    }, numeric(1))
    data.frame(variant = variants, target = name, provisional = unname(value))
  })
  do.call(rbind, tables)
}

linkage_complete_case <- function(y, group, contrast, name, variant) {
  if (is.null(contrast)) {
    estimates <- mean(y, na.rm = TRUE)
    contrast <- 1
  } else {
    contrast <- contrast[contrast != 0]
    estimates <- tapply(y, group, mean, na.rm = TRUE)[names(contrast)]
  }
  if (anyNA(estimates)) {
    stop("No observed provisional outcomes in a required group for target ", name, " and variant ", variant, ".")
  }
  sum(contrast * estimates)
}

review_outcomes <- function(cohort) {
  outcomes <- unique(vapply(cohort$targets, outcome_key, character(1)))
  setdiff(outcomes, cohort$linkage$metrics$outcome)
}

read_linkage_reference <- function(status, verified, followup = FALSE) {
  status <- as.character(status)
  status[is.na(status) | !nzchar(status)] <- if (followup) "unresolved" else NA_character_
  found <- !is.na(verified)
  if (anyNA(status) || any(!status %in% c("matched", "no_match", "unresolved")) ||
      any((status == "matched") != found)) {
    stop("Record matched with a verified ID, or no_match or unresolved with a blank ID.")
  }
  status != "unresolved"
}

linkage_review_values <- function(cohort, index, verified, known) {
  ids <- cohort$linkage$ids[index, , drop = FALSE]
  found <- !is.na(verified)
  values <- list(linkage_exists = as.numeric(found))
  for (i in seq_len(ncol(ids))) {
    accepted <- !is.na(ids[, i])
    correct <- accepted & found & ids[, i] == verified
    values[[paste0("linkage_false", i)]] <- as.numeric(accepted & !correct)
    values[[paste0("linkage_missed", i)]] <- as.numeric(found & !correct)
  }
  lapply(values, function(x) replace(x, !known, NA_real_))
}

reference_decision <- function(proposed, verified, known) {
  accepted <- !is.na(proposed)
  found <- !is.na(verified)
  ifelse(!known, "unresolved", ifelse(accepted,
    ifelse(found & proposed == verified, "correct_link", "wrong_link"),
    ifelse(found, "missed_link", "no_link")))
}
