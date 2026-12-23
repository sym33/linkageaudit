projection_model <- function(result) {
  e <- result$evidence
  cohort <- result$cohort
  strata <- cohort$data$stratum
  audited_strata <- strata[e$index]
  target_models <- lapply(seq_along(e$names), function(j) {
    known <- which(!is.na(e$values[, j]))
    if (!length(known)) return(NULL)
    split_known <- split(known, audited_strata[known])
    residual <- e$values[, j] - cohort$proxy[e$index, j]
    strata_rows <- split(seq_len(nrow(cohort$data)), strata)
    lapply(names(strata_rows), function(h) {
      local <- split_known[[h]]
      donors <- if (length(local)) local else known
      sampled <- which(audited_strata == as.integer(h))
      open <- sum(is.na(e$values[sampled, j]))
      list(rows = strata_rows[[h]], residuals = residual[donors],
           beta = c(0.5 + open, 0.5 + length(sampled) - open))
    })
  })
  absent <- vapply(target_models, is.null, logical(1))
  if (any(absent)) return(paste("No verified outcomes for", paste(e$names[absent], collapse = ", ")))
  times <- split(e$minutes[!is.na(e$minutes)], audited_strata[!is.na(e$minutes)])
  diagnostics <- data.frame(target = e$names, verified_rows = colSums(!is.na(e$values)),
                            open_rows = colSums(is.na(e$values)),
                            strata_using_pooled_donors = vapply(seq_along(e$names), function(j) {
                              length(setdiff(unique(strata), audited_strata[!is.na(e$values[, j])]))
                            }, integer(1)))
  list(targets = target_models, primary_times = times, diagnostics = diagnostics)
}

simulate_projection <- function(result, model) {
  cohort <- result$cohort
  e <- result$evidence
  truth <- matrix(NA_real_, nrow(cohort$data), length(e$names))
  visible <- truth
  common_missing <- stats::runif(nrow(truth))
  for (j in seq_along(e$names)) {
    target <- e$targets[[j]]
    for (h in model$targets[[j]]) {
      i <- h$rows
      residual <- h$residuals[sample.int(length(h$residuals), length(i), replace = TRUE)]
      y <- pmin(target$bounds[2L], pmax(target$bounds[1L], cohort$proxy[i, j] + residual))
      if (target$binary) y <- stats::rbinom(length(i), 1, y)
      truth[i, j] <- y
      visibility <- common_missing[i] >= stats::rbeta(1L, h$beta[1L], h$beta[2L])
      visible[i[visibility], j] <- y[visibility]
    }
  }
  resolved <- which(!is.na(e$values), arr.ind = TRUE)
  truth[cbind(e$index[resolved[, 1L]], resolved[, 2L])] <- e$values[resolved]
  list(truth = truth, visible = visible)
}

spend_projection <- function(model_times, keys, planned) {
  sum(vapply(seq_along(planned), function(i) {
    times <- model_times[[keys[i]]]
    if (length(times)) times[sample.int(length(times), 1L)] else planned[i]
  }, numeric(1)))
}

draw_followup_minutes <- function(costs, statuses, ready, indices) {
  minutes <- costs$minutes
  if (!length(indices) || is.null(costs$timing)) return(minutes)
  for (state in c(FALSE, TRUE)) {
    keep <- indices[ready[indices] == state]
    group <- split(keep, statuses[keep])
    pools <- if (state) costs$timing$pools$resolved else costs$timing$pools$open
    for (h in names(group)) {
      times <- pools[[h]]
      boot <- times[sample.int(length(times), length(times), replace = TRUE)]
      ii <- group[[h]]
      minutes[ii] <- boot[sample.int(length(boot), length(ii), replace = TRUE)]
    }
  }
  minutes
}

project_budget <- function(report, result, model, costs) {
  e <- result$evidence
  cohort <- result$cohort
  margin <- result$estimates$material_change
  reference <- result$estimates$reference
  actions <- names(report$plans)
  n <- report$simulations
  k <- length(e$names)
  trials <- array("undetermined", c(n, length(actions), k), dimnames = list(NULL, actions, e$names))
  widths <- array(NA_real_, dim(trials), dimnames = dimnames(trials))
  actual <- matrix(NA_character_, n, k)
  spent <- matrix(0, n, length(actions), dimnames = list(NULL, actions))
  statuses <- e$cases$status
  followup <- actions[startsWith(actions, "followup_")]
  followup_indices <- sort(unique(unlist(lapply(report$plans[followup], "[[", "index"))))

  for (i in seq_len(n)) {
    pseudo <- simulate_projection(result, model)
    diff <- colSums(cohort$weights * pseudo$truth) - reference
    actual[i, ] <- ifelse(diff > margin, "material_increase",
                          ifelse(diff < -margin, "material_decrease", "within_margin"))
    chance <- costs$chance
    if (!is.null(costs$successes)) {
      # Share each status-level draw across all cases and all action alternatives.
      first <- match(e$cases$status, e$cases$status)
      unique_rows <- unique(first)
      p <- stats::rbeta(length(unique_rows), costs$successes[unique_rows] + 0.5,
                        costs$failures[unique_rows] + 0.5)
      chance <- p[match(first, unique_rows)]
    }
    ready <- if (length(chance)) stats::runif(length(chance)) < chance else logical()
    round_times <- draw_followup_minutes(costs, statuses, ready, followup_indices)
    for (action in actions) {
      plan <- report$plans[[action]]
      end <- result$estimates
      if (action == "sample_more") {
        sampled <- audit_draw(plan)
        idx <- sampled$index
        sample_strata <- cohort$data$stratum[idx]
        spent[i, action] <- if (report$unit == "cases") length(idx) else
          spend_projection(model$primary_times, as.character(sample_strata), cohort$data$minutes[idx])
        sampled_rows <- split(seq_along(idx), sample_strata)
        values <- rbind(e$values, pseudo$visible[idx, , drop = FALSE])
        end <- do.call(rbind, lapply(seq_len(k), function(j) {
          estimate_target(j, cohort, c(e$index, idx), values[, j], sampled_rows, plan,
                          result$level, result$estimator)
        }))
        end$material_change <- margin
        end$reference <- reference
        end <- assess_change(end)
      } else if (startsWith(action, "followup_")) {
        form <- audit_sheet(plan)
        for (j in seq_len(k)) {
          fill <- is.na(e$values[plan$index, j]) & ready[plan$index]
          form[[paste0("value_", e$names[j])]][fill] <- pseudo$truth[e$index[plan$index[fill]], j]
        }
        form$evidence <- rep("Planning simulation", nrow(form))
        end <- audit_refine(plan, form)$estimates
        spent[i, action] <- if (report$unit == "cases") nrow(form) else
          sum(round_times[plan$index])
      }
      trials[i, action, ] <- end$assessment
      widths[i, action, ] <- end$bounded_upper - end$bounded_lower
    }
  }

  results <- lapply(actions, function(action) {
    prediction <- matrix(trials[, action, ], n, k)
    decided <- prediction != "undetermined"
    correct <- decided & prediction == actual
    wrong <- decided & !correct
    over <- spent[, action] > report$additional_budget + 1e-9
    list(action = data.frame(action = action, mean_additional_cost = mean(spent[, action]),
                             over_budget = mean(over), all_targets_decided = mean(rowSums(decided) == k),
                             all_correct_within_budget = mean(rowSums(correct) == k & !over),
                             any_wrong_decision = mean(rowSums(wrong) > 0)),
         targets = data.frame(action = action, target = e$names, decided = colMeans(decided),
                              correct_within_budget = colMeans(correct & !over),
                              wrong = colMeans(wrong),
                              mean_interval_width = colMeans(matrix(widths[, action, ], n, k))))
  })
  report$projections <- do.call(rbind, lapply(results, "[[", "action"))
  report$targets <- do.call(rbind, lapply(results, "[[", "targets"))
  report
}
