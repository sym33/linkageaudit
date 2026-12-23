print.linkage_audit_cohort <- function(x, ...) {
  cat("Linkage audit cohort\n", nrow(x$data), " source units across ",
      length(x$rows), " strata\n", sep = "")
  cat("Analysis targets: ", paste(report_names(x), collapse = ", "), "\n", sep = "")
  invisible(x)
}

print.linkage_audit_sample <- function(x, ...) {
  stages <- c(pilot = "Pilot", second = "Probability wave")
  cat(stages[[x$phase]], " review sample\n", length(x$index), " units to review\n",
      "Use audit_sheet() to open or export the review form.\n", sep = "")
  invisible(x)
}

print.linkage_audit_reviews <- function(x, ...) {
  cat("Imported reviews\n", length(x$decision), " rows\n", sep = "")
  if (any(!is.na(x$minutes))) {
    cat(sum(!is.na(x$minutes)), " with recorded times\n", sep = "")
  }
  counts <- table(x$decision)
  if (length(counts)) print(counts, ...)
  invisible(x)
}
