audit_brier <- function(name, proxy, prediction, tolerance, compare = NULL, outcome = name) {
  target <- audit_target(name, proxy, c(0, 1), tolerance, binary = TRUE, outcome = outcome)
  stopifnot(is.character(prediction), length(prediction) == 1L, !is.na(prediction),
            is.null(compare) || (is.character(compare) && length(compare) == 1L && !is.na(compare)))
  target$brier <- list(prediction = prediction, compare = compare)
  target$outcome <- outcome
  target
}

compile_brier <- function(target, data) {
  proxy <- data[[target$proxy]]
  if (is.null(proxy) || !is.numeric(proxy) || any(!proxy %in% c(0, 1))) {
    stop("Provisional Brier outcomes must be coded as numeric 0 or 1: ", target$proxy)
  }
  probability <- function(col) {
    x <- data[[col]]
    if (!is.numeric(x) || !is.null(dim(x)) || length(x) != nrow(data) ||
        any(!is.finite(x) | x < 0 | x > 1)) {
      stop("The frozen prediction column must contain probabilities for every source unit: ", col)
    }
    x
  }
  p <- probability(target$brier$prediction)
  other <- target$brier$compare
  if (is.null(other)) {
    target$case_weights <- (1 - 2 * p) / nrow(data)
    target$constant <- mean(p^2)
  } else {
    q <- probability(other)
    target$case_weights <- 2 * (q - p) / nrow(data)
    target$constant <- mean(p^2 - q^2)
  }
  target
}
