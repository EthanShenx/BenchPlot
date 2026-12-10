#' Normalize a metric while preserving missing observations
#'
#' @param x Numeric vector of raw measurements. Use NA for missing results.
#' @param direction Either "maximize" or "minimize". A larger normalized value
#'   always indicates better performance.
#' @param bounds Optional increasing pair of raw limits. Values outside these
#'   limits are errors. By default use the observed range within the metric.
#' @return Numeric vector on [0, 1]. An observed constant maps to 0.5 when
#'   using the observed range. Missing values stay missing.
#' @examples
#' bench_normalize(c(4, 2, NA, 3), "minimize")
#' @export
bench_normalize <- function(x, direction = "maximize", bounds = NULL) {
  numbers(x, "x", missing = TRUE)
  direction <- directions(direction, "x")
  if (!is.null(bounds)) {
    bounds_pair(bounds, "bounds")
    if (any(x < bounds[1] | x > bounds[2], na.rm = TRUE)) abort("Value outside bounds.")
  }
  if (all(is.na(x))) return(as.numeric(x))
  if (is.null(bounds)) bounds <- range(x, na.rm = TRUE)
  z <- fraction(x, bounds)
  if (direction == "minimize") 1 - z else z
}

#' Rank one metric with first place assigned to the best value
#' @inheritParams bench_normalize
#' @param direction Either \"maximize\" (largest raw value ranks first) or
#'   \"minimize\" (smallest raw value ranks first). Rank 1 always means best.
#' @param ties One of "min" (competition ranking), "average", or "max".
#' @return Numeric ranks, with NA for missing values.
#' @examples
#' bench_rank(c(0.9, 0.7, 0.9, NA))
#' @export
bench_rank <- function(x, direction = "maximize", ties = c("min", "average", "max")) {
  numbers(x, "x", missing = TRUE)
  direction <- directions(direction, "x")
  rank(if (direction == "maximize") -x else x,
       na.last = "keep", ties.method = match.arg(ties))
}

#' Calculate a weighted mean of direction-aware normalized metrics
#'
#' @param data Data frame of measurements.
#' @param metrics Ordered character vector of numeric column names.
#' @param weights Non-negative numeric weights, in metric order or named by
#'   metric. Zero-weight metrics are excluded. At least one weight is positive.
#' @param direction One direction for all metrics, or a vector in metric order
#'   or named by metric.
#' @param missing "propagate" returns NA if a positive-weight input is missing.
#'   "available" rescales the weights over the available inputs in that row.
#' @param bounds Named list of fixed limits for selected metrics. Other metrics
#'   use their observed ranges.
#' @return Numeric vector aligned with input rows. A row without any available
#'   positive-weight observation is NA. Input columns are preserved.
#' @examples
#' d <- data.frame(quality = c(2, 3), seconds = c(8, 4))
#' bench_aggregate(d, names(d), direction = c("maximize", "minimize"))
#' @export
bench_aggregate <- function(data, metrics, weights = 1, direction = "maximize",
                            missing = c("propagate", "available"), bounds = list()) {
  if (!is.data.frame(data) || anyDuplicated(names(data))) abort("Supply a data frame with unique columns.")
  strings(metrics, "metrics", unique = TRUE)
  columns_exist(data, metrics)
  direction <- directions(direction, metrics)
  weights <- by_metric(numbers(weights, "weights"), metrics, "weights")
  if (any(weights < 0) || !any(weights > 0)) abort("Invalid weights.")
  validate_bounds(bounds, metrics)
  missing <- match.arg(missing)
  values <- lapply(seq_along(metrics), function(i) {
    bench_normalize(data[[metrics[i]]], direction[i], bounds[[metrics[i]]])
  })
  active <- weights > 0
  z <- do.call(cbind, values[active])
  weights <- weights[active]
  vapply(seq_len(nrow(z)), function(i) {
    row <- z[i, ]
    observed <- !is.na(row)
    if (!any(observed) || (missing == "propagate" && !all(observed))) return(NA_real_)
    w <- weights[observed]
    w <- w / max(w)
    sum(row[observed] * w) / sum(w)
  }, numeric(1))
}

validate_bounds <- function(bounds, metrics) {
  if (!is.list(bounds) || (length(bounds) && (is.null(names(bounds)) ||
      anyDuplicated(names(bounds)) || !all(names(bounds) %in% metrics)))) {
    abort("bounds must be a list named by metric.")
  }
  invisible(lapply(bounds, bounds_pair, what = "bounds"))
}
