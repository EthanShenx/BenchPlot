#' Draw repeated observations or a numeric summary badge
#' @param colours Optional named R colours keyed by method ID. With a colour
#'   map, unmatched methods use the theme's line colour. Otherwise fill follows
#'   the group's scale, using the sample median for distributions.
#' @param breaks Optional increasing raw axis tick values for a distribution.
#'   Supply `bounds` in [bench_group()] to set the raw axis domain. Without
#'   bounds, the axis spans the observations across all methods for that metric.
#' @param decimals Optional fixed precision for a badge. NULL uses theme digits.
#' @return A geometry specification for [bench_group()]. Distribution geometry
#'   takes a list column of numeric run vectors and requires a `boxplot` or
#'   `ridgeline` layout. Empty and all-missing vectors draw the missing marker.
#'   Boxplots use Tukey whiskers and show each observed run. Ridges use a shared
#'   kernel bandwidth and height scale per metric, with a vertical mark for
#'   single or constant observations. A badge prints its supplied numeric value.
#' @examples
#' d <- data.frame(Method = c("A", "B"), Overall = c(2, 1))
#' d$Recall <- list(c(.5, .6, .72), c(.7, .8, .85))
#' colours <- c(A = "#CCE5F0", B = "#FED6AF")
#' benchplot(d, "Method") + bench_layout("boxplot") +
#'   bench_group("Scores", "Recall", bench_geom_distribution(colours)) +
#'   bench_group("Summary", "Overall", bench_geom_badge(colours, decimals = 0))
#' @export
bench_geom_distribution <- function(colours = NULL, breaks = NULL) {
  geom <- method_colour_geom("distribution", colours)
  if (!is.null(breaks)) {
    numbers(breaks, "breaks")
    if (!length(breaks) || is.unsorted(breaks, strictly = TRUE)) abort("Use increasing breaks.")
    geom$breaks <- breaks
  }
  geom
}

#' @rdname bench_geom_distribution
#' @export
bench_geom_badge <- function(colours = NULL, decimals = NULL) {
  geom <- method_colour_geom("badge", colours)
  geom$decimals <- decimal_places(decimals)
  geom
}

method_colour_geom <- function(type, colours) {
  if (!is.null(colours)) {
    validate_colours(colours)
    strings(names(colours), "colours names", unique = TRUE)
  }
  geom <- geom_spec(type, if (is.null(colours)) "fill" else character())
  geom$colours <- colours
  geom
}

validate_samples <- function(x, metric, bounds) {
  if (!is.list(x) || !is.null(dim(x))) {
    abort("Distribution metric '", metric, "' needs a list column of numeric run vectors.")
  }
  for (i in seq_along(x)) {
    runs <- x[[i]]
    if (is.null(runs) || (is.logical(runs) && is.null(dim(runs)) && all(is.na(runs)))) next
    label <- paste0("Distribution metric '", metric, "', input row ", i)
    numbers(runs, label, missing = TRUE)
    if (!is.null(bounds) && any(runs < bounds[1] | runs > bounds[2], na.rm = TRUE)) {
      abort(label, " has observations outside bounds.")
    }
  }
}

distribution_panel <- function(samples, bounds, breaks, type, metric) {
  observed <- lapply(samples, function(runs) runs[!is.na(runs)])
  pooled <- unlist(observed, use.names = FALSE)
  domain <- bounds %or% if (length(pooled)) range(pooled)
  if (is.null(domain)) return(list())
  if (is.null(breaks)) {
    breaks <- unique(domain)
    if (is.finite(diff(domain)) && diff(domain) > 0) {
      ticks <- pretty(domain, n = 4)
      ticks <- ticks[ticks >= domain[1] & ticks <= domain[2]]
      if (length(ticks) >= 2L) breaks <- ticks
    }
  } else if (any(breaks < domain[1] | breaks > domain[2])) {
    abort("Distribution breaks outside axis bounds for '", metric, "'.")
  }
  scaled <- lapply(observed, fraction, limits = domain)
  if (type == "boxplot") {
    marks <- lapply(scaled, function(x) {
      if (!length(x)) return(NULL)
      middle <- stats::quantile(x, c(.25, .5, .75), names = FALSE)
      spread <- middle[3] - middle[1]
      whiskers <- range(x[x >= middle[1] - 1.5 * spread & x <= middle[3] + 1.5 * spread])
      list(x = x, middle = middle, whiskers = whiskers)
    })
  } else {
    variable <- vapply(scaled, function(x) length(x) > 1L && min(x) < max(x), logical(1))
    marks <- lapply(scaled, function(x) if (length(x)) list(median = stats::median(x)))
    if (any(variable)) {
      bandwidth <- max(stats::bw.nrd0(unlist(scaled, use.names = FALSE)), 1 / 256)
      curves <- lapply(scaled[variable], stats::density, bw = bandwidth, from = 0, to = 1, n = 256L)
      peak <- max(vapply(curves, function(d) max(d$y), numeric(1)))
      marks[variable] <- Map(function(mark, d) {
        c(mark, list(x = d$x, height = d$y / peak))
      }, marks[variable], curves)
    }
  }
  list(ticks = breaks, positions = fraction(breaks, domain), marks = marks)
}
