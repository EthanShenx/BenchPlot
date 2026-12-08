#' Configure an independent group scale
#'
#' @param group Target name of an existing group.
#' @param palette Optional named palette or vector of colours in increasing
#'   numeric order. Named palettes automatically reverse for rank.
#' @param limits Optional two increasing limits, in the units of the channel.
#'   Limits must cover observed values. Raw area and length start at zero.
#' @param breaks Optional numeric vector of unique increasing guide values
#'   within the domain. Defaults to endpoints and a middle value.
#' @param title Optional guide title.
#' @param show Display this guide.
#' @return A scale component. Defaults train normalized values on [0,1], rank on
#'   [1, number of rows], and raw fill on the range over participating metrics
#'   within the group. Raw lengths and areas use [0, observed maximum] and
#'   require non-negative data. Use separate groups for incompatible raw units.
#' @examples
#' bench_scale_fill("Quality", palette = c("#f1f5fa", "#274c77"))
#' bench_scale_size("Quality", limits = c(0, 1), breaks = c(0, .5, 1))
#' @export
bench_scale_fill <- function(group, palette = NULL, limits = NULL, breaks = NULL,
                             title = NULL, show = TRUE) {
  scale_spec(group, "fill", palette, limits, breaks, title, show)
}

#' @rdname bench_scale_fill
#' @export
bench_scale_size <- function(group, limits = NULL, breaks = NULL, title = NULL, show = TRUE) {
  scale_spec(group, "size", NULL, limits, breaks, title, show)
}

#' @rdname bench_scale_fill
#' @export
bench_scale_length <- function(group, limits = NULL, breaks = NULL, title = NULL, show = TRUE) {
  scale_spec(group, "length", NULL, limits, breaks, title, show)
}

scale_spec <- function(group, aesthetic, palette, limits, breaks, title, show) {
  one_string(group, "group")
  if (!is.null(limits)) bounds_pair(limits, "limits")
  if (!is.null(breaks)) {
    numbers(breaks, "breaks")
    if (!length(breaks) || is.unsorted(breaks, strictly = TRUE)) abort("Use increasing breaks.")
  }
  if (!is.null(title)) one_string(title, "title")
  component("bench_scale", group = group, aesthetic = aesthetic, palette = palette,
            limits = limits, breaks = breaks, title = title, show = flag(show, "show"))
}

palettes <- list(
  Blues = c("#e4f0f6", "#80b4cd", "#235876"),
  Purples = c("#f0e9f4", "#b5a1c8", "#63467d"),
  Greens = c("#e6f1e7", "#9ac7a4", "#376848"),
  Teals = c("#e1f0ec", "#84bcb0", "#25685f"),
  Oranges = c("#fff1e3", "#efb885", "#9b5124"),
  Greys = c("#eeeeef", "#abaeb3", "#4b505a")
)

colours <- function(x) {
  if (!is.character(x) || anyNA(x) || !length(x)) abort("Supply valid R colours.")
  tryCatch(grDevices::col2rgb(x), error = function(e) abort("Invalid colour: ", conditionMessage(e)))
  x
}

palette_for <- function(palette, variable) {
  if (length(palette) == 1L && palette %in% names(palettes)) {
    out <- palettes[[palette]]
    return(if (variable == "rank") rev(out) else out)
  }
  if (length(palette) < 2L) abort("Use a named BenchPlot palette or at least two colours.")
  colours(palette)
}

`%or%` <- function(x, fallback) if (is.null(x)) fallback else x

scale_domain <- function(values, variable, aesthetic, n, limits) {
  values <- values[!is.na(values)]
  extent <- variable == "raw" && aesthetic != "fill"
  if (extent && (any(values < 0) || (!is.null(limits) && limits[1] != 0))) {
    abort("Raw size and length require non-negative values and a zero baseline.")
  }
  if (!is.null(limits)) {
    if (any(values < limits[1] | values > limits[2])) abort("Observed values outside scale limits.")
    return(limits)
  }
  if (variable == "normalized") return(c(0, 1))
  if (variable == "rank") return(c(1, n))
  if (!length(values)) return(c(NA_real_, NA_real_))
  if (extent) return(c(0, max(values)))
  range(values)
}

scale_breaks <- function(domain, variable) {
  if (anyNA(domain)) return(numeric())
  mid <- sum(domain / 2)
  if (variable == "rank") mid <- round(mid)
  unique(c(domain[1], mid, domain[2]))
}

train_scales <- function(plot, cells) {
  scales <- list()
  for (g in plot$groups) {
    specs <- list()
    for (a in c("fill", "size", "length")) {
      uses <- vapply(g$geoms, function(geom) a %in% geom$channels, logical(1))
      if (!any(uses)) next
      variable <- switch(a, fill = g$fill, size = g$size, length = g$length_by)
      values <- cells[[variable]][cells$group == g$name & cells$metric %in% g$metrics[uses]]
      cfg <- plot$scales[[g$name]][[a]]
      domain <- scale_domain(values, variable, a, nrow(plot$data), cfg$limits)
      breaks <- cfg$breaks %or% scale_breaks(domain, variable)
      if (length(breaks) && (anyNA(domain) || any(breaks < domain[1] | breaks > domain[2]))) {
        abort("Guide breaks outside scale limits for ", g$name, ".")
      }
      palette <- if (a == "fill") palette_for(cfg$palette %or% g$palette, variable)
      heading <- switch(a, fill = g$name, size = "Circle area", length = "Bar length")
      if (a != "fill" && variable == "raw") heading <- paste(g$name, heading, sep = " / ")
      specs[[a]] <- list(variable = variable, domain = domain, breaks = breaks,
                         aesthetic = a, palette = palette,
                         title = cfg$title %or% paste(heading, variable, sep = " / "),
                         show = cfg$show %or% TRUE)
    }
    scales[[g$name]] <- specs
  }
  scales
}

mapped_fraction <- function(scale, value) {
  if (isTRUE(all(scale$domain == 0)) && scale$aesthetic != "fill") {
    return(ifelse(is.na(value), NA_real_, 0))
  }
  fraction(value, scale$domain)
}

mapped_colour <- function(scale, value) {
  t <- mapped_fraction(scale, value)
  rgb <- grDevices::colorRamp(scale$palette, alpha = TRUE)(t)
  grDevices::rgb(rgb[, 1], rgb[, 2], rgb[, 3], rgb[, 4], maxColorValue = 255)
}
