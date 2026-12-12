#' Configure an independent group scale
#'
#' @param group Target name of an existing group.
#' @param palette Optional named palette or vector of colours in increasing
#'   numeric order. Named sequential palettes run from dark at the low end to pale at the high end.
#' @param reverse Reverse the fill palette, or map smaller size values to larger areas.
#' @param area_range Optional pair of nondecreasing fractions in [0, 1] for
#'   the smallest and largest glyph areas. Equal endpoints give constant areas.
#'   The size guide uses the same range. NULL restores the full range.
#' @param palette_range Two increasing swatch indices from the named Brewer
#'   palette in its original order. For example c(3, 8) excludes its extremes.
#' @param mapping "discrete" samples the nearest palette swatch (the default).
#'   "continuous" interpolates between swatches and uses the same ramp in its key.
#' @param limits Optional two increasing limits, in the units of the channel.
#'   Limits must cover observed values. Raw area and length start at zero.
#' @param breaks Optional increasing guide values within the domain. Defaults
#'   to 0.2 steps on unit colour scales. Unit bubble-area keys label endpoints;
#'   separate normalized symbol-area keys use three labelled marks.
#' @param omit Optional pair of limits for an open interval omitted from the
#'   bar length axis. Supply values in the units of length_by (set it to "raw"
#'   for measured units). The interval must lie inside the length domain and
#'   contain no observed bar endpoints. Applies to all bars in the group.
#'   Crossing bars carry a double slash and each affected column names the
#'   omitted interval. Fill, printed values and scores keep their original scales.
#' @param title Optional individual-channel guide title. Use bench_legend(titles = ...)
#'   to rename a combined symbol guide without separating its channels.
#' @param reset Replace this channel's previous scale settings with constructor
#'   defaults. Otherwise only explicitly supplied fields change. Explicit NULL
#'   clears optional overrides such as limits, breaks, palette or title.
#' @param show Display this guide. A bar length sharing its visible fill
#'   domain and mapping uses the same key by default. Set show = TRUE in
#'   bench_scale_length() to display a separate length key.
#' @return A scale component. Defaults train normalized values on [0,1], rank on
#'   [1, number of rows], and raw fill on the range over participating metrics
#'   within the group. Raw lengths and areas use [0, observed maximum] and
#'   require non-negative data. Discrete mappings use the nearest palette anchor. Colour keys
#'   show the source ramp on devices supporting gradients and its swatches otherwise. Use separate groups for incompatible raw units.
#' @examples
#' bench_scale_fill("Quality", palette = "Blues")
#' bench_scale_size("Quality", limits = c(0, 1), breaks = c(0, .5, 1))
#' bench_scale_length("Resources", title = "Efficiency")
#' @export
bench_scale_fill <- function(group, palette = NULL, limits = NULL, breaks = NULL,
                             title = NULL, show = TRUE, reverse = FALSE,
                             palette_range = NULL, mapping = c("discrete", "continuous"), reset = FALSE) {
  if (!is.null(palette_range)) {
    bounds_pair(palette_range, "palette_range")
    if (any(palette_range < 1 | palette_range != floor(palette_range))) abort("palette_range needs swatch indices.")
  }
  scale <- scale_spec(group, "fill", palette, limits, breaks, title, show)
  scale$reverse <- flag(reverse, "reverse")
  scale["palette_range"] <- list(palette_range)
  scale$mapping <- match.arg(mapping)
  scale$explicit_mapping <- !missing(mapping)
  supplied <- setdiff(names(match.call())[-1L], c("group", "reset"))
  if ("mapping" %in% supplied) supplied <- c(supplied, "explicit_mapping")
  component_update(scale, supplied, reset)
}

#' @rdname bench_scale_fill
#' @export
bench_scale_size <- function(group, limits = NULL, breaks = NULL, title = NULL, show = TRUE,
                             reset = FALSE, reverse = FALSE, area_range = NULL) {
  if (!is.null(area_range)) {
    numbers(area_range, "area_range")
    if (length(area_range) != 2L || any(area_range < 0 | area_range > 1) ||
        area_range[1] > area_range[2]) abort("area_range needs two nondecreasing fractions in [0, 1].")
    if (all(area_range == c(0, 1))) area_range <- NULL
  }
  scale <- scale_spec(group, "size", NULL, limits, breaks, title, show)
  scale$reverse <- flag(reverse, "reverse")
  scale["area_range"] <- list(area_range)
  component_update(scale, setdiff(names(match.call())[-1L], c("group", "reset")), reset)
}

#' @rdname bench_scale_fill
#' @export
bench_scale_length <- function(group, limits = NULL, breaks = NULL, title = NULL, show = TRUE,
                               omit = NULL, reset = FALSE) {
  if (!is.null(omit)) bounds_pair(omit, "omit")
  scale <- scale_spec(group, "length", NULL, limits, breaks, title, show)
  scale["omit"] <- list(omit)
  component_update(scale, setdiff(names(match.call())[-1L], c("group", "reset")), reset)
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

validate_colours <- function(x) {
  if (!is.character(x) || anyNA(x) || !length(x)) abort("Supply valid R colours.")
  tryCatch(grDevices::col2rgb(x), error = function(e) abort("Invalid colour: ", conditionMessage(e)))
  x
}

palette_for <- function(palette, reverse = FALSE, palette_range = NULL) {
  if (identical(palette, "Teals")) palette <- "BuGn"
  info <- RColorBrewer::brewer.pal.info
  if (length(palette) == 1L && palette %in% rownames(info)) {
    swatches <- RColorBrewer::brewer.pal(info[palette, "maxcolors"], palette)
    if (!is.null(palette_range)) {
      if (palette_range[2] > length(swatches)) abort("palette_range exceeds the Brewer palette.")
      swatches <- swatches[seq.int(palette_range[1], palette_range[2])]
    }
    out <- rev(swatches)
  } else {
    if (!is.null(palette_range)) abort("palette_range requires a named Brewer palette.")
    if (length(palette) < 2L) abort("Use an RColorBrewer name or at least two colours.")
    out <- validate_colours(palette)
  }
  if (reverse) rev(out) else out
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
  if (identical(as.double(domain), c(0, 1)) && variable != "rank") return(seq(0, 1, by = .2))
  mid <- sum(domain / 2)
  if (variable == "rank") mid <- round(mid)
  unique(c(domain[1], mid, domain[2]))
}

train_scales <- function(plot, cells) {
  scales <- list()
  titles <- plot$legend$titles
  unknown <- setdiff(names(titles), names(plot$groups))
  if (length(unknown)) abort("Unknown combined-guide group: ", paste(unknown, collapse = ", "),
                             ". Available groups: ", paste(names(plot$groups), collapse = ", "), ".")
  for (g in plot$groups) {
    specs <- list()
    for (a in c("fill", "size", "length")) {
      uses <- vapply(g$geoms, function(geom) a %in% geom$channels, logical(1))
      if (!any(uses)) {
        if (!is.null(plot$scales[[g$name]][[a]]$omit)) abort("Add a bar before specifying omit for ", g$name, ".")
        next
      }
      variable <- switch(a, fill = g$fill, size = g$size, length = g$length_by)
      field <- if (a == "size" && "size_value" %in% names(cells)) "size_value" else variable
      values <- cells[[field]][cells$group == g$name & cells$metric %in% g$metrics[uses]]
      cfg <- plot$scales[[g$name]][[a]]
      n <- if (is.null(plot$section)) nrow(plot$data) else max(table(plot$data[[plot$section]]))
      domain <- scale_domain(values, variable, a, n, cfg$limits)
      breaks <- cfg$breaks %or% scale_breaks(domain, variable)
      if (a == "size" && is.null(cfg$breaks) && identical(as.double(domain), c(0, 1)) &&
          !all(vapply(g$geoms[uses], function(geom) geom$type == "symbol", logical(1)))) {
        breaks <- c(0, .0625, .25, .5625, 1)
      }
      if (length(breaks) && (anyNA(domain) || any(breaks < domain[1] | breaks > domain[2]))) {
        abort("Guide breaks outside scale limits for ", g$name, ".")
      }
      omit <- cfg$omit
      if (!is.null(omit)) {
        if (any(vapply(g$geoms[uses], function(x) x$type != "bar", logical(1)))) {
          abort("Broken length scales require bar geometry in ", g$name, ".")
        }
        if (anyNA(domain) || omit[1] <= domain[1] || omit[2] >= domain[2]) {
          abort("omit must lie strictly inside the bar length domain for ", g$name, ".")
        }
        inside <- function(x) x > omit[1] & x < omit[2]
        if (any(inside(values), na.rm = TRUE)) abort("A bar endpoint lies inside omit for ", g$name, ".")
        if (is.null(cfg$breaks)) breaks <- domain
        if (any(inside(breaks))) abort("A guide break lies inside omit for ", g$name, ".")
      }
      palette <- if (a == "fill") palette_for(cfg$palette %or% g$palette, cfg$reverse %or% FALSE, cfg$palette_range)
      heading <- switch(a,
        fill = paste(g$name, switch(variable, normalized = "utility", rank = "rank", raw = "raw score")),
        size = if (variable == "normalized") "Normalized score" else paste("Area /", variable),
        length = if (variable == "normalized") "Utility / length" else paste("Length /", variable))
      if (a != "fill" && variable == "raw") heading <- paste(g$name, heading, sep = " / ")
      redundant_length <- a == "length" && isTRUE(specs$fill$show) &&
        identical(variable, specs$fill$variable) && identical(domain, specs$fill$domain)
      specs[[a]] <- list(variable = variable, domain = domain, breaks = breaks,
                         aesthetic = a, palette = palette, mapping = cfg$mapping %or% "discrete",
                         explicit_mapping = isTRUE(cfg$explicit_mapping), omit = omit, automatic = is.null(cfg$breaks),
                         title = cfg$title %or% heading,
                         show = cfg$show %or% (!redundant_length))
      if (field != variable) specs[[a]]$field <- field
      if (a == "size" && isTRUE(cfg$reverse)) specs[[a]]$reverse <- TRUE
      if (a == "size" && !is.null(cfg$area_range)) specs[[a]]$area_range <- cfg$area_range
    }
    if (!is.null(specs$size) && all(vapply(g$geoms, function(geom) geom$type == "square", logical(1)))) {
      specs$size$glyph <- "square"
    }
    symbols <- vapply(g$geoms, function(geom) geom$type == "symbol", logical(1))
    if (any(symbols) && !is.null(specs$size)) {
      thresholds <- vapply(g$geoms[symbols], "[[", numeric(1), "threshold")
      if (length(unique(thresholds)) == 1L && all(symbols)) {
        specs$size$symbol_threshold <- thresholds[1]
        if (!is.null(specs$fill) && specs$fill$show && specs$size$show &&
            identical(specs$fill$variable, "normalized") &&
            identical(specs$size$variable, "normalized") &&
            !isTRUE(specs$size$reverse) &&
            is.null(specs$size$area_range) &&
            identical(specs$fill$domain, specs$size$domain) &&
            identical(specs$fill$breaks, specs$size$breaks) &&
            is.null(plot$scales[[g$name]]$fill$title) &&
            is.null(plot$scales[[g$name]]$size$title)) {
          specs$fill$aesthetic <- "symbol"
          specs$fill$title <- titles[[g$name]] %or% g$name
          specs$fill$symbol_threshold <- thresholds[1]
          specs$size$show <- FALSE
        }
      }
    }
    combined <- identical(specs$fill$aesthetic, "symbol")
    if (!is.null(titles[[g$name]]) && !combined) {
      abort("Group '", g$name, "' has no combined symbol guide. Use bench_scale_fill() or ",
            "bench_scale_size() titles for separate channels, or clear channel title/break overrides ",
            "to restore matching normalized guides. Clear the combined title with bench_legend(titles = NULL).")
    }
    if (!combined && !is.null(specs$size$symbol_threshold) &&
        is.null(plot$scales[[g$name]]$size$breaks) &&
        identical(as.double(specs$size$domain), c(0, 1))) {
      specs$size$breaks <- c(0, .5, 1)
    }
    scales[[g$name]] <- specs
  }
  scales
}

mapped_fraction <- function(scale, value) {
  area <- if (isTRUE(all(scale$domain == 0)) && scale$aesthetic != "fill") {
    ifelse(is.na(value), NA_real_, 0)
  } else fraction(value, scale$domain)
  if (isTRUE(scale$reverse)) 1 - area else area
}

mapped_area <- function(scale, value) {
  area <- mapped_fraction(scale, value)
  range <- scale$area_range
  if (is.null(range)) area else range[1] + diff(range) * area
}

mapped_colour <- function(scale, value) {
  t <- mapped_fraction(scale, value)
  n <- length(scale$palette)
  if (identical(scale$mapping, "continuous")) {
    rgba <- grDevices::colorRamp(scale$palette, alpha = TRUE)(t)
    return(grDevices::rgb(rgba[, 1], rgba[, 2], rgba[, 3], rgba[, 4], maxColorValue = 255))
  }
  scale$palette[1L + round(t * (n - 1L))]
}
