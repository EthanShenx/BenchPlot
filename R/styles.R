#' Choose a benchmark plotting option
#'
#' @param type "table" retains the default grouped table. "matrix" puts metrics
#'   in rows and methods in columns, with top labels and row-group colour strips.
#'   "sectioned" puts datasets in stacked bands, methods in rows and metric
#'   labels at the top. Declare datasets with benchplot(section = ...).
#'   "boxplot" aligns horizontal boxplots and observations across metrics.
#'   "ridgeline" uses framed panels for densities, bars and summary marks.
#'   "dotgrid" centres raw values inside equal-sized coloured dots, with angled
#'   metric labels and dashed row separators. Trailing bars provide a separate
#'   summary area with a vertical divider and horizontal headings.
#' @param title Optional title over the left label column. NULL uses method_header
#'   for matrix and boxplot layouts and leaves the corner empty in other layouts.
#' @param strip_colours Optional named colours for matrix metric-group strips.
#'   Unspecified groups use their header_fill or a Brewer palette swatch.
#' @param section_fill Dataset band colour, independent of row stripe_fill.
#' @param reset Replace previous layout settings with constructor defaults before
#'   applying this component. Otherwise only explicitly supplied fields change.
#'   Explicit NULL clears an optional override.
#' @return A layout component. Only the sectioned layout accepts dataset sections.
#'   Parent groups become extra strip tracks in a matrix. In a sectioned plot,
#'   dataset bands replace metric group headers. In the two distribution layouts,
#'   use [bench_geom_distribution()] for repeated observations and mix it with
#'   scalar geometries such as bars, squares and [bench_geom_badge()]. Panel axes
#'   use raw observations for distributions and the length scale for bars.
#'   Dot grids render bubble cells at a fixed size and use fill for comparison.
#'   They default to purple-to-green colours and three decimal places for labels.
#' @examples
#' d <- data.frame(Method = c("A", "B"), Quality = c(.4, .9))
#' p <- benchplot(d, "Method") + bench_group("Quality", "Quality", "square")
#' p + bench_layout("matrix", title = "Criteria")
#' d$Runs <- list(c(.3, .4, .6), c(.7, .9, .95))
#' q <- benchplot(d, "Method") + bench_group("Quality", "Runs", geom = "distribution")
#' q + bench_layout("boxplot")
#' q + bench_layout("ridgeline")
#' benchplot(d, "Method") + bench_group("Scores", "Quality") + bench_layout("dotgrid")
#' @export
bench_layout <- function(type = c("table", "matrix", "sectioned", "boxplot", "ridgeline", "dotgrid"), title = NULL,
                          strip_colours = NULL, section_fill = "#E5F5E0", reset = FALSE) {
  type <- match.arg(type)
  if (!is.null(title)) one_string(title, "title")
  if (!is.null(strip_colours)) {
    validate_colours(strip_colours)
    strings(names(strip_colours), "strip_colours names", unique = TRUE)
  }
  validate_colours(one_string(section_fill, "section_fill"))
  value <- component("bench_layout", type = type, title = title, strip_colours = strip_colours,
                     section_fill = section_fill)
  component_update(value, setdiff(names(match.call())[-1L], "reset"), reset)
}

# Symbols have a visible area floor and become progressively less round.
# Compensate for the area gained as corners straighten, so changing roundness
# does not introduce an extra jump in the area encoding.
symbol_dimensions <- function(area, threshold, row_h) {
  extent <- .025 + .975 * area
  corner <- .5 * (1 - pmin(1, area / threshold))
  side <- row_h * .92 * sqrt(extent / (1 - (4 - pi) * corner^2))
  list(side = side, radius = side * corner)
}

draw_symbol <- function(x, y, area, fill, threshold, row_h, rect, circle, ink = "black") {
  if (area == 0) circle(x, y, 4 * .025 / pi, fill) else {
    shape <- symbol_dimensions(area, threshold, row_h)
    rect(x - shape$side / 2, y - shape$side / 2, shape$side, shape$side, fill,
         col = ink, radius = shape$radius)
  }
}

# Mirror bottom-axis label anchoring to keep text above the matrix, including
# negative and shallow angles. Space is measured with the same font as tables.
top_axes <- function(labels, angle, em, measure) {
  a <- label_axes(labels, -angle, em, measure)
  a[c("top", "bottom")] <- list(-a$bottom, -a$top)
  a$sn <- -a$sn
  a
}

space_top_labels <- function(widths, axes) {
  axes$top <- axes$bottom
  space_rotated_labels(widths, axes)
}

build_style_layout <- function(plot) {
  cfg <- utils::modifyList(unclass(bench_layout()), plot$layout)
  matrix <- cfg$type == "matrix"
  if (matrix && !is.null(plot$section)) abort("Matrix layouts require unsectioned data.")
  if (!matrix && is.null(plot$section)) abort("Sectioned layouts need benchplot(section = ...).")
  if (!is.null(cfg$strip_colours) && any(!names(cfg$strip_colours) %in% names(plot$groups))) {
    abort("Unknown group in strip_colours.")
  }
  l <- build_table_layout(plot)
  th <- l$th
  em <- th$fontsize * 25.4 / 72
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(device))
  family <- if (th$family %in% names(grDevices::pdfFonts())) th$family else "Helvetica"
  measure <- function(x, size = th$fontsize) text_width(x, size, family)
  nmeta <- length(l$meta)
  nmetrics <- length(l$labels) - nmeta
  pad <- l$pad
  l$type <- cfg$type
  l$style <- cfg
  l$entries <- list()
  l$bands <- list()
  l$strips <- list()
  l$title <- cfg$title
  if (matrix) {
    rowlabels <- l$labels[-1L] # annotation rows followed by metric rows
    nann <- length(plot$annotations)
    axislabels <- as.character(plot$data[[plot$method]][plot$rows])
    left_w <- measure(c(rowlabels, cfg$title %or% th$method_header)) + 1.8
    strip_w <- 1.25
    tracks <- l$depth + 1L
    body_left <- pad + left_w + tracks * strip_w + .9
    ax <- top_axes(axislabels, th$label_angle, em, measure)
    widths <- rep(max(th$cell_width, l$row_h, ax$slot + .65), length(axislabels))
    widths <- pmax(widths, max(l$value_w) + 1.6)
    if (any(vapply(unlist(lapply(l$groups, "[[", "geoms"), recursive = FALSE), function(g) g$labels, logical(1)))) {
      widths <- pmax(widths, l$row_h * 1.23 + max(l$value_w) + 1.6)
    }
    widths <- space_top_labels(widths, ax)
    top <- pad + max(l$row_h, ax$bottom - ax$top) + .7
    row_y <- top + (seq_along(rowlabels) - .5) * l$row_h
    bottom <- top + length(rowlabels) * l$row_h
    centres <- body_left + cumsum(widths) - widths / 2
    l$axis_x <- centres
    l$row_labels <- rowlabels
    l$row_label_y <- row_y
    l$row_label_x <- pad + left_w - .6
    l$title <- cfg$title %or% th$method_header
    l$title_box <- c(pad, max(pad, top - l$row_h - .7), left_w, l$row_h)
    for (i in seq_along(l$groups)) {
      g <- l$groups[[i]]
      first <- l$starts[i] - nmeta + nann
      last <- l$ends[i] - nmeta + nann
      fill <- cfg$strip_colours[g$name] %or% g$header_fill
      if (is.null(fill) || is.na(fill)) fill <- palette_for(g$palette)[ceiling(length(palette_for(g$palette)) * .65)]
      l$strips[[length(l$strips) + 1L]] <- list(x = body_left - strip_w - .6,
        y = top + (first - 1L) * l$row_h, w = strip_w, h = (last - first + 1L) * l$row_h, fill = unname(fill))
    }
    for (span in l$spans) {
      first <- l$starts[span$first] - nmeta + nann
      last <- l$ends[span$last] - nmeta + nann
      l$strips[[length(l$strips) + 1L]] <- list(x = body_left - (tracks - span$level + 1) * strip_w - .6,
        y = top + (first - 1L) * l$row_h, w = strip_w, h = (last - first + 1L) * l$row_h,
        fill = th$parent_header_fill %or% "#D9D9D9")
    }
    l$metadata_positions <- lapply(seq_len(nann), function(j) {
      data.frame(j = j + 1L, r = seq_along(plot$rows), x = centres,
                 y = row_y[j], w = widths)
    })
    for (k in seq_len(nmetrics)) {
      for (r in seq_along(plot$rows)) l$entries[[length(l$entries) + 1L]] <-
        list(column = k, row = r, x = centres[r] - widths[r] / 2,
             y = row_y[k + nann], w = widths[r], cache_column = k + nmeta)
    }
  } else {
    axislabels <- l$labels[-seq_len(nmeta)]
    ax <- top_axes(axislabels, th$label_angle, em, measure)
    widths <- rep(max(th$cell_width, l$row_h), nmetrics)
    for (k in seq_len(nmetrics)) {
      cache <- k + nmeta
      if (l$value_w[cache] > 0) {
        mark <- if (isTRUE(l$outside_values[cache])) l$row_h * 1.23 else 0
        widths[k] <- max(widths[k], l$value_w[cache] + mark + 1.6)
      }
    }
    widths <- space_top_labels(pmax(widths, ax$slot + .7), ax)
    meta_w <- vapply(l$metadata, function(col) max(measure(col$label) + 1.6,
      if (any(!vapply(col$icons, is.null, logical(1)))) l$row_h else 0), numeric(1))
    body_left <- pad
    centres <- pad + sum(meta_w) + cumsum(widths) - widths / 2
    l$axis_x <- centres
    top <- pad + max(ax$bottom - ax$top) + .7
    section <- as.character(plot$data[[plot$section]][plot$rows])
    row_y <- numeric(length(section))
    stripe_number <- integer(length(section))
    cursor <- top
    for (name in unique(section)) {
      idx <- which(section == name)
      if (cursor > top) cursor <- cursor + l$row_h * .45
      l$bands[[length(l$bands) + 1L]] <- list(label = name, y = cursor, h = l$row_h)
      cursor <- cursor + l$row_h
      row_y[idx] <- cursor + (seq_along(idx) - .5) * l$row_h
      stripe_number[idx] <- seq_along(idx)
      cursor <- cursor + length(idx) * l$row_h
    }
    bottom <- cursor
    l$stripe_number <- stripe_number
    l$metadata_positions <- lapply(seq_len(nmeta), function(j) data.frame(j = j,
      r = seq_along(plot$rows), x = pad + sum(meta_w[seq_len(j)]) - meta_w[j] / 2,
      y = row_y, w = meta_w[j]))
    l$row_labels <- character()
    l$row_label_y <- numeric()
    l$title_box <- c(pad, max(pad, top - l$row_h), sum(meta_w), l$row_h)
    for (k in seq_len(nmetrics)) {
      for (r in seq_along(plot$rows)) l$entries[[length(l$entries) + 1L]] <-
        list(column = k, row = r, x = centres[k] - widths[k] / 2,
             y = row_y[r], w = widths[k], cache_column = k + nmeta)
    }
    # dataset bands span metadata and all metric columns
    widths <- c(meta_w, widths)
  }
  # Rotated top labels can extend left as well as right (e.g. negative angles).
  shift_x <- max(0, pad - min(centres + ax$xmin))
  if (shift_x > 0) {
    body_left <- body_left + shift_x
    centres <- centres + shift_x
    l$axis_x <- l$axis_x + shift_x
    if (length(l$row_labels)) l$row_label_x <- l$row_label_x + shift_x
    l$title_box[1] <- l$title_box[1] + shift_x
    l$entries <- lapply(l$entries, function(e) { e$x <- e$x + shift_x; e })
    l$metadata_positions <- lapply(l$metadata_positions, function(e) { e$x <- e$x + shift_x; e })
    l$strips <- lapply(l$strips, function(s) { s$x <- s$x + shift_x; s })
  }
  l$axis <- ax
  l$axis_labels <- axislabels
  l$axis_y <- top - .65 - ax$bottom
  l$display_widths <- widths
  l$body_left <- body_left
  l$table_w <- sum(widths)
  l$top <- top
  l$bottom <- bottom
  l$row_y <- row_y
  l$display_left <- body_left + c(0, cumsum(widths))
  cfg_legend <- utils::modifyList(unclass(bench_legend()), plot$legend)
  right_edge <- max(body_left + l$table_w, centres + ax$xmax)
  l$guides <- guide_layout(guide_list(l$scales, cfg_legend),
    if (cfg_legend$position == "right") Inf else right_edge - pad,
    if (cfg_legend$position == "right") 1L else cfg_legend$ncol, th$fontsize, measure, l$row_h)
  guide_w <- vapply(l$guides, function(row) {
    last <- row[[length(row)]]
    last$x + last$w
  }, numeric(1))
  l$guide_left <- pad
  l$guide_top <- bottom + em * .9
  l$w <- max(right_edge, pad + guide_w) + pad
  l$h <- if (length(l$guides)) l$guide_top + length(l$guides) * l$guide_h + pad else bottom + pad
  if (length(l$guides) && cfg_legend$position == "right") {
    l$guide_left <- right_edge + 2
    l$guide_top <- top
    l$w <- l$guide_left + max(guide_w) + pad
    l$h <- max(bottom, top + length(l$guides) * l$guide_h) + pad
  }
  if (length(l$guides) && cfg_legend$position == "top") {
    shift <- length(l$guides) * l$guide_h + em
    l$axis_y <- l$axis_y + shift
    l$top <- l$top + shift
    l$bottom <- l$bottom + shift
    l$row_y <- l$row_y + shift
    l$row_label_y <- l$row_label_y + shift
    l$title_box[2] <- l$title_box[2] + shift
    l$entries <- lapply(l$entries, function(e) { e$y <- e$y + shift; e })
    l$metadata_positions <- lapply(l$metadata_positions, function(e) { e$y <- e$y + shift; e })
    l$bands <- lapply(l$bands, function(b) { b$y <- b$y + shift; b })
    l$strips <- lapply(l$strips, function(b) { b$y <- b$y + shift; b })
    l$guide_top <- pad
    l$h <- bottom + shift + pad
  }
  l
}
