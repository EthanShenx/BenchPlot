method_fill <- function(geom, method, fill, theme) {
  if (is.null(geom$colours)) return(fill)
  colour <- unname(geom$colours[method])
  if (is.na(colour)) theme$line else colour
}

draw_badge <- function(cell, geom, fill, x, y, l, k, rect, label) {
  fill <- method_fill(geom, cell$method, fill, l$th)
  w <- l$value_w[k] + 1.6
  h <- l$row_h * .86
  rect(x - w / 2, y - h / 2, w, h, fill, l$th$line, radius = .65)
  label(cell_values(cell$raw, geom, l$th), x, y, col = contrast_ink(fill))
}

draw_distribution <- function(mark, panel, cell, geom, fill, y, l, zoom, add, mm, rect, rule) {
  x <- function(fraction) panel$x + fraction * panel$track
  h <- l$row_h
  fill <- method_fill(geom, cell$method, fill, l$th)
  if (l$type == "boxplot") {
    whiskers <- x(mark$whiskers)
    middle <- x(mark$middle)
    rule(whiskers[1], y, whiskers[2], y, col = l$th$ink)
    rule(whiskers, y - h * .13, whiskers, y + h * .13, col = l$th$ink)
    if (middle[1] < middle[3]) {
      rect(middle[1], y - h * .26, middle[3] - middle[1], h * .52,
        grDevices::adjustcolor(fill, alpha.f = .64), l$th$ink)
    }
    rule(middle[2], y - h * .26, middle[2], y + h * .26, col = l$th$ink)
    jitter <- c(0, -.15, .15, -.09, .09, -.2, .2)
    add(grid::circleGrob(native(x(mark$x)), native(y + h * rep_len(jitter, length(mark$x))),
      mm(h * .135), gp = grid::gpar(fill = fill, col = l$th$ink, lwd = .48 * zoom)))
  } else {
    base <- y + .26 * h
    if (is.null(mark$height)) {
      rule(x(mark$median), base - .49 * h, x(mark$median), base, col = fill, lwd = 1.1)
    } else {
      ridge_x <- x(mark$x)
      ridge_y <- base - mark$height * .72 * h
      add(grid::polygonGrob(native(c(ridge_x[1], ridge_x, utils::tail(ridge_x, 1L))),
        native(c(base, ridge_y, base)), gp = grid::gpar(fill = fill, col = NA)))
      median_y <- stats::approx(mark$x, ridge_y, xout = mark$median, rule = 2)$y
      rule(x(mark$median), median_y, x(mark$median), base, col = l$th$background, lwd = .95)
    }
  }
}

draw_panel_axes <- function(l, label, rect, rule) {
  th <- l$th
  box <- l$type == "boxplot"
  dotgrid <- l$type == "dotgrid"
  nmeta <- length(l$meta)
  header <- function(first, last, y, value, fill) {
    a <- l$panels[[first]]$left
    b <- l$panels[[last]]
    w <- b$left + b$width - a
    if (!is.null(fill)) rect(a, y, w, l$hh - .24, fill, radius = th$header_radius %or% 0)
    label(value, a + w / 2, y + l$hh / 2, col = if (is.null(fill)) th$ink else contrast_ink(fill))
  }
  header_top <- l$pad + l$header_shift
  for (span in l$spans) {
    header(l$starts[span$first] - nmeta, l$ends[span$last] - nmeta,
      header_top + (span$level - 1L) * l$hh, span$label, th$parent_header_fill)
  }
  for (i in which(!is.na(l$group_header_levels))) {
    group <- l$groups[[i]]
    fill <- group$header_fill %or% th$group_header_fill
    if (is.null(fill) && th$header_style == "dark") fill <- "#252525"
    header(l$starts[i] - nmeta, l$ends[i] - nmeta, header_top + l$group_header_levels[i] * l$hh,
      group$name, fill)
  }
  for (j in which(nzchar(l$meta_headers))) {
    y <- l$meta_header_y
    fill <- th$method_header_fill
    if (!is.null(fill)) rect(l$meta_x[j] - l$meta_w[j] / 2, y - l$hh / 2, l$meta_w[j], l$hh,
      fill, radius = th$header_radius %or% 0)
    label(l$meta_headers[j], l$meta_x[j], y, col = if (is.null(fill)) th$ink else contrast_ink(fill))
  }
  if (box && th$separators) {
    x <- l$meta_x[nmeta] + l$meta_w[nmeta] / 2 + .45
    rule(x, l$top, x, l$bottom, lty = "dashed")
  }
  if (dotgrid) {
    left <- l$panels[[1L]]$left
    right <- l$body_left + l$table_w
    if (th$border) rect(left, l$top, right - left, l$bottom - l$top, NA, th$line)
    else rule(left, c(l$top, l$bottom), right, c(l$top, l$bottom))
    if (!is.null(l$summary_left)) rule(l$summary_left, l$top, l$summary_left, l$bottom)
    if (th$separators && length(l$row_y) > 1L) {
      boundaries <- l$row_y[-1L] - l$row_h / 2
      rule(left, boundaries, l$summary_left %or% right, boundaries, lty = "dashed")
    }
  }
  for (panel in l$panels) {
    if (!dotgrid && th$border) rect(panel$left, l$top, panel$width, l$bottom - l$top, NA, th$line)
    if (!length(panel$ticks)) next
    if (box) rule(panel$x, l$top, panel$x, l$bottom)
    rule(panel$x, l$bottom, panel$x + panel$track, l$bottom)
    positions <- panel$x + panel$positions * panel$track
    rule(positions, l$bottom, positions, l$bottom + .62)
    last_edge <- -Inf
    for (i in seq_along(positions)) {
      half <- panel$tick_space[i] / 2
      if (positions[i] - half <= last_edge + .3) next
      label(panel$tick_labels[i], positions[i], l$bottom + if (box) 1.03 else 1.0, .82,
        just = if (box) c(.5, 1) else c(1, .5), rot = l$tick_angle)
      last_edge <- positions[i] + half
    }
  }
}
