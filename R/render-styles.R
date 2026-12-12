# Alternate arrangements share scoring, scale training, label/icon caches,
# bar breaks and guide rendering with the original table engine.
draw_style <- function(plot, l, zoom) {
  th <- l$th
  shapes <- list()
  add <- function(g) shapes[[length(shapes) + 1L]] <<- g
  mm <- function(x) grid::unit(x * zoom, "mm")
  panels <- !is.null(l$panels)
  rect <- function(x, y, w, h, fill, col = NA, radius = 0) {
    args <- list(x = native(x + w / 2), y = native(y + h / 2), width = mm(w), height = mm(h),
      gp = grid::gpar(fill = fill, col = col, lwd = .38 * zoom))
    if (radius > 0) {
      args$r <- mm(min(radius, w / 2, h / 2))
      add(do.call(grid::roundrectGrob, args))
    } else add(do.call(grid::rectGrob, args))
  }
  label <- function(value, x, y, size = 1, face = "plain", just = "centre", rot = 0, col = th$ink) {
    add(grid::textGrob(value, native(x), native(y), just = just, rot = rot,
      gp = grid::gpar(fontfamily = th$family, fontface = face, fontsize = th$fontsize * size * zoom, col = col)))
  }
  rule <- function(x1, y1, x2, y2, lty = "solid", col = th$line, lwd = .42) {
    add(grid::segmentsGrob(native(x1), native(y1), native(x2), native(y2),
      gp = grid::gpar(col = col, lwd = lwd * zoom, lty = lty)))
  }
  circle <- function(x, y, area, fill) {
    if (area > 0) add(grid::circleGrob(native(x), native(y), mm(l$row_h * .46 * sqrt(area)),
      gp = grid::gpar(fill = fill, col = th$ink, lwd = .4 * zoom)))
  }
  icon <- function(pixels, x, y, width) {
    h <- dim(pixels)[1]
    w <- dim(pixels)[2]
    extent <- min(width - .4, l$row_h * .86)
    add(grid::rasterGrob(pixels, native(x), native(y), width = mm(extent * min(1, w / h)),
      height = mm(extent * min(1, h / w)), interpolate = TRUE))
  }
  rect(0, 0, l$w, l$h, th$background)
  if (th$stripe) {
    idx <- if (l$type == "matrix") seq_along(l$row_y) else l$stripe_number
    for (r in which(idx %% 2L == 1L)) rect(l$body_left, l$row_y[r] - l$row_h / 2,
      l$table_w, l$row_h, th$stripe_fill)
  }
  for (band in l$bands) {
    fill <- l$style$section_fill
    rect(l$body_left, band$y, l$table_w, band$h, fill,
      radius = th$header_radius %or% 0)
    label(band$label, l$body_left + l$table_w / 2, band$y + band$h / 2, col = contrast_ink(fill))
  }
  for (heading in l$group_headers) {
    fill <- heading$fill
    if (!is.null(fill)) rect(heading$x + .08, heading$y, heading$w - .16,
      heading$h - .22, fill, radius = th$header_radius %or% 0)
    label(heading$label, heading$x + heading$w / 2, heading$y + heading$h / 2,
      col = if (is.null(fill)) th$ink else contrast_ink(fill))
  }
  for (section in l$side_labels) label(section$label, l$side_x, section$y, col = section$col)
  if (!is.null(l$section_heading)) label(l$section_heading, l$side_x, l$top - l$row_h / 2)
  for (strip in l$strips) rect(strip$x, strip$y, strip$w, strip$h, strip$fill)
  if (!panels && !is.null(l[["title"]])) {
    box <- l$title_box
    fill <- th$method_header_fill %or% if (th$header_style == "dark") "#252525" else "#D9D9D9"
    rect(box[1], box[2], box[3], box[4], fill, radius = th$header_radius %or% 0)
    label(l[["title"]], box[1] + box[3] / 2, box[2] + box[4] / 2, col = contrast_ink(fill))
  }
  for (i in seq_along(l$axis_labels)) label(l$axis_labels[i], l$axis_x[i], l$axis_y[i],
    just = c(l$axis$just[i], .5), rot = (l$axis_angles[i] %or% th$label_angle) %% 360)
  for (i in seq_along(l$row_labels)) label(l$row_labels[i], l$row_label_x,
    l$row_label_y[i], just = "right")
  for (y in l$section_rules) rule(l$side_x, y, l$body_left + l$table_w, y)
  if (length(l$group_headers)) rule(l$body_left, l$top, l$body_left + l$table_w, l$top)
  for (x in l$group_rules) rule(x, l$top, x, l$bottom, l$style$group_rules)
  for (pos in l$metadata_positions) for (i in seq_len(nrow(pos))) {
    j <- pos$j[i]
    r <- pos$r[i]
    column <- l$metadata[[j]]
    if (!is.null(column$icons[[r]])) icon(column$icons[[r]], pos$x[i], pos$y[i], pos$w[i]) else {
      binary <- isTRUE(plot$annotation_styles[[l$meta[j]]]$binary)
      method_panel <- panels && j == 1L
      centred <- l$type == "matrix" || binary
      x <- if (method_panel) pos$x[i] + pos$w[i] / 2 - .75 else
        if (centred) pos$x[i] else pos$x[i] - pos$w[i] / 2 + .75
      label(column$label[r], x, pos$y[i],
        just = if (method_panel) "right" else if (centred) "centre" else "left", col = column$ink[r])
    }
  }
  for (entry in l$entries) {
    index <- entry$row + (entry$column - 1L) * length(plot$rows)
    cell <- l$cells[index, , drop = FALSE]
    g <- plot$groups[[cell$group]]
    panel <- if (panels) l$panels[[entry$column]]
    geom <- if (panels) panel$geom else g$geoms[[match(cell$metric, g$metrics)]]
    scales <- l$scales[[g$name]]
    x0 <- entry$x
    y <- entry$y
    w <- entry$w
    k <- entry$cache_column
    raw_cx <- x0 + w / 2
    if (geom$type == "icon") {
      pixels <- l$icon_columns[[k]][[entry$row]]
      if (is.null(pixels)) label(th$na_label, raw_cx, y, .85, col = th$na_colour %or% th$ink)
      else icon(pixels, raw_cx, y, w)
      next
    }
    if (geom$type == "text") {
      column <- l$text_columns[[k]]
      label(column$label[entry$row], raw_cx, y,
        size = if (column$missing[entry$row]) .85 else 1, col = column$ink[entry$row])
      next
    }
    if (is.na(cell$raw)) {
      leading <- panels && geom$type == "bar"
      label(th$na_label, if (leading) x0 + .6 else raw_cx, y, .85,
        just = if (leading) "left" else "centre", col = th$na_colour %or% th$ink)
      next
    }
    fill <- if ("fill" %in% geom$channels) mapped_colour(scales$fill, cell[[scales$fill$variable]]) else NA
    area <- if ("size" %in% geom$channels) {
      mapped_area(scales$size, cell[[scales$size$field %or% scales$size$variable]])
    } else NA_real_
    length <- if ("length" %in% geom$channels) mapped_fraction(scales$length, cell[[scales$length$variable]]) else NA_real_
    label_space <- if (isTRUE(l$outside_values[k])) l$value_w[k] + .8 else 0
    cx <- x0 + (w - label_space) / 2
    switch(geom$type,
      square = {
        side <- min(l$row_h * .92, w - label_space - .3) * sqrt(area)
        if (is.na(side)) label(th$na_label, raw_cx, y, .85, col = th$na_colour %or% th$ink)
        else if (side > 0) rect(cx - side / 2, y - side / 2, side, side, fill)
      },
      symbol = draw_symbol(cx, y, area, fill, geom$threshold, l$row_h, rect, circle, th$ink),
      bubble = draw_ranked_bubble(cell$rank, geom, area, fill, cx, y, circle, label),
      dot = {
        add(grid::circleGrob(native(cx), native(y), mm(l$dot_diameter / 2),
          gp = grid::gpar(fill = fill, col = NA)))
        if (geom$labels) label(cell_values(cell$raw, geom, th), cx, y, .86, col = contrast_ink(fill))
      },
      heatmap = rect(x0 + .12, y - l$row_h * .46, w - .24, l$row_h * .92, fill, th$ink),
      bar = {
        track <- w - .24 - label_space
        default_height <- if (l$type == "dotgrid") .52 else if (panels) .72 else .92
        bar_h <- l$row_h * (geom$height %or% default_height)
        draw_bar(scales$length, cell[[scales$length$variable]], x0 + .12, y - bar_h / 2,
          track, bar_h, fill, if (panels) NA else th$ink, rect, rule, geom$radius %or% 0)
      },
      rank = draw_rank(cell$rank, geom, fill, cx, y, l, k, rect, label),
      badge = draw_badge(cell, geom, fill, cx, y, l, k, rect, label),
      distribution = draw_distribution(panel$marks[[entry$row]], panel, cell, geom,
        fill, y, l, zoom, add, mm, rect, rule),
      custom = {
        value <- c(as.list(cell), list(fill = fill, area = area, length = length, theme = th))
        glyph <- geom$draw(value)
        if (!grid::is.grob(glyph)) abort("Custom draw must return a grid grob.")
        vp <- grid::viewport(x = native(cx), y = native(y), width = mm(w), height = mm(l$row_h),
          clip = "on", gp = grid::gpar(fontsize = th$fontsize * zoom, fontfamily = th$family))
        add(grid::grobTree(glyph, vp = vp))
      })
    if (geom$labels && geom$type != "dot" && !(geom$type == "square" && is.na(area))) {
      inside <- FALSE
      value <- cell_values(cell$raw, geom, th)
      if (geom$type == "bar" && identical(geom$label_position, "inside")) {
        parts <- bar_parts(scales$length, cell[[scales$length$variable]])
        spans <- c(parts$left, parts$right %or% 0)
        segment <- which.max(spans)
        if (track * spans[segment] >= l$value_w[k] + 1.2) {
          start <- if (segment == 1) 0 else parts$left + parts$gap
          if (l$type == "dotgrid") {
            label(value, x0 + .12 + track * (start + spans[segment]) - .6, y, .86,
              just = "right", col = contrast_ink(fill))
          } else label(value, x0 + .12 + track * (start + spans[segment] / 2), y, col = contrast_ink(fill))
          inside <- TRUE
        }
      }
      if (!inside) label(value, x0 + w - .4, y,
        size = if (l$type == "dotgrid" && geom$type == "bar") .86 else 1, just = "right")
    }
  }
  if (panels) draw_panel_axes(l, label, rect, rule)
  else if (th$border || (l$type == "matrix" && is.null(plot$theme$border))) rect(l$body_left, l$top, l$table_w,
    l$bottom - l$top, NA, th$line)
  if (th$separators && l$type == "matrix") {
    nann <- length(plot$annotations)
    for (end in utils::head(l$ends - length(l$meta) + nann, -1L)) {
      y <- l$top + end * l$row_h
      rule(l$body_left, y, l$body_left + l$table_w, y)
    }
  }
  draw_guides(l, rect, label, circle, rule)
  shapes
}
