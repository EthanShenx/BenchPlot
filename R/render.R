#' Build an editable grid table
#' @param plot A composed benchmark specification.
#' @return A grid grob. Draw it with grid::grid.draw(), use print(plot) for a
#'   new page, or use [bench_save()] for a file. The table fits the viewport
#'   proportionally. Use bench_save's automatic dimensions for nominal font sizes.
#' @examples
#' p <- benchplot(data.frame(id = 1:3, accuracy = c(.8, .9, .7)), "id") +
#'   bench_group("Quality", "accuracy", bounds = list(accuracy = c(0, 1)))
#' grid::grid.draw(bench_grob(p))
#' @export
bench_grob <- function(plot) {
  grid::gTree(layout_spec = build_layout(plot), plot_spec = plot,
              name = "benchmark", cl = "bench_canvas")
}

#' @export
print.benchplot <- function(x, ...) {
  grob <- bench_grob(x)
  grid::grid.newpage()
  grid::grid.draw(grob)
  invisible(x)
}

#' @importFrom grid makeContent
#' @export
makeContent.bench_canvas <- function(x) {
  l <- x$layout_spec
  available <- grid::unit(1, "npc")
  zoom <- min(grid::convertWidth(available, "mm", valueOnly = TRUE) / l$w,
              grid::convertHeight(available, "mm", valueOnly = TRUE) / l$h)
  vp <- grid::viewport(width = grid::unit(l$w * zoom, "mm"),
                       height = grid::unit(l$h * zoom, "mm"),
                       xscale = c(0, l$w), yscale = c(l$h, 0))
  shapes <- draw_table(x$plot_spec, l, zoom)
  content <- grid::gTree(name = "table", vp = vp, children = do.call(grid::gList, shapes))
  grid::setChildren(x, grid::gList(content))
}

native <- function(x) grid::unit(x, "native")

draw_table <- function(plot, l, zoom) {
  th <- l$th
  # The parent viewport has a descending y scale; dimensions stay positive in mm.
  mm <- function(x) grid::unit(x * zoom, "mm")
  shapes <- list()
  add <- function(g) shapes[[length(shapes) + 1L]] <<- g
  rect <- function(x, y, w, h, fill, col = NA, radius = 0) {
    args <- list(x = native(x + w / 2), y = native(y + h / 2),
                 width = mm(w), height = mm(h),
                 gp = grid::gpar(fill = fill, col = col, lwd = .65 * zoom))
    if (radius > 0) {
      args$r <- mm(radius)
      add(do.call(grid::roundrectGrob, args))
    } else add(do.call(grid::rectGrob, args))
  }
  label <- function(value, x, y, size = 1, face = "plain", just = "centre",
                    rot = 0, col = th$ink) {
    add(grid::textGrob(value, native(x), native(y), just = just, rot = rot,
                       gp = grid::gpar(fontfamily = th$family, fontface = face,
                                      fontsize = th$fontsize * size * zoom, col = col)))
  }
  rule <- function(x1, y1, x2, y2) {
    add(grid::segmentsGrob(native(x1), native(y1), native(x2), native(y2),
                           gp = grid::gpar(col = th$line, lwd = .7 * zoom)))
  }
  circle <- function(x, y, area, fill) {
    if (area > 0) {
      add(grid::circleGrob(native(x), native(y), mm(l$row_h * .32 * sqrt(area)),
                           gp = grid::gpar(fill = fill, col = th$ink, lwd = .55 * zoom)))
    }
  }
  header <- function(first, last, level, title, fill) {
    x <- l$left[first]
    w <- l$left[last + 1L] - x
    y <- l$pad + level * l$hh
    rect(x + .35, y + .5, w - .7, l$hh - 1, fill, radius = if (th$rounded_headers) 2 else 0)
    label(title, x + w / 2, y + l$hh / 2, .95, "bold")
  }
  rect(0, 0, l$w, l$h, th$background)
  for (s in l$spans) header(l$starts[s$first], l$ends[s$last], s$level - 1, s$label, th$stripe_fill)
  for (i in seq_along(l$groups)) {
    g <- l$groups[[i]]
    pal <- l$scales[[g$name]]$fill$palette %or% palette_for(g$palette, "normalized")
    mid <- grDevices::colorRampPalette(pal)(3)[2]
    fill <- grDevices::colorRampPalette(c(th$background, mid))(5)[3]
    header(l$starts[i], l$ends[i], l$depth, g$name, fill)
  }
  cy <- l$top - l$label_h / 2
  for (j in seq_along(l$meta)) label(l$meta[j], l$left[j] + 2, cy, .9, "bold", "left")
  for (j in seq_along(l$labels)) {
    k <- length(l$meta) + j
    label(l$labels[j], l$left[k] + l$widths[k] / 2, cy, .9, rot = th$label_angle)
  }
  for (r in seq_along(plot$rows)) {
    y <- l$top + (r - 1) * l$row_h
    if (th$stripe && r %% 2 == 1) rect(l$pad, y, l$table_w, l$row_h, th$stripe_fill)
    for (j in seq_along(l$meta)) {
      value <- plot$data[[l$meta[j]]][plot$rows[r]]
      label(if (is.na(value)) th$na_label else as.character(value),
            l$left[j] + 2, y + l$row_h / 2, just = "left")
    }
  }
  for (i in seq_along(l$groups)) {
    g <- l$groups[[i]]
    scales <- l$scales[[g$name]]
    for (j in seq_along(g$metrics)) {
      k <- l$starts[i] + j - 1L
      column <- k - length(l$meta)
      geom <- g$geoms[[j]]
      cells <- l$cells[l$cells$column == column, , drop = FALSE]
      drawn <- which(!is.na(cells$raw))
      cells$fill <- rep(NA_character_, nrow(cells))
      cells$area <- cells$length <- NA_real_
      if ("fill" %in% geom$channels && length(drawn)) {
        cells$fill[drawn] <- mapped_colour(scales$fill, cells[[scales$fill$variable]][drawn])
      }
      for (a in intersect(c("size", "length"), geom$channels)) {
        key <- if (a == "size") "area" else "length"
        if (length(drawn)) cells[[key]][drawn] <- mapped_fraction(scales[[a]], cells[[scales[[a]]$variable]][drawn])
      }
      x0 <- l$left[k]
      w <- l$widths[k]
      label_space <- if (geom$labels) text_width(format_value(cells$raw, th$digits), th$fontsize) + 3 else 0
      for (r in seq_len(nrow(cells))) {
        y <- l$top + (r - .5) * l$row_h
        cx <- x0 + (w - label_space) / 2
        if (is.na(cells$raw[r])) {
          label(th$na_label, x0 + w / 2, y, .85)
          next
        }
        value <- format_value(cells$raw[r], th$digits)
        switch(geom$type,
          bar = {
            track <- w - 4 - label_space
            rect(x0 + 2, y - l$row_h * .2, track, l$row_h * .4, th$background, th$line)
            if (cells$length[r] > 0) rect(x0 + 2, y - l$row_h * .2, track * cells$length[r],
                                          l$row_h * .4, cells$fill[r], th$ink)
          },
          bubble = circle(cx, y, cells$area[r], cells$fill[r]),
          heatmap = rect(x0 + 1, y - l$row_h * .38, w - 2, l$row_h * .76, cells$fill[r]),
          text = label(value, cx, y),
          rank = label(format_value(cells$rank[r], th$digits), cx, y),
          custom = {
            cell <- as.list(cells[r, , drop = FALSE])
            cell$theme <- th
            glyph <- geom$draw(cell)
            if (!grid::is.grob(glyph)) abort("Custom draw must return a grid grob.")
            vp <- grid::viewport(x = native(cx), y = native(y), width = mm(w),
                                 height = mm(l$row_h), clip = "on",
                                 gp = grid::gpar(fontsize = th$fontsize * zoom, fontfamily = th$family))
            add(grid::grobTree(glyph, vp = vp))
          })
        if (geom$labels) label(value, x0 + w - 1.5, y, .92, just = "right")
      }
    }
  }
  if (th$separators) for (k in l$starts) rule(l$left[k], l$top, l$left[k], l$bottom)
  rule(l$pad, l$top, l$pad + l$table_w, l$top)
  rule(l$pad, l$bottom, l$pad + l$table_w, l$bottom)
  if (th$border) rect(l$pad, l$top, l$table_w, l$bottom - l$top, NA, th$line)
  draw_guides(l, rect, label, circle, rule)
  shapes
}
