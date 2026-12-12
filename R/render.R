#' Build an editable grid plot
#' @param plot A composed benchmark specification.
#' @return A grid grob. Draw it with grid::grid.draw(), use print(plot) for a
#'   new page, or use [bench_save()] for a file. The plot fits the viewport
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
  if (!is.null(l$type)) return(draw_style(plot, l, zoom))
  th <- l$th
  # The parent viewport has a descending y scale; dimensions stay positive in mm.
  mm <- function(x) grid::unit(x * zoom, "mm")
  shapes <- list()
  add <- function(g) shapes[[length(shapes) + 1L]] <<- g
  rect <- function(x, y, w, h, fill, col = NA, radius = 0) {
    args <- list(x = native(x + w / 2), y = native(y + h / 2),
                 width = mm(w), height = mm(h),
                 gp = grid::gpar(fill = fill, col = col, lwd = .38 * zoom))
    radius <- min(radius, w / 2, h / 2)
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
  rule <- function(x1, y1, x2, y2, lty = "solid") {
    add(grid::segmentsGrob(native(x1), native(y1), native(x2), native(y2),
                           gp = grid::gpar(col = th$line, lwd = .42 * zoom, lty = lty)))
  }
  circle <- function(x, y, area, fill) {
    if (area > 0) {
      add(grid::circleGrob(native(x), native(y), mm(l$row_h * .46 * sqrt(area)),
                           gp = grid::gpar(fill = fill, col = th$ink, lwd = .40 * zoom)))
    }
  }
  icon <- function(pixels, x, y, width) {
    h <- dim(pixels)[1]
    w <- dim(pixels)[2]
    extent <- min(width - .4, l$row_h * .86)
    add(grid::rasterGrob(pixels, native(x), native(y),
                        width = mm(extent * min(1, w / h)),
                        height = mm(extent * min(1, h / w)), interpolate = TRUE))
  }
  header <- function(first, last, level, title, fill = "#D9D9D9",
                     dark_fill = "#252525", override = NULL) {
    x <- l$left[first]
    w <- l$left[last + 1L] - x
    y <- l$pad + l$header_shift + level * l$hh
    text_colour <- th$ink
    if (!is.null(override)) {
      fill <- override
      text_colour <- contrast_ink(fill)
    } else if (th$header_style == "dark") {
      fill <- dark_fill
      text_colour <- "white"
    }
    rect(x + .08, y, w - .16, l$hh - .22, fill, th$line,
         radius = th$header_radius %or% if (th$rounded_headers) (l$hh - .22) / 2 else 0)
    label(title, x + w / 2, y + (l$hh - .22) / 2,
          col = text_colour)
  }
  rect(0, 0, l$w, l$h, th$background)
  for (s in l$spans) header(l$starts[s$first], l$ends[s$last], s$level - 1, s$label,
                            override = th$parent_header_fill)
  header(1, length(l$meta), l$depth, th$method_header, override = th$method_header_fill)
  for (i in seq_along(l$groups)) {
    g <- l$groups[[i]]
    pal <- l$scales[[g$name]]$fill$palette %or% palette_for(g$palette)
    fill <- pal[max(1, ceiling(length(pal) * .75))]
    dark_fill <- pal[which.min(colSums(grDevices::col2rgb(pal)))]
    if (contrast_ink(dark_fill) == "black") dark_fill <- "#252525"
    header(l$starts[i], l$ends[i], l$depth, g$name, fill, dark_fill,
           override = g$header_fill %or% th$group_header_fill)
  }
  for (j in seq_along(l$labels)) {
    label(l$labels[j], l$left[j] + l$widths[j] / 2, l$label_y + l$label_offset[j],
          just = c(l$label_just[j], .5), rot = th$label_angle %% 360)
  }
  for (r in seq_along(plot$rows)) {
    y <- l$top + (r - 1) * l$row_h
    if (th$stripe && r %% 2 == 1) rect(l$left[1], y, l$table_w, l$row_h, th$stripe_fill)
    for (j in seq_along(l$meta)) {
      column <- l$metadata[[j]]
      if (!is.null(column$icons[[r]])) {
        icon(column$icons[[r]], l$left[j] + l$widths[j] / 2, y + l$row_h / 2, l$widths[j])
        next
      }
      binary <- isTRUE(plot$annotation_styles[[l$meta[j]]]$binary)
      x <- l$left[j] + if (binary) l$widths[j] / 2 else .75
      label(column$label[r], x, y + l$row_h / 2,
            just = if (binary) "centre" else "left", col = column$ink[r])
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
        field <- scales[[a]]$field %or% scales[[a]]$variable
        map <- if (a == "size") mapped_area else mapped_fraction
        if (length(drawn)) cells[[key]][drawn] <- map(scales[[a]], cells[[field]][drawn])
      }
      x0 <- l$left[k]
      w <- l$widths[k]
      label_space <- if (isTRUE(l$outside_values[k])) l$value_w[k] + .8 else 0
      values <- if (geom$labels) cell_values(cells$raw, geom, th)
      for (r in seq_len(nrow(cells))) {
        y <- l$top + (r - .5) * l$row_h
        cx <- x0 + (w - label_space) / 2
        if (geom$type == "icon") {
          pixels <- l$icon_columns[[k]][[r]]
          if (is.null(pixels)) label(th$na_label, x0 + w / 2, y, .85, col = th$na_colour %or% th$ink)
          else icon(pixels, x0 + w / 2, y, w)
          next
        }
        if (geom$type == "text") {
          column <- l$text_columns[[k]]
          label(column$label[r], cx, y, size = if (column$missing[r]) .85 else 1,
                col = column$ink[r])
          next
        }
        if (is.na(cells$raw[r]) || (geom$type == "square" && is.na(cells$area[r]))) {
          label(th$na_label, x0 + w / 2, y, .85, col = th$na_colour %or% th$ink)
          next
        }
        switch(geom$type,
          bar = {
            track <- w - .24 - label_space
            bar_h <- l$row_h * (geom$height %or% .92)
            draw_bar(scales$length, cells[[scales$length$variable]][r], x0 + .12, y - bar_h / 2,
                     track, bar_h, cells$fill[r], th$ink, rect, rule, geom$radius %or% 0)
          },
          bubble = draw_ranked_bubble(cells$rank[r], geom, cells$area[r], cells$fill[r],
                                     cx, y, circle, label),
          square = {
            side <- l$row_h * .92 * sqrt(cells$area[r])
            if (side > 0) rect(cx - side / 2, y - side / 2, side, side, cells$fill[r])
          },
          symbol = draw_symbol(cx, y, cells$area[r], cells$fill[r], geom$threshold,
                               l$row_h, rect, circle, th$ink),
          heatmap = rect(x0 + .12, y - l$row_h * .46, w - .24, l$row_h * .92,
                         cells$fill[r], th$ink),
          rank = draw_rank(cells$rank[r], geom, cells$fill[r], cx, y, l, k, rect, label),
          badge = draw_badge(cells[r, ], geom, cells$fill[r], cx, y, l, k, rect, label),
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
        if (geom$labels) {
          inside <- FALSE
          if (geom$type == "bar" && identical(geom$label_position, "inside")) {
            parts <- bar_parts(scales$length, cells[[scales$length$variable]][r])
            spans <- c(parts$left, parts$right %or% 0)
            segment <- which.max(spans)
            if (track * spans[segment] >= l$value_w[k] + 1.2) {
              start <- if (segment == 1) 0 else parts$left + parts$gap
              label(values[r], x0 + .12 + track * (start + spans[segment] / 2), y,
                    col = contrast_ink(cells$fill[r]))
              inside <- TRUE
            }
          }
          if (!inside) label(values[r], x0 + w - .4, y, just = "right")
        }
      }
    }
  }
  if (th$separators) {
    for (i in seq_along(l$groups)) {
      k <- l$starts[i]
      rule(l$left[k], l$top, l$left[k], l$bottom)
      geoms <- l$groups[[i]]$geoms
      if (length(geoms) > 1 && geoms[[1]]$type == "bar" && geoms[[2]]$type != "bar") {
        rule(l$left[k + 1], l$top, l$left[k + 1], l$bottom, "dashed")
      }
    }
  }
  if (th$border) rect(l$left[1], l$top, l$table_w, l$bottom - l$top, NA, th$line)
  draw_guides(l, rect, label, circle, rule)
  shapes
}

draw_ranked_bubble <- function(rank, geom, area, fill, x, y, circle, label) {
  circle(x, y, area, fill)
  if (!is.null(geom$rank_labels) && rank <= geom$rank_labels && area > 0) {
    value <- format_value(rank, 4)
    label(value, x, y, size = min(.85, 1.3 * sqrt(area) / max(1, nchar(value) / 1.4)),
          col = contrast_ink(fill))
  }
}

draw_rank <- function(rank, geom, fill, x, y, l, column, rect, label) {
  value <- format_value(rank, l$th$digits)
  if (!isTRUE(geom$boxed)) {
    label(value, x, y)
    return(invisible(NULL))
  }
  side <- l$row_h * .78
  rect(x - side / 2, y - side / 2, side, side, fill, l$th$ink)
  label(value, x, y, size = min(.85, side / (l$value_w[column] + .8)), col = contrast_ink(fill))
}
