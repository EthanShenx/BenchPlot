guide_positions <- function(scale) {
  if (scale$aesthetic == "symbol") return(mapped_fraction(scale, scale$breaks))
  if (scale$aesthetic == "fill") return(mapped_fraction(scale, scale$breaks))
  n <- length(scale$breaks)
  if (n == 1L) .5 else seq(0, 1, length.out = n)
}

guide_labels <- function(scale) {
  if (scale$aesthetic == "symbol") {
    ticks <- rep("", length(scale$breaks))
    ticks[c(1, length(ticks))] <- c("Worse", "Better")
    return(ticks)
  }
  ticks <- format_value(scale$breaks, 4)
  if (scale$automatic && identical(as.double(scale$domain), c(0, 1))) {
    if (scale$aesthetic == "size" && is.null(scale$symbol_threshold)) {
      ticks <- rep("", length(ticks))
      ticks[c(1, length(ticks))] <- c("0", if (scale$variable == "normalized") "100%" else "1")
    } else ticks <- ifelse(scale$breaks == 0, "0", sprintf("%.1f", scale$breaks))
  }
  if (scale$aesthetic == "size" && !is.null(scale$symbol_threshold)) {
    ticks <- vapply(scale$breaks, format_value, character(1), digits = 4)
  }
  ticks
}

draw_guides <- function(l, rect, label, circle, rule) {
  em <- l$th$fontsize * 25.4 / 72
  for (r in seq_along(l$guides)) {
    top <- l$guide_top + (r - 1) * l$guide_h
    base <- top + em + l$key_gap + l$key_h
    for (box in l$guides[[r]]) {
      s <- box$scale
      left <- l$guide_left + box$x
      label(s$title, left + box$w / 2, top + em / 2)
      x <- left + box$inset
      w <- box$w - 2 * box$inset
      xx <- x + guide_positions(s) * w
      frac <- mapped_fraction(s, s$breaks)
      if (s$aesthetic == "fill") {
        colours <- if (diff(s$domain) == 0) mapped_colour(s, s$domain[1]) else s$palette
        h <- min(l$key_h, em * 1.04)
        if (length(colours) > 1L && (!s$explicit_mapping || s$mapping == "continuous") &&
            "LinearGradient" %in% grDevices::dev.capabilities()$patterns) {
          ramp <- grid::linearGradient(colours, x1 = 0, x2 = 1, y1 = .5, y2 = .5)
          rect(x, base - h, w, h, ramp)
        } else {
          if (s$mapping == "continuous" && length(colours) > 1L) {
            colours <- grDevices::colorRampPalette(colours)(128)
          }
          n <- length(colours)
          edges <- seq(0, 1, length.out = n + 1L)
          if (s$explicit_mapping && s$mapping == "discrete" && n > 1L) {
            edges <- c(0, (seq_len(n - 1L) - .5) / (n - 1L), 1)
          }
          for (i in seq_along(colours)) {
            rect(x + edges[i] * w, base - h, diff(edges)[i] * w, h, colours[i])
          }
        }
        rect(x, base - h, w, h, NA, l$th$ink)
        for (tick in xx) rule(tick, base, tick, base + .6)
      } else if (s$aesthetic == "symbol") {
        for (i in seq_along(frac)) {
          draw_symbol(xx[i], base - l$row_h * .46, frac[i], mapped_colour(s, s$breaks[i]),
                      s$symbol_threshold, l$row_h * .78, rect,
                      function(x, y, area, fill) circle(x, y, area * .78^2, fill), l$th$ink)
        }
      } else if (s$aesthetic == "size") {
        area <- mapped_area(s, s$breaks)
        for (i in seq_along(area)) {
          radius <- l$row_h * .46 * sqrt(area[i])
          if (identical(s$glyph, "square")) {
            side <- l$row_h * .92 * sqrt(area[i])
            if (side > 0) rect(xx[i] - side / 2, base - side, side, side, l$th$background, l$th$ink)
          } else if (!is.null(s$symbol_threshold)) {
            draw_symbol(xx[i], base - l$row_h * .46, area[i], l$th$background,
                        s$symbol_threshold, l$row_h, rect, circle, l$th$ink)
          } else circle(xx[i], base - radius, area[i], l$th$background)
        }
      } else {
        for (i in seq_along(frac)) {
          draw_bar(s, s$breaks[i], xx[i] - 1.8, base - em * .7, 3.6, em * .7,
                   l$th$line, l$th$ink, rect, rule)
        }
      }
      ticks <- guide_labels(s)
      for (i in which(nzchar(ticks))) label(ticks[i], xx[i], base + em * .68, .85)
    }
  }
}

# Match the renderer, including the visible zero floor of adaptive symbols.
guide_glyph_widths <- function(scale, row_h) {
  area <- mapped_area(scale, scale$breaks)
  if (scale$aesthetic == "symbol") {
    symbol_dimensions(area, scale$symbol_threshold, row_h * .78)$side
  } else if (scale$aesthetic == "size") {
    if (!is.null(scale$symbol_threshold)) symbol_dimensions(area, scale$symbol_threshold, row_h)$side
    else row_h * .92 * sqrt(area)
  } else rep(0, length(area))
}
