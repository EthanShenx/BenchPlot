draw_guides <- function(layout, rect, label, circle, rule) {
  for (r in seq_along(layout$guides)) {
    y <- layout$bottom + 3 + (r - 1) * layout$guide_h
    for (box in layout$guides[[r]]) {
      s <- box$scale
      left <- layout$pad + box$x
      label(s$title, left, y + 2, .86, "bold", "left")
      ticks <- format_value(s$breaks, 4)
      inset <- max(3, text_width(ticks, layout$th$fontsize * .78) / 2 + .5)
      w <- box$w - 2 * inset
      x <- left + inset
      key_y <- y + 4.5 + layout$row_h * .32
      frac <- mapped_fraction(s, s$breaks)
      if (s$aesthetic == "fill") {
        if (diff(s$domain) == 0) {
          rect(x, key_y - 1.1, w, 2.2, mapped_colour(s, s$domain[1]))
        } else if ("LinearGradient" %in% grDevices::dev.capabilities()$patterns) {
          gradient <- grid::linearGradient(s$palette, x1 = 0, x2 = 1, y1 = .5, y2 = .5)
          rect(x, key_y - 1.1, w, 2.2, gradient)
        } else {
          n <- 48L
          palette <- grDevices::colorRampPalette(s$palette, alpha = TRUE)(n)
          for (i in seq_len(n)) {
            overlap <- if (i < n) min(.2, w / n) else 0
            rect(x + (i - 1) * w / n, key_y - 1.1, w / n + overlap, 2.2, palette[i])
          }
        }
        xx <- x + frac * w
        for (tick in xx) rule(tick, key_y + 1.2, tick, key_y + 1.9)
      } else {
        xx <- if (length(frac) == 1) x + w / 2 else seq(x, x + w, length.out = length(frac))
        for (i in seq_along(frac)) {
          if (s$aesthetic == "size") circle(xx[i], key_y, frac[i], layout$th$background)
          else {
            rect(xx[i] - 3, key_y - .85, 6, 1.7, layout$th$background, layout$th$line)
            if (frac[i] > 0) rect(xx[i] - 3, key_y - .85, 6 * frac[i], 1.7, layout$th$ink)
          }
        }
      }
      for (i in seq_along(xx)) label(ticks[i], xx[i], key_y + layout$row_h * .32 + 1.9, .78)
    }
  }
}
