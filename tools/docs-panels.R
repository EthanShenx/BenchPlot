# Intrinsic dimensions keep the same font size in every comparison panel.
panel_layout <- function(plots, columns = 1L) {
  panels <- lapply(plots, function(x) {
    if (inherits(x, "docs_saved_panel")) return(x)
    g <- bench_grob(x)
    list(grob = g, w = g$layout_spec$w, h = g$layout_spec$h)
  })
  grobs <- lapply(panels, "[[", "grob")
  widths <- vapply(panels, "[[", numeric(1), "w")
  heights <- vapply(panels, "[[", numeric(1), "h")
  rows <- ceiling(seq_along(plots) / columns)
  column <- (seq_along(plots) - 1L) %% columns + 1L
  row_heights <- vapply(seq_len(max(rows)), function(r) max(heights[rows == r]) + 7, numeric(1))
  caption_widths <- nchar(names(plots)) * 1.65
  col_widths <- vapply(seq_len(columns), function(c) max(widths[column == c], caption_widths[column == c], 0) + 3, numeric(1))
  list(grobs = grobs, widths = widths, heights = heights, row = rows, column = column,
        row_heights = row_heights, col_widths = col_widths,
        w = sum(col_widths) + 2, h = sum(row_heights) + 1)
}

saved_panel <- function(path, width, height) {
  structure(list(grob = grid::rasterGrob(png::readPNG(path, native = TRUE)),
                  w = width * 25.4, h = height * 25.4), class = "docs_saved_panel")
}

draw_panels <- function(plots, columns = 1L) {
  layout <- panel_layout(plots, columns)
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "white", col = NA))
  for (i in seq_along(plots)) {
    left <- 1 + sum(utils::head(layout$col_widths, layout$column[i] - 1L))
    top <- 1 + sum(utils::head(layout$row_heights, layout$row[i] - 1L))
    grid::grid.text(names(plots)[i], x = grid::unit(left, "mm"),
                    y = grid::unit(1, "npc") - grid::unit(top + 1.8, "mm"),
                    just = "left", gp = grid::gpar(fontfamily = "Helvetica", fontsize = 9))
    grid::pushViewport(grid::viewport(x = grid::unit(left, "mm"),
      y = grid::unit(1, "npc") - grid::unit(top + 5, "mm"),
      width = grid::unit(layout$widths[i], "mm"), height = grid::unit(layout$heights[i], "mm"),
      just = c("left", "top")))
    grid::grid.draw(layout$grobs[[i]])
    grid::popViewport()
  }
  invisible(NULL)
}
