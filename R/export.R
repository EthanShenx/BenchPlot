#' Export a benchmark figure
#'
#' @param plot A composed benchplot.
#' @param filename Destination ending in .pdf, .svg or .png. Its directory
#'   must exist. A successful export replaces an existing file.
#' @param width,height Dimensions in inches. Omit both for the intrinsic layout
#'   size or set one to preserve the aspect ratio. With both set explicitly,
#'   the table fits inside the page with its proportions preserved.
#' @param dpi Pixels per inch for PNG.
#' @return The filename, invisibly. PDF uses vector primitives and text. SVG
#'   uses svglite when installed for editable text and otherwise uses the
#'   platform Cairo SVG device, which may outline text. Font availability
#'   depends on the device and system.
#' @examples
#' p <- benchplot(data.frame(id = 1:2, time = c(2, 1)), "id") +
#'   bench_group("Runtime", "time", geom = "bar", direction = "minimize")
#' bench_save(p, tempfile(fileext = ".pdf"))
#' @export
bench_save <- function(plot, filename, width = NULL, height = NULL, dpi = 300) {
  one_string(filename, "filename")
  ext <- tolower(tools::file_ext(filename))
  if (!ext %in% c("pdf", "svg", "png")) abort("Use a PDF, SVG or PNG filename.")
  positive(dpi, "dpi")
  if (!is.null(width)) positive(width, "width")
  if (!is.null(height)) positive(height, "height")
  dir <- dirname(filename)
  if (!dir.exists(dir) || dir.exists(filename)) abort("Invalid export destination.")
  grob <- bench_grob(plot)
  l <- grob$layout_spec
  width <- width %or% if (is.null(height)) l$w / 25.4 else height * l$w / l$h
  height <- height %or% (width * l$h / l$w)
  tmp <- tempfile(".benchplot-", tmpdir = dir, fileext = paste0(".", ext))
  on.exit(unlink(tmp), add = TRUE)
  switch(ext,
    pdf = {
      if (capabilities("cairo")) {
        grDevices::cairo_pdf(tmp, width, height, bg = l$th$background)
      } else {
        grDevices::pdf(tmp, width, height, useDingbats = FALSE, paper = "special",
                       bg = l$th$background)
      }
    },
    svg = {
      if (requireNamespace("svglite", quietly = TRUE)) {
        svglite::svglite(tmp, width, height, bg = l$th$background)
      } else {
        if (!capabilities("cairo")) abort("Install svglite or use a Cairo-enabled R for SVG.")
        grDevices::svg(tmp, width, height, bg = l$th$background)
      }
    },
    png = {
      args <- list(filename = tmp, width = width, height = height, units = "in",
                   res = dpi, bg = l$th$background)
      if (capabilities("cairo")) args$type <- "cairo"
      do.call(grDevices::png, args)
    }
  )
  device <- grDevices::dev.cur()
  tryCatch({
    grid::grid.newpage()
    grid::grid.draw(grob)
  }, finally = grDevices::dev.off(device))
  if (!file.exists(tmp) || file.size(tmp) == 0 || !file.rename(tmp, filename)) {
    abort("Could not publish the exported file.")
  }
  invisible(filename)
}
