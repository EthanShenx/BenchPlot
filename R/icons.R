#' Use local image files as cell glyphs
#'
#' @param paths Named vector mapping data values to local icon files. NULL uses
#'   each cell's value as a path directly. Supports PNG, JPEG and SVG.
#' @param icons In annotations, a named path vector replaces matching values
#'   with icons. TRUE treats all non-missing values as paths. NULL uses text.
#' @return A geometry for bench_group(). Each image is fitted within its cell
#'   with its aspect ratio preserved. PNG/JPEG require the corresponding png
#'   or jpeg package. SVG requires rsvg and png and is embedded as a raster
#'   image at export. Icons are loaded when building the figure.
#' @examples
#' # bench_group("Output", "Output", bench_geom_icon(c(Matrix = "matrix.png")))
#' @export
bench_geom_icon <- function(paths = NULL) {
  geom <- geom_spec("icon", character())
  geom$icons <- icon_spec(if (is.null(paths)) TRUE else paths)
  geom
}

icon_spec <- function(icons) {
  if (is.null(icons) || isTRUE(icons)) return(icons)
  strings(icons, "Icon paths")
  strings(names(icons), "Icon mapping names", unique = TRUE)
  icons[] <- vapply(icons, function(path) {
    if (!file.exists(path) || dir.exists(path)) abort("Icon file does not exist: ", path)
    normalizePath(path, mustWork = TRUE)
  }, character(1))
  icons
}

icon_cells <- function(x, spec, cache, strict = FALSE) {
  if (is.null(spec)) return(rep(list(NULL), length(x)))
  paths <- if (isTRUE(spec)) as.character(x) else unname(spec[as.character(x)])
  if (strict && any(!is.na(x) & is.na(paths))) abort("No icon mapped to a cell value.")
  lapply(paths, function(path) {
    if (is.na(path)) return(NULL)
    if (exists(path, envir = cache, inherits = FALSE)) return(cache[[path]])
    if (!file.exists(path) || dir.exists(path)) abort("Icon file does not exist: ", path)
    ext <- tolower(tools::file_ext(path))
    package <- switch(ext, png = "png", jpg = "jpeg", jpeg = "jpeg", svg = "rsvg",
                      abort("Use a PNG, JPEG or SVG icon: ", path))
    if (!requireNamespace(package, quietly = TRUE)) abort("Install ", package, " to read this icon.")
    pixels <- switch(package, png = png::readPNG(path), jpeg = jpeg::readJPEG(path),
                     rsvg = {
                       if (!requireNamespace("png", quietly = TRUE)) abort("Install png to read SVG icons.")
                       png::readPNG(rsvg::rsvg_png(path, width = 512))
                     })
    cache[[path]] <- pixels
    pixels
  })
}
