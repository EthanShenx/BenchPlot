#' Find bundled programming-language logos
#'
#' @param name One or more language names, case-insensitive. Common aliases such
#'   as py, cpp, C++, js, ts and golang are accepted. Names on this vector become
#'   the data labels in the returned mapping; otherwise the supplied values do.
#' @param format File format: transparent 1024-pixel PNG (default) or source SVG.
#' @return bench_icon() returns a named character vector of installed file paths,
#'   ready for [bench_annotation()] or [bench_geom_icon()]. bench_icons() returns
#'   the catalogue with canonical names, labels, aliases, source URLs, licences,
#'   attribution, SVG source hashes and PNG/SVG paths. No network requests are
#'   made. The png reader is installed with BenchPlot; SVG also needs the optional
#'   rsvg package.
#' @details Logos retain their brand colours. PNGs have transparent padding and
#'   preserve the original aspect ratio. SVG sources are bundled unchanged;
#'   the rendering engine embeds icons as raster images in all output formats.
#'   Sources and licence notices are installed in the icons directory, accessible
#'   with system.file("icons", "NOTICE", package = "BenchPlot"). The logos keep
#'   their upstream licences independently of the package code.
#' @examples
#' bench_icons()[, c("name", "label", "license")]
#' bench_icon(c("Python", "Bash", "R"))
#' bench_icon(c("Python 3" = "python", "C++" = "cpp"))
#' # bench_annotation("Language", icons = bench_icon(c("Python", "Bash", "R")))
#' @export
bench_icon <- function(name, format = c("png", "svg")) {
  strings(name, "Icon names")
  if (!is.null(names(name))) strings(names(name), "Icon mapping names")
  format <- match.arg(format)
  catalogue <- bench_icons()
  keys <- lapply(seq_len(nrow(catalogue)), function(i) {
    tolower(trimws(c(catalogue$name[i], catalogue$label[i],
                     strsplit(catalogue$aliases[i], ";", fixed = TRUE)[[1L]])))
  })
  indices <- match(tolower(trimws(name)), unlist(keys, use.names = FALSE))
  if (anyNA(indices)) {
    abort("Unknown built-in icon: ", paste(unique(name[is.na(indices)]), collapse = ", "),
          ". Use bench_icons() to list available names.")
  }
  rows <- rep(seq_len(nrow(catalogue)), lengths(keys))[indices]
  paths <- catalogue[[format]][rows]
  if (any(!file.exists(paths))) abort("Built-in icon files are missing; reinstall BenchPlot.")
  names(paths) <- names(name) %or% name
  paths
}

#' @rdname bench_icon
#' @export
bench_icons <- function() {
  root <- system.file("icons", package = "BenchPlot", mustWork = TRUE)
  catalogue <- utils::read.csv(file.path(root, "catalog.csv"), stringsAsFactors = FALSE,
                              na.strings = character())
  catalogue$png <- file.path(root, "png", paste0(catalogue$name, ".png"))
  catalogue$svg <- file.path(root, "svg", paste0(catalogue$name, ".svg"))
  catalogue
}
