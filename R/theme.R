#' Style a benchmark plot
#' @param stripe,rounded_headers,separators,border Toggle alternating rows,
#'   rounded group bands, group separators, and the outer body frame.
#' @param family Font family supported by the output device.
#' @param fontsize Body font size in points.
#' @param row_height,cell_width Preferred row height and minimum metric width in mm.
#' @param stripe_fill Alternate-row background: a neutral grey or one of the
#'   blue-grey shades "#E5E5E9", "#C5CAD7", "#96A0B3", "#6E788D".
#'   Use grDevices::grey(level) to adjust neutral grey from 0 (black) to 1
#'   (white). The default stays "#D9D9D9". Does not colour headers.
#' @param background,ink,line Colours for paper, labels and rules.
#' @param label_angle Column label rotation in degrees, counterclockwise. Negative and fractional angles are supported.
#' @param direction_label Direction cue for minimized metrics: auto adds a compact
#'   '(lower)' cue only when group labels were not explicitly provided; none
#'   suppresses cues; text appends '(lower is better)' even to explicit labels.
#' @param digits Significant digits for displayed raw values.
#' @param na_label Missing-cell label, for example "NA", "-", "x" or "".
#' @param na_colour Missing-cell colour. NULL uses ink.
#' @param header_style "light" keeps pale headers. "dark" uses dark palette
#'   headers with white text.
#' @param header_radius Header corner radius in mm. NULL keeps the current
#'   capsule shape when rounded_headers is TRUE; zero makes square corners.
#' @param method_header Title spanning the identifier and metadata columns.
#' @param method_header_fill,parent_header_fill Optional colours for the method
#'   header and enclosing parent headers, independently of row stripes. NULL
#'   keeps the default neutral grey in light style or dark grey in dark style.
#' @param group_header_fill Optional colour for all metric group headers. NULL
#'   keeps their palette-derived backgrounds. A group's explicit header_fill
#'   overrides this setting. Explicit header fills override header_style and
#'   use contrasting black or white text.
#' @return A theme component. Adding another theme updates explicitly supplied fields.
#' @examples
#' theme_bench(stripe_fill = grDevices::grey(0.8))
#' theme_bench(stripe_fill = "#C5CAD7")
#' theme_bench(stripe_fill = "#C5CAD7", method_header_fill = "#252525",
#'             group_header_fill = "#C6DBEF")
#' @export
theme_bench <- function(stripe = TRUE, rounded_headers = TRUE, separators = TRUE,
                        border = FALSE, family = "Helvetica", fontsize = 9,
                        row_height = 4.3, cell_width = 11.6, stripe_fill = "#D9D9D9",
                        background = "white", ink = "black", line = "#737373",
                        label_angle = 90, digits = 3L, na_label = "NA", method_header = "Methods",
                        na_colour = NULL, header_style = c("light", "dark"), header_radius = NULL,
                        method_header_fill = NULL, group_header_fill = NULL, parent_header_fill = NULL,
                        direction_label = c("auto", "none", "text")) {
  args <- as.list(environment())
  for (k in c("stripe", "rounded_headers", "separators", "border")) flag(args[[k]], k)
  for (k in c("fontsize", "row_height", "cell_width")) positive(args[[k]], k)
  for (k in c("stripe_fill", "background", "ink", "line")) validate_colours(one_string(args[[k]], k))
  rgb <- grDevices::col2rgb(stripe_fill)
  blue_greys <- grDevices::col2rgb(c("#E5E5E9", "#C5CAD7", "#96A0B3", "#6E788D"))
  blue_grey <- any(apply(blue_greys, 2L, function(shade) all(rgb[, 1L] == shade)))
  if (length(unique(as.integer(rgb))) != 1L && !blue_grey) {
    abort("stripe_fill must be neutral grey or one of #E5E5E9, #C5CAD7, #96A0B3, #6E788D.")
  }
  one_string(family, "family")
  one_string(method_header, "method_header")
  if (!is.character(na_label) || length(na_label) != 1L || is.na(na_label)) abort("na_label must be one string.")
  if (!is.null(na_colour)) validate_colours(one_string(na_colour, "na_colour"))
  for (k in c("method_header_fill", "group_header_fill", "parent_header_fill")) {
    if (!is.null(args[[k]])) validate_colours(one_string(args[[k]], k))
  }
  header_style <- match.arg(header_style)
  if (!is.null(header_radius)) nonnegative(header_radius, "header_radius")
  numbers(label_angle, "label_angle")
  if (length(label_angle) != 1L) abort("label_angle must be one finite number.")
  if (length(digits) != 1L || !digits %in% 1:15) abort("digits must be an integer from 1 to 15.")
  supplied <- names(match.call())[-1L]
  args$header_style <- header_style
  args$direction_label <- match.arg(direction_label)
  out <- if (!length(supplied)) args else args[supplied]
  structure(out, class = c("bench_theme", "bench_component"))
}

#' Configure automatic guides
#' @param show Show the guide section.
#' @param ncol Maximum number of guides on a line. Guides wrap automatically.
#' @param position Place guides at the bottom, right or top of the table.
#' @param merge Combine identical guides with equal titles, breaks and mappings.
#' @param titles Named character vector of combined symbol-guide titles, keyed by
#'   group name. Updates preserve other group titles. NULL clears all overrides.
#'   Individual-channel titles belong in the corresponding bench_scale_* call.
#' @param reset Restore legend defaults before applying this component; otherwise
#'   only explicitly supplied fields change.
#' @return A legend component. Individual guides can also be configured through
#'   [bench_scale_fill()], [bench_scale_size()] and [bench_scale_length()].
#' @examples
#' bench_legend(position = "top", ncol = 2)
#' bench_legend(titles = c(Quality = "Quality utility"))
#' @export
bench_legend <- function(show = TRUE, ncol = 8L, merge = TRUE, position = c("bottom", "right", "top"),
                         titles = NULL, reset = FALSE) {
  positive(ncol, "ncol")
  if (ncol != floor(ncol)) abort("ncol must be an integer.")
  if (!is.null(titles)) {
    strings(titles, "titles")
    strings(names(titles), "titles names", unique = TRUE)
    titles <- as.list(titles)
  }
  value <- component("bench_legend", show = flag(show, "show"), ncol = ncol, merge = flag(merge, "merge"),
                     position = match.arg(position), titles = titles)
  component_update(value, setdiff(names(match.call())[-1L], "reset"), reset)
}

guide_list <- function(scales, cfg) {
  if (!cfg$show) return(list())
  out <- unname(do.call(c, unname(scales)))
  out <- Filter(function(x) x$show && length(x$breaks), out)
  if (cfg$merge) out <- unique(out)
  out[order(match(vapply(out, "[[", character(1), "aesthetic"), c("fill", "symbol", "size", "length")))]
}
