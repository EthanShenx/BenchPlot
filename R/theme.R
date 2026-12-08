#' Style a benchmark table
#' @param stripe,rounded_headers,separators,border Toggle alternating rows,
#'   rounded group bands, group separators, and the outer body frame.
#' @param family Font family supported by the output device.
#' @param fontsize Body font size in points.
#' @param row_height,cell_width Preferred row height and minimum metric width in mm.
#' @param stripe_fill,background,ink,line Colours for alternate rows, paper,
#'   labels and rules.
#' @param label_angle Column label rotation in degrees, counterclockwise. Negative and fractional angles are supported.
#' @param digits Significant digits for displayed raw values.
#' @param na_label Missing-cell label, for example "NA", "-", "x" or "".
#' @param na_colour Missing-cell colour. NULL uses ink.
#' @param header_style "light" keeps pale headers. "dark" uses dark palette
#'   headers with white text.
#' @param header_radius Header corner radius in mm. NULL keeps the current
#'   capsule shape when rounded_headers is TRUE; zero makes square corners.
#' @param method_header Title spanning the identifier and metadata columns.
#' @return A theme component. Adding another theme updates explicitly supplied fields.
#' @export
theme_bench <- function(stripe = TRUE, rounded_headers = TRUE, separators = TRUE,
                        border = FALSE, family = "Helvetica", fontsize = 9,
                        row_height = 4.3, cell_width = 11.6, stripe_fill = "#D9D9D9",
                        background = "white", ink = "black", line = "#737373",
                        label_angle = 90, digits = 3L, na_label = "NA", method_header = "Methods",
                        na_colour = NULL, header_style = c("light", "dark"), header_radius = NULL) {
  args <- as.list(environment())
  for (k in c("stripe", "rounded_headers", "separators", "border")) flag(args[[k]], k)
  for (k in c("fontsize", "row_height", "cell_width")) positive(args[[k]], k)
  for (k in c("stripe_fill", "background", "ink", "line")) validate_colours(one_string(args[[k]], k))
  rgb <- grDevices::col2rgb(stripe_fill)
  if (length(unique(as.integer(rgb))) != 1L) abort("stripe_fill must be neutral grey.")
  one_string(family, "family")
  one_string(method_header, "method_header")
  if (!is.character(na_label) || length(na_label) != 1L || is.na(na_label)) abort("na_label must be one string.")
  if (!is.null(na_colour)) validate_colours(one_string(na_colour, "na_colour"))
  header_style <- match.arg(header_style)
  if (!is.null(header_radius)) nonnegative(header_radius, "header_radius")
  numbers(label_angle, "label_angle")
  if (length(label_angle) != 1L) abort("label_angle must be one finite number.")
  if (length(digits) != 1L || !digits %in% 1:15) abort("digits must be an integer from 1 to 15.")
  supplied <- names(match.call())[-1L]
  args$header_style <- header_style
  out <- if (!length(supplied)) args else args[supplied]
  structure(out, class = c("bench_theme", "bench_component"))
}

#' Configure automatic guides
#' @param show Show the guide section.
#' @param ncol Maximum number of guides on a line. Guides wrap automatically.
#' @param position Place guides at the bottom, right or top of the table.
#' @param merge Combine identical guides with equal titles, breaks and mappings.
#' @return A legend component. Individual guides can also be configured through
#'   [bench_scale_fill()], [bench_scale_size()] and [bench_scale_length()].
#' @export
bench_legend <- function(show = TRUE, ncol = 8L, merge = TRUE, position = c("bottom", "right", "top")) {
  positive(ncol, "ncol")
  if (ncol != floor(ncol)) abort("ncol must be an integer.")
  component("bench_legend", show = flag(show, "show"), ncol = ncol, merge = flag(merge, "merge"),
            position = match.arg(position))
}

guide_list <- function(scales, cfg) {
  if (!cfg$show) return(list())
  out <- unname(do.call(c, unname(scales)))
  out <- Filter(function(x) x$show && length(x$breaks), out)
  if (cfg$merge) out <- unique(out)
  out[order(match(vapply(out, "[[", character(1), "aesthetic"), c("fill", "size", "length")))]
}
