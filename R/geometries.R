#' Select a built-in cell geometry or supply a grid drawing function
#'
#' @param radius Bar corner radius in mm, zero by default.
#' @param height Optional bar height as a fraction of the row, in (0, 1].
#'   NULL uses the layout's default.
#' @param label_position Position bar values outside or inside. If the bar is
#'   too short to contain its value, the value uses the outside position.
#' @param labels Add an adjacent raw numeric label to a bar, bubble, square or symbol.
#' @param threshold Mapped size fraction at which symbols reach square corners.
#'   Roundness decreases continuously as the mapped size increases: intermediate
#'   scores produce progressively squarer rounded rectangles. The default 1
#'   uses the full scale; a smaller value reaches square corners earlier.
#'   Symbols retain a small visible area floor at zero; their area is
#'   proportional to 0.025 + 0.975 * mapped size, with compensation for changing
#'   corner roundness. Square geometry uses exact area fractions and no zero mark.
#' @param colours Named character vector mapping original text values to R colours.
#'   Unmatched values and missing cells use the theme ink.
#' @param binary Display logical, yes/no, 1/0 or +/- values as plus and minus
#'   signs. Matching is case-insensitive for binary conversion. NA stays missing.
#' @param decimals Optional fixed number of decimal places for raw value labels.
#' @param rank_labels Optional positive integer. Centre ranks up to this cutoff
#'   in bubbles. Ranks are computed per metric and dataset, respecting direction
#'   and ties. Plotted bubbles can also show an adjacent raw value with `labels`.
#' @param boxed Draw the calculated rank in a filled, square badge. Use the
#'   group's `fill = "rank"` to colour by rank or keep the default score fill.
#' @param size_column Optional numeric input column for square area. The group
#'   selects its raw, normalized or ranked values through `size`. The displayed
#'   metric still determines the square's fill and label. The group's direction
#'   for that metric also applies when normalizing or ranking the size column.
#' @param draw Function taking one list per cell and returning a grid grob in
#'   local [0, 1] viewport coordinates. The list contains the fields of
#'   [bench_data()], fill (mapped colour), area and length (fractions) and theme.
#'   Missing cells are drawn by the package before calling this function.
#' @param channels A subset of "fill", "size" and "length" used by a custom
#'   geometry. Controls which scales are trained and shown in guides.
#' @return A geometry specification for [bench_group()].
#' @examples
#' bench_geom_bar(labels = TRUE)
#' bench_geom_bubble(labels = FALSE)
#' bench_geom_square()
#' bench_geom_symbol(threshold = .7)
#' bench_geom_heatmap()
#' bench_geom_text(binary = TRUE)
#' bench_geom_rank()
#' bench_geom_custom(function(cell) grid::textGrob(format(cell$raw, digits = 2)))
#' @export
bench_geom_bar <- function(labels = FALSE, decimals = NULL,
                           label_position = c("outside", "inside"), radius = 0, height = NULL) {
  geom <- geom_spec("bar", c("fill", "length"), labels)
  geom$decimals <- decimal_places(decimals)
  geom$label_position <- match.arg(label_position)
  geom$radius <- nonnegative(radius, "radius")
  if (!is.null(height)) {
    positive(height, "height")
    if (height > 1) abort("height must be at most 1.")
    geom$height <- height
  }
  geom
}

#' @rdname bench_geom_bar
#' @export
bench_geom_bubble <- function(labels = TRUE, decimals = NULL, rank_labels = NULL) {
  decimal_places(decimals)
  geom <- geom_spec("bubble", c("fill", "size"), labels)
  geom$decimals <- decimals
  if (!is.null(rank_labels)) {
    positive(rank_labels, "rank_labels")
    if (rank_labels != floor(rank_labels)) abort("rank_labels must be a positive integer.")
    geom$rank_labels <- rank_labels
  }
  geom
}

#' @rdname bench_geom_bar
#' @export
bench_geom_square <- function(labels = FALSE, decimals = NULL, size_column = NULL) {
  geom <- geom_spec("square", c("fill", "size"), labels)
  geom$decimals <- decimal_places(decimals)
  if (!is.null(size_column)) geom$size_column <- one_string(size_column, "size_column")
  geom
}

#' @rdname bench_geom_bar
#' @export
bench_geom_symbol <- function(labels = FALSE, decimals = NULL, threshold = 1) {
  positive(threshold, "threshold")
  if (threshold > 1) abort("threshold must be at most 1.")
  geom <- geom_spec("symbol", c("fill", "size"), labels)
  geom$decimals <- decimal_places(decimals)
  geom$threshold <- threshold
  geom
}

#' @rdname bench_geom_bar
#' @export
bench_geom_heatmap <- function() geom_spec("heatmap", "fill")

#' @rdname bench_geom_bar
#' @export
bench_geom_text <- function(colours = NULL, binary = FALSE) {
  geom <- geom_spec("text", character())
  geom$style <- text_style(colours, binary)
  geom
}

#' @rdname bench_geom_bar
#' @export
bench_geom_rank <- function(boxed = FALSE) {
  boxed <- flag(boxed, "boxed")
  geom <- geom_spec("rank", if (boxed) "fill" else character())
  if (boxed) geom$boxed <- TRUE
  geom
}

#' @rdname bench_geom_bar
#' @export
bench_geom_custom <- function(draw, channels = character()) {
  if (!is.function(draw)) abort("draw must be a function.")
  if (!all(channels %in% c("fill", "size", "length"))) abort("Invalid custom channels.")
  geom_spec("custom", unique(channels), draw = draw)
}

geom_spec <- function(type, channels, labels = FALSE, draw = NULL) {
  structure(list(type = type, channels = channels, labels = flag(labels, "labels"),
                 draw = draw), class = "bench_geom")
}

as_geom <- function(x) {
  if (inherits(x, "bench_geom")) return(x)
  switch(one_string(x, "geom"), bar = bench_geom_bar(), bubble = bench_geom_bubble(),
         square = bench_geom_square(), symbol = bench_geom_symbol(),
         heatmap = bench_geom_heatmap(), text = bench_geom_text(), rank = bench_geom_rank(),
         distribution = bench_geom_distribution(), badge = bench_geom_badge(),
         abort("Unknown geometry: ", x))
}
