# Keep matching against the input values independent of their printed labels.
text_style <- function(colours, binary) {
  if (!is.null(colours)) {
    strings(names(colours), "Names of text colours", unique = TRUE)
    validate_colours(colours)
  }
  list(colours = colours, binary = flag(binary, "binary"))
}

text_cells <- function(x, style, theme, numeric_labels = FALSE) {
  key <- as.character(x)
  missing <- is.na(x)
  labels <- key
  if (isTRUE(style$binary)) {
    value <- tolower(trimws(key))
    yes <- value %in% c("true", "yes", "1", "+")
    no <- value %in% c("false", "no", "0", "-", "\u2212")
    if (any(!missing & !yes & !no)) abort("Unrecognized binary value: ", key[which(!missing & !yes & !no)[1]])
    labels <- ifelse(yes, "+", "-")
  } else if (numeric_labels && is.numeric(x)) {
    labels <- format_value(x, theme$digits)
  }
  labels[missing] <- theme$na_label
  ink <- rep(theme$ink, length(x))
  matches <- match(key, names(style$colours))
  use <- !missing & !is.na(matches)
  ink[use] <- style$colours[matches[use]]
  ink[missing] <- theme$na_colour %or% theme$ink
  list(label = labels, ink = ink, missing = missing)
}
