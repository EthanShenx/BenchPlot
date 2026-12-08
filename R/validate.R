abort <- function(...) stop(..., call. = FALSE)

strings <- function(x, what, unique = FALSE) {
  if (!is.character(x) || !length(x) || anyNA(x) || any(!nzchar(trimws(x)))) {
    abort(what, " must contain non-empty strings.")
  }
  if (unique && anyDuplicated(x)) abort(what, " contains duplicate names.")
  x
}

one_string <- function(x, what) {
  strings(x, what)
  if (length(x) != 1L) abort(what, " must be a single string.")
  x
}

flag <- function(x, what) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) abort(what, " must be TRUE or FALSE.")
  x
}

numbers <- function(x, what, missing = FALSE) {
  if (!is.numeric(x) || !is.null(dim(x)) || any(is.infinite(x)) ||
      any(is.nan(x)) || (!missing && anyNA(x))) {
    abort(what, " must be a numeric vector of finite values",
          if (missing) " or NA" else "", ".")
  }
  x
}

positive <- function(x, what) {
  numbers(x, what)
  if (length(x) != 1L || x <= 0) abort(what, " must be one positive number.")
  x
}

columns_exist <- function(x, columns) {
  absent <- setdiff(columns, names(x))
  if (length(absent)) abort("Unknown columns: ", paste(absent, collapse = ", "))
}

by_metric <- function(x, metrics, what) {
  if (!is.null(names(x))) {
    if (anyDuplicated(names(x)) || !setequal(names(x), metrics)) {
      abort(what, " names must match metrics.")
    }
    return(unname(x[metrics]))
  }
  if (length(x) == 1L) return(rep(x, length(metrics)))
  if (length(x) != length(metrics)) abort(what, " needs one value per metric.")
  x
}

directions <- function(x, metrics) {
  x <- by_metric(x, metrics, "direction")
  if (!all(x %in% c("maximize", "minimize"))) abort("Unknown metric direction.")
  x
}

bounds_pair <- function(x, what) {
  numbers(x, what)
  if (length(x) != 2L || x[1] >= x[2]) abort(what, " needs two increasing limits.")
  x
}

fraction <- function(x, limits) {
  limits <- as.double(limits)
  if (limits[1] == limits[2]) return(ifelse(is.na(x), NA_real_, 0.5))
  span <- diff(limits)
  if (is.infinite(span)) return((x / 2 - limits[1] / 2) / (limits[2] / 2 - limits[1] / 2))
  (x - limits[1]) / span
}

nonnegative <- function(x, what) {
  numbers(x, what)
  if (length(x) != 1L || x < 0) abort(what, " must be one non-negative number.")
  x
}

decimal_places <- function(x) {
  if (!is.null(x) && (!is.numeric(x) || length(x) != 1L || is.na(x) || !x %in% 0:15)) {
    abort("decimals must be an integer from 0 to 15.")
  }
  x
}

contrast_ink <- function(fill) {
  rgb <- as.numeric(grDevices::col2rgb(fill)) / 255
  linear <- ifelse(rgb <= .04045, rgb / 12.92, ((rgb + .055) / 1.055)^2.4)
  if (sum(linear * c(.2126, .7152, .0722)) > .179) "black" else "white"
}
