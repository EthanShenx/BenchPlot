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
  if (length(absent)) {
    suggestions <- vapply(absent, function(name) {
      distance <- as.numeric(utils::adist(tolower(name), tolower(names(x))))
      nearest <- which.min(distance)
      if (length(nearest) && distance[nearest] <= max(1, floor(nchar(name) * .4))) {
        paste0(" Did you mean '", names(x)[nearest], "' for '", name, "'?")
      } else ""
    }, character(1))
    abort("Unknown columns: ", paste(absent, collapse = ", "), ".", paste0(suggestions, collapse = ""),
          " Available columns: ", paste(utils::head(names(x), 12), collapse = ", "),
          if (ncol(x) > 12) ", ..." else "", ".")
  }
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

# Diagnostics use input-row indices, before display ordering is applied.
validate_metric <- function(x, metric) {
  if (!is.numeric(x) || !is.null(dim(x))) {
    examples <- if (is.atomic(x) && is.null(dim(x))) {
      observed <- which(!is.na(x))
      parsed <- suppressWarnings(as.numeric(as.character(x)))
      invalid <- observed[!is.finite(parsed[observed])]
      rows <- utils::head(if (length(invalid)) invalid else observed, 3)
      paste0(" Input rows ", paste(rows, collapse = ", "), ": ",
             paste(shQuote(as.character(x[rows])), collapse = ", "), ".")
    } else ""
    abort("Metric '", metric, "' must be a numeric vector of finite values or NA; received ",
          paste(class(x), collapse = "/"), ".", examples,
          " Check the imported column type and use explicit NA for missing measurements; ",
          "use text or icon geometry for categorical values.")
  }
  bad <- which(is.infinite(x) | is.nan(x))
  if (length(bad)) abort("Metric '", metric, "' must contain finite values or NA. Input rows ",
    paste(utils::head(bad, 6), collapse = ", "), ": ",
    paste(as.character(x[utils::head(bad, 6)]), collapse = ", "),
    ". Correct these measurements or use explicit NA for missing results.")
  invisible(x)
}

validate_identifiers <- function(data, method, section) {
  id <- data[[method]]
  prefix <- "Method identifiers must be unique within each section and non-missing. "
  if (!is.atomic(id) || !is.null(dim(id))) abort(prefix, "Column '", method, "' must be an atomic vector.")
  missing <- which(is.na(id) | !nzchar(trimws(as.character(id))))
  if (length(missing)) abort(prefix, "Missing '", method, "' at input rows ",
                             paste(utils::head(missing, 8), collapse = ", "), ".")
  keys <- data[c(section, method)]
  duplicate <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  if (any(duplicate)) {
    details <- vapply(utils::head(which(duplicate & !duplicated(keys)), 4), function(i) {
      same <- as.character(id) == as.character(id[i])
      if (!is.null(section)) same <- same & as.character(data[[section]]) == as.character(data[[section]][i])
      paste0("'", id[i], "'", if (!is.null(section)) paste0(" in section '", data[[section]][i], "'") else "",
             " at input rows ", paste(which(same), collapse = ", "))
    }, character(1))
    candidates <- names(data)[tolower(names(data)) %in% c("dataset", "data_id", "dataset_id", "section")]
    hint <- if (is.null(section) && length(candidates)) {
      paste0(" If methods repeat across datasets, supply section = \"", candidates[1], "\".")
    } else " Give each evaluated configuration a unique method identifier."
    abort(prefix, "Duplicates: ", paste(details, collapse = "; "), ".", hint)
  }
  invisible(id)
}
