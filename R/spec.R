#' Start a benchmark plot
#'
#' @param data Wide data frame, one record per evaluated configuration.
#' @param method Name of the non-missing identifier column, unique within each section.
#' @param section Optional dataset column. Methods may repeat between sections;
#'   normalization and ranks are computed separately within each section.
#'   Sections keep first-appearance order and use the sectioned layout by default.
#' @param order_by Optional input column to sort rows by. Ties retain input order
#'   and missing values sort last. For best-first ordering set decreasing to
#'   TRUE for a higher-is-better raw score.
#' @param decreasing Logical sort direction.
#' @details Use [bench_layout()] to choose a benchmark table, criterion matrix,
#'   sectioned symbol plot, boxplot panels, ridgeline panels or a labelled dot grid. All accept wide
#'   measurements. Distribution cells accept list columns of repeated observations.
#' @return A benchplot specification. Add groups, scales, annotations, guides
#'   and a theme with the plus operator.
#' @examples
#' d <- data.frame(Method = c("A", "B"), Accuracy = c(.85, .9))
#' p <- benchplot(d, "Method") + bench_group("Quality", "Accuracy")
#' bench_data(p)
#' @export
benchplot <- function(data, method, order_by = NULL, decreasing = FALSE, section = NULL) {
  if (!is.data.frame(data) || !nrow(data)) abort("data must be a non-empty data frame.")
  data <- as.data.frame(data)
  strings(names(data), "Column names", unique = TRUE)
  one_string(method, "method")
  columns_exist(data, method)
  if (!is.null(section)) {
    one_string(section, "section")
    columns_exist(data, section)
    groups <- data[[section]]
    if (!is.atomic(groups) || !is.null(dim(groups)) || anyNA(groups) ||
        any(!nzchar(trimws(as.character(groups))))) abort("Sections must be non-missing labels.")
  }
  validate_identifiers(data, method, section)
  flag(decreasing, "decreasing")
  rows <- seq_len(nrow(data))
  if (!is.null(order_by)) {
    one_string(order_by, "order_by")
    columns_exist(data, order_by)
    key <- data[[order_by]]
    if (!is.atomic(key) || !is.null(dim(key))) abort("Invalid sorting column.")
    rows <- order(key, decreasing = decreasing, na.last = TRUE, method = "radix")
  }
  if (!is.null(section)) {
    blocks <- match(as.character(data[[section]][rows]), unique(as.character(data[[section]])))
    rows <- rows[order(blocks, method = "radix")]
  }
  structure(list(data = data, method = method, section = section, rows = rows,
                 layout = list(type = if (is.null(section)) "table" else "sectioned"), groups = list(),
                 annotations = character(), annotation_styles = list(), scales = list(), theme = list(),
                 legend = list()), class = "benchplot")
}

component <- function(class_name, ...) structure(list(...), class = c(class_name, "bench_component"))

#' Declare a group of benchmark metrics
#'
#' @param name Unique displayed group name, also used to target scales.
#' @param metrics Ordered columns. Text geometry also accepts character, factor and logical columns.
#' @param geom A geometry name or constructor, or a list with one per metric.
#'   Supported names are bar, bubble, square, symbol, heatmap, text, rank,
#'   distribution and badge. Use [bench_geom_icon()] for image icons.
#' @param palette RColorBrewer palette name (Teals is an alias for BuGn)
#'   or at least two R colours, from low to high numeric scale value.
#' @param header_fill Optional group header colour. Overrides the theme's
#'   group_header_fill and header_style, with contrasting text. Defaults to a
#'   palette swatch chosen by header_style.
#' @param fill,size,length_by Visual channels mapped to "normalized", "rank" or
#'   "raw". The alias "score" means raw. Size controls circle area and length_by
#'   controls bar length. The default rank palette makes rank 1 the darkest.
#' @param direction One or more metric directions. See [bench_aggregate()].
#' @param parent Optional character path of enclosing header names, outermost
#'   first. Adjacent groups with the same prefix share a header.
#' @param labels Optional display names in metric order or named by metric.
#' @param bounds Named list of fixed raw limits for normalization. Distribution
#'   panels also use these limits for the horizontal axis and validate every run.
#' @param decimals Optional decimal places, one value for the group or a named
#'   numeric vector for selected metrics. Overrides geometry-specific decimals.
#' @param ties Rank tie method passed to [bench_rank()].
#' @return A component to add to a benchplot.
#' @examples
#' bench_group("Resources", c("Time", "Memory"), geom = "bar", direction = "minimize")
#' @export
bench_group <- function(name, metrics, geom = "bubble", palette = "Blues",
                        fill = "normalized", size = "normalized", length_by = "normalized",
                        direction = "maximize", parent = character(), labels = metrics,
                        bounds = list(), ties = c("min", "average", "max"), header_fill = NULL, decimals = NULL) {
  one_string(name, "name")
  strings(metrics, "metrics", unique = TRUE)
  if (length(parent)) strings(parent, "parent")
  labels_explicit <- !missing(labels)
  labels <- by_metric(strings(labels, "labels"), metrics, "labels")
  if (!is.null(header_fill)) validate_colours(one_string(header_fill, "header_fill"))
  validate_bounds(bounds, metrics)
  if (inherits(geom, "bench_geom")) geom <- list(geom)
  geoms <- lapply(by_metric(geom, metrics, "geom"), as_geom)
  if (!is.null(decimals)) {
    if (!is.null(names(decimals))) {
      strings(names(decimals), "decimals names", unique = TRUE)
      if (!all(names(decimals) %in% metrics)) abort("Unknown metric in decimals.")
      selected <- match(names(decimals), metrics)
    } else {
      decimals <- by_metric(decimals, metrics, "decimals")
      selected <- seq_along(metrics)
    }
    for (i in seq_along(selected)) geoms[[selected[i]]]$decimals <- decimal_places(decimals[i])
  }
  component("bench_group", name = name, metrics = metrics, geoms = geoms,
            palette = palette, palette_explicit = !missing(palette), header_fill = header_fill,
            fill = channel(fill), size = channel(size),
            length_by = channel(length_by), direction = directions(direction, metrics),
            parent = parent, labels = labels, labels_explicit = labels_explicit, bounds = bounds, ties = match.arg(ties))
}

channel <- function(x) {
  value <- match.arg(one_string(x, "channel"), c("normalized", "rank", "raw", "score"))
  if (value == "score") "raw" else value
}

#' Add method metadata to a benchmark plot
#' @param columns Ordered names of atomic columns in the data frame.
#' @inheritParams bench_geom_text
#' @param icons Named vector of local PNG, JPEG or SVG paths replacing matching
#'   annotation values. TRUE treats all non-missing values as paths.
#'   NULL uses text. Unmatched named values keep their text.
#' @return An annotation component.
#' @examples
#' bench_annotation("Language", icons = bench_icon(c("Python", "R")))
#' @export
bench_annotation <- function(columns, colours = NULL, binary = FALSE, icons = NULL) {
  component("bench_annotation", columns = strings(columns, "columns", unique = TRUE),
            style = text_style(colours, binary), icons = icon_spec(icons))
}

#' @export
`+.benchplot` <- function(e1, e2) {
  if (!inherits(e2, "bench_component")) abort("Add a BenchPlot component.")
  switch(class(e2)[1],
    bench_group = {
      if (e2$name %in% names(e1$groups)) {
        abort("Duplicate group name: ", e2$name, ". bench_group() adds a new group; it does not replace one. ",
              "Edit the original '", e2$name, "' declaration to change its metrics or geometry.")
      }
      columns_exist(e1$data, e2$metrics)
      for (j in seq_along(e2$metrics)) {
        metric <- e2$metrics[j]
        x <- e1$data[[metric]]
        geom <- e2$geoms[[j]]
        categorical <- geom$type %in% c("text", "icon") && is.null(dim(x)) &&
          (is.character(x) || is.factor(x) || is.logical(x))
        if (geom$type == "distribution") {
          validate_samples(x, metric, e2$bounds[[metric]])
        } else if (!categorical) validate_metric(x, metric)
        if (categorical && !is.null(e2$bounds[[metric]])) abort("Categorical text cannot have numeric bounds.")
        if (!is.null(geom$size_column)) {
          columns_exist(e1$data, geom$size_column)
          validate_metric(e1$data[[geom$size_column]], geom$size_column)
        }
      }
      e1$groups[[e2$name]] <- e2
    },
    bench_annotation = {
      columns_exist(e1$data, e2$columns)
      if (any(e2$columns %in% c(e1$annotations, e1$method))) abort("Duplicate annotation.")
      for (column in e2$columns) {
        x <- e1$data[[column]]
        if (!is.atomic(x) || !is.null(dim(x))) abort("Invalid metadata column: ", column)
        e1$annotation_styles[[column]] <- c(e2$style, list(icons = e2$icons))
      }
      e1$annotations <- c(e1$annotations, e2$columns)
    },
    bench_scale = {
      if (!e2$group %in% names(e1$groups)) abort("Add the target group before its scale.")
      e1$scales[[e2$group]][[e2$aesthetic]] <- patch_component(e1$scales[[e2$group]][[e2$aesthetic]], e2)
    },
    bench_layout = { e1$layout <- patch_component(e1$layout, e2) },
    bench_theme = { e1$theme <- utils::modifyList(e1$theme, unclass(e2)) },
    bench_legend = {
      previous_titles <- e1$legend$titles
      e1$legend <- patch_component(e1$legend, e2)
      if (!isTRUE(attr(e2, "reset")) && "titles" %in% attr(e2, "specified") && !is.null(e2$titles)) {
        for (name in names(e2$titles)) previous_titles[name] <- e2$titles[name]
        e1$legend$titles <- previous_titles
      }
    },
    abort("Unknown component type.")
  )
  e1
}

#' Inspect the measurements used by a benchmark figure
#' @param plot A composed benchplot with at least one group.
#' @return A data frame with one row per method, metric and group, including
#'   logical method-row and metric-column indices, method ID, group, metric, direction, raw,
#'   normalized and rank. Sectioned data also include the dataset label.
#'   Normalization and ranking use the methods within each dataset. When
#'   categorical metrics are present, raw_text holds
#'   their original labels and their numeric fields and direction are NA.
#'   For distribution cells, raw is the median of observed runs. The optional
#'   samples list column retains the original vectors, including NA runs.
#'   When an independent square size column is used, size_value holds the
#'   value selected for the size channel.
#'   These logical indices do not transpose in a criterion matrix and do not
#'   count dataset-band rows. Use method, metric, group and section to identify
#'   cells, rather than treating row/column as physical display coordinates.
#'   The original input is accessible as plot$data.
#' @examples
#' p <- benchplot(data.frame(Method = c("A", "B"), Score = c(.4, .9)), "Method") +
#'   bench_group("Quality", "Score")
#' bench_data(p)
#' @export
bench_data <- function(plot) {
  if (!inherits(plot, "benchplot") || !length(plot$groups)) abort("Add at least one metric group.")
  cells <- list()
  geoms <- unlist(lapply(plot$groups, "[[", "geoms"), recursive = FALSE)
  has_samples <- any(vapply(geoms, function(g) g$type == "distribution", logical(1)))
  has_size_column <- any(vapply(geoms, function(g) !is.null(g$size_column), logical(1)))
  partition <- if (is.null(plot$section)) rep(1L, length(plot$rows)) else
    match(plot$data[[plot$section]][plot$rows], unique(plot$data[[plot$section]]))
  for (g in plot$groups) {
    for (j in seq_along(g$metrics)) {
      metric <- g$metrics[j]
      x <- plot$data[[metric]][plot$rows]
      geom <- g$geoms[[j]]
      samples <- if (has_samples) vector("list", length(x))
      if (geom$type == "distribution") {
        samples <- x
        x <- vapply(samples, function(runs) {
          observed <- runs[!is.na(runs)]
          if (length(observed)) stats::median(observed) else NA_real_
        }, numeric(1))
      }
      categorical <- !is.numeric(x)
      raw <- if (categorical) rep(NA_real_, length(x)) else x
      normalized <- rank <- rep(NA_real_, length(x))
      size <- if (!is.null(geom$size_column)) plot$data[[geom$size_column]][plot$rows]
      size_value <- size
      for (block in unique(partition)) {
        idx <- which(partition == block)
        normalized[idx] <- bench_normalize(raw[idx], g$direction[j], g$bounds[[metric]])
        rank[idx] <- bench_rank(raw[idx], g$direction[j], g$ties)
        if (!is.null(size) && g$size != "raw") {
          size_value[idx] <- if (g$size == "normalized") bench_normalize(size[idx], g$direction[j]) else
            bench_rank(size[idx], g$direction[j], g$ties)
        }
      }
      cell <- data.frame(
        row = seq_along(x), column = length(cells) + 1L,
        method = as.character(plot$data[[plot$method]][plot$rows]),
        group = g$name, metric = metric, direction = if (categorical) NA_character_ else g$direction[j],
        raw = raw, raw_text = if (categorical) as.character(x) else NA_character_,
        normalized = normalized, rank = rank, stringsAsFactors = FALSE
      )
      if (has_samples) cell$samples <- I(samples)
      if (has_size_column) cell$size_value <- size_value %or% cell[[g$size]]
      cells[[length(cells) + 1L]] <- cell
    }
  }
  out <- do.call(rbind, unname(cells))
  if (!is.null(plot$section)) out$section <- as.character(plot$data[[plot$section]][plot$rows])[out$row]
  if (!anyNA(out$direction)) out$raw_text <- NULL
  out
}
