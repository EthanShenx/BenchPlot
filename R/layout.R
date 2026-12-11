format_value <- function(x, digits) {
  vapply(x, function(v) format(signif(v, digits), trim = TRUE), character(1), USE.NAMES = FALSE)
}

cell_values <- function(x, geom, theme) {
  if (is.null(geom$decimals)) return(format_value(x, theme$digits))
  formatC(x, format = "f", digits = geom$decimals)
}

# Measure on a private PDF device for reproducible Helvetica metrics before any
# export device is opened. Estimate non-Latin glyphs unavailable in its AFM.
text_width <- function(x, fontsize, family = "Helvetica") {
  lines <- unlist(strsplit(as.character(x[!is.na(x)]), "\n", fixed = TRUE))
  ascii <- !is.na(iconv(lines, to = "ASCII"))
  widths <- nchar(lines, type = "width") * fontsize * 25.4 / 72 * .65
  if (any(ascii)) {
    widths[ascii] <- graphics::strwidth(lines[ascii], "inches", family = family,
                                        cex = fontsize / 12) * 25.4
  }
  max(0, widths)
}

header_spans <- function(groups) {
  depth <- max(lengths(lapply(groups, "[[", "parent")))
  spans <- list()
  if (!depth) return(spans)
  for (level in seq_len(depth)) {
    previous <- NULL
    for (i in seq_along(groups)) {
      path <- groups[[i]]$parent
      prefix <- if (length(path) >= level) path[seq_len(level)]
      if (!is.null(prefix)) {
        if (identical(prefix, previous)) {
          spans[[length(spans)]]$last <- i
        } else {
          spans[[length(spans) + 1L]] <- list(level = level, first = i, last = i,
                                              label = prefix[level])
        }
      }
      previous <- prefix
    }
  }
  spans
}

guide_layout <- function(guides, width, ncol, fs, measure, row_h) {
  rows <- list()
  line <- list()
  used <- 0
  for (s in guides) {
    ticks <- guide_labels(s)
    positions <- guide_positions(s)
    tw <- vapply(ticks, measure, numeric(1), size = fs * .85)
    # Measure labels and actual glyph extents independently; unlabelled marks
    # still need room, especially the large end of a progressive symbol key.
    keep <- which(nzchar(ticks))
    dx <- diff(positions[keep])
    spacing <- (utils::head(tw[keep], -1) + utils::tail(tw[keep], -1)) / 2 + .6
    glyphs <- guide_glyph_widths(s, row_h)
    gx <- diff(positions)
    gap <- (utils::head(glyphs, -1) + utils::tail(glyphs, -1)) / 2 + .25
    inner <- max(row_h * if (s$aesthetic == "size") 3.3 else if (s$aesthetic == "symbol") 3.5 else 5.1,
                 spacing[dx > 0] / dx[dx > 0],
                 if (any(glyphs > 0)) gap[gx > 0] / gx[gx > 0] else 0)
    inset <- max(tw / 2, glyphs / 2)
    w <- max(inner + 2 * inset, measure(s$title, fs) + 1)
    if (length(line) && (length(line) >= ncol || used + w > width)) {
      rows[[length(rows) + 1L]] <- line
      line <- list()
      used <- 0
    }
    line[[length(line) + 1L]] <- list(scale = s, x = used, w = w, inset = inset, glyph_widths = glyphs)
    used <- used + w + 1.4
  }
  if (length(line)) rows[[length(rows) + 1L]] <- line
  rows
}

build_layout <- function(plot) {
  type <- plot$layout$type %or% "table"
  if (type %in% c("boxplot", "ridgeline")) return(build_panel_layout(plot, type))
  if (any(vapply(plot$groups, function(g) {
    any(vapply(g$geoms, function(geom) geom$type == "distribution", logical(1)))
  }, logical(1)))) abort("Distribution geometry requires bench_layout('boxplot') or bench_layout('ridgeline').")
  if (type == "dotgrid") return(build_panel_layout(plot, type))
  if (type != "table") return(build_style_layout(plot))
  if (!is.null(plot$section)) abort("Use the sectioned layout for data with sections.")
  build_table_layout(plot)
}

build_table_layout <- function(plot) {
  cells <- bench_data(plot)
  scales <- train_scales(plot, cells)
  th <- utils::modifyList(unclass(theme_bench()), plot$theme)
  cfg <- utils::modifyList(unclass(bench_legend()), plot$legend)
  previous <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(device)
    if (previous %in% grDevices::dev.list()) grDevices::dev.set(previous)
  })
  family <- if (th$family %in% names(grDevices::pdfFonts())) th$family else "Helvetica"
  measure <- function(x, size = th$fontsize) text_width(x, size, family)
  em <- th$fontsize * 25.4 / 72
  row_h <- max(th$row_height, 1.25 * em)
  meta <- c(plot$method, plot$annotations)
  icon_cache <- new.env(parent = emptyenv())
  metadata <- lapply(meta, function(k) {
    x <- plot$data[[k]][plot$rows]
    column <- text_cells(x, plot$annotation_styles[[k]], th)
    column$icons <- icon_cells(x, plot$annotation_styles[[k]]$icons, icon_cache)
    column
  })
  meta_w <- vapply(seq_along(meta), function(j) {
    labels <- metadata[[j]]$label
    if (!isTRUE(plot$annotation_styles[[meta[j]]]$binary)) labels <- c(labels, th$na_label)
    shown <- !vapply(metadata[[j]]$icons, is.null, logical(1))
    if (any(shown)) labels <- c(metadata[[j]]$label[!shown], th$na_label)
    max(measure(labels) + 1.6, if (any(shown)) row_h else 0)
  }, numeric(1))
  text_columns <- list()
  icon_columns <- list()
  outside_values <- logical()
  groups <- unname(plot$groups)
  spans <- header_spans(groups)
  group_widths <- lengths(lapply(groups, "[[", "metrics"))
  ends <- cumsum(group_widths)
  starts <- ends - group_widths + 1L
  metric_labels <- unlist(lapply(groups, function(g) {
    numeric_metric <- vapply(plot$data[g$metrics], is.numeric, logical(1))
    cue <- numeric_metric & g$direction == "minimize"
    if (th$direction_label == "none" ||
        (th$direction_label == "auto" && isTRUE(g$labels_explicit))) cue[] <- FALSE
    suffix <- if (th$direction_label == "text") " (lower is better)" else " (lower)"
    labels <- ifelse(cue, paste0(g$labels, suffix), g$labels)
    omit <- scales[[g$name]]$length$omit
    if (!is.null(omit)) {
      bars <- vapply(g$geoms, function(geom) geom$type == "bar", logical(1))
      labels[bars] <- paste0(labels[bars], "\n// ", paste(format(omit, trim = TRUE), collapse = "-"))
    }
    labels
  }), use.names = FALSE)
  labels <- c(meta, metric_labels)
  axes <- label_axes(labels, th$label_angle, em, measure)
  widths <- c(meta_w, rep(max(th$cell_width, row_h), length(metric_labels)))
  widths <- pmax(widths, axes$slot + .7)
  value_w <- numeric(length(widths))
  for (i in seq_along(groups)) {
    g <- groups[[i]]
    idx <- starts[i]:ends[i] + length(meta)
    for (j in seq_along(idx)) {
      k <- idx[j]
      geom <- g$geoms[[j]]
      vals <- cells[cells$column == k - length(meta), ]
      txt <- if (geom$type == "rank") vals$rank else vals$raw
      if (geom$type == "text") {
        source <- plot$data[[g$metrics[j]]][plot$rows]
        text_columns[[k]] <- text_cells(source, geom$style, th, numeric_labels = TRUE)
        if (is.numeric(source) && !is.null(geom$decimals)) {
          text_columns[[k]]$label[!is.na(source)] <- cell_values(source[!is.na(source)], geom, th)
        }
        value_w[k] <- measure(text_columns[[k]]$label)
      } else if (geom$labels || geom$type %in% c("rank", "badge")) {
        size <- th$fontsize * if (identical(plot$layout$type, "dotgrid") && geom$type == "bar") .86 else 1
        value_w[k] <- measure(c(cell_values(txt, geom, th), th$na_label), size = size)
      }
      if (geom$type == "icon") {
        icon_columns[[k]] <- icon_cells(plot$data[[g$metrics[j]]][plot$rows], geom$icons, icon_cache, TRUE)
      }
      outside_values[k] <- geom$labels && geom$type != "dot"
      if (geom$type == "bar" && identical(geom$label_position, "inside") && geom$labels) {
        values <- vals[[scales[[g$name]]$length$variable]]
        longest <- vapply(values[!is.na(values)], function(value) {
          parts <- bar_parts(scales[[g$name]]$length, value)
          max(parts$left, parts$right %or% 0)
        }, numeric(1))
        outside_values[k] <- any(th$cell_width * longest < value_w[k] + 1.2)
      }
      if (geom$labels && geom$type != "dot") {
        mark_w <- if (geom$type == "bar") th$cell_width else row_h * 1.23
        widths[k] <- max(widths[k], mark_w + if (outside_values[k]) value_w[k] + 1.6 else 0)
      }
      if (geom$type %in% c("text", "rank")) widths[k] <- max(widths[k], value_w[k] + 1.2)
      if (geom$type == "badge") widths[k] <- max(widths[k], value_w[k] + 2)
    }
    needed <- measure(g$name) + 1.8
    widths[idx] <- widths[idx] + max(0, needed - sum(widths[idx])) / length(idx)
  }
  meta_idx <- seq_along(meta)
  widths[meta_idx] <- widths[meta_idx] + max(0, measure(th$method_header) + 2 - sum(widths[meta_idx])) / length(meta)
  for (span in rev(spans)) {
    idx <- starts[span$first]:ends[span$last] + length(meta)
    needed <- measure(span$label) + 2
    widths[idx] <- widths[idx] + max(0, needed - sum(widths[idx])) / length(idx)
  }
  widths <- space_rotated_labels(widths, axes)
  table_w <- sum(widths)
  centres <- cumsum(widths) - widths / 2
  pad <- .8
  left <- pad + max(0, -(centres + axes$xmin))
  guides <- guide_layout(guide_list(scales, cfg),
                         if (cfg$position == "right") Inf else table_w,
                         if (cfg$position == "right") 1L else cfg$ncol, th$fontsize, measure, row_h)
  guide_w <- vapply(guides, function(row) {
    last <- row[[length(row)]]
    last$x + last$w
  }, numeric(1))
  hh <- row_h * 1.13
  depth <- max(lengths(lapply(groups, "[[", "parent")))
  body_top <- pad + (depth + 1) * hh + .45
  body_end <- body_top + nrow(plot$data) * row_h
  label_y <- body_end + .8
  label_end <- label_y + max(axes$bottom - axes$top)
  guide_top <- label_end + .45
  key_h <- max(row_h * .92, .94 * em)
  key_gap <- .25 * em
  guide_h <- 2.3 * em + key_gap + key_h + .8
  height <- if (length(guides)) guide_top + length(guides) * guide_h + pad else label_end + pad
  guide_left <- left
  width <- max(table_w, centres + axes$xmax, guide_w) + left + pad
  if (length(guides) && cfg$position == "top") {
    shift <- length(guides) * guide_h + .8
    body_top <- body_top + shift
    body_end <- body_end + shift
    label_y <- label_y + shift
    guide_top <- pad
    height <- label_end + shift + pad
  }
  header_shift <- if (length(guides) && cfg$position == "top") shift else 0
  if (length(guides) && cfg$position == "right") {
    guide_left <- left + table_w + 2.5
    guide_top <- body_top
    width <- max(left + table_w, left + max(centres + axes$xmax), guide_left + guide_w) + pad
    height <- max(label_end, guide_top + length(guides) * guide_h) + pad
  }
  list(cells = cells, scales = scales, th = th, groups = groups, meta = meta,
       metadata = metadata, text_columns = text_columns, icon_columns = icon_columns,
       outside_values = outside_values,
       labels = labels, widths = widths, value_w = value_w, left = left + c(0, cumsum(widths)),
       starts = starts + length(meta), ends = ends + length(meta),
       spans = spans, header_shift = header_shift, guide_left = guide_left, depth = depth, hh = hh, row_h = row_h, guide_h = guide_h, key_h = key_h, key_gap = key_gap,
       pad = pad, label_just = axes$just, label_offset = -axes$top, label_y = label_y, top = body_top, bottom = body_end, guide_top = guide_top,
       guides = guides, table_w = table_w, w = width, h = height)
}
