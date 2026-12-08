format_value <- function(x, digits) {
  vapply(x, function(v) format(signif(v, digits), trim = TRUE), character(1), USE.NAMES = FALSE)
}

# Conservative nominal widths in millimetres; nchar(width) includes wide glyphs.
text_width <- function(x, fontsize) {
  lines <- unlist(strsplit(as.character(x[!is.na(x)]), "\n", fixed = TRUE))
  max(0, nchar(lines, type = "width")) * fontsize * .235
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

guide_layout <- function(guides, width, ncol, theme) {
  rows <- list()
  line <- list()
  used <- 0
  for (s in guides) {
    ticks <- format_value(s$breaks, 4)
    w <- max(35, text_width(s$title, theme$fontsize * .86) + 5,
             (max(7, text_width(ticks, theme$fontsize * .8) + 4)) * length(ticks))
    if (length(line) && (length(line) >= ncol || used + w > width)) {
      rows[[length(rows) + 1L]] <- line
      line <- list()
      used <- 0
    }
    line[[length(line) + 1L]] <- list(scale = s, x = used, w = w)
    used <- used + w + 5
  }
  if (length(line)) rows[[length(rows) + 1L]] <- line
  rows
}

build_layout <- function(plot) {
  cells <- bench_data(plot)
  scales <- train_scales(plot, cells)
  th <- utils::modifyList(unclass(theme_bench()), plot$theme)
  cfg <- utils::modifyList(unclass(bench_legend()), plot$legend)
  meta <- c(plot$method, plot$annotations)
  meta_w <- vapply(meta, function(k) {
    max(12, text_width(c(k, as.character(plot$data[[k]]), th$na_label), th$fontsize) + 5)
  }, numeric(1))
  groups <- unname(plot$groups)
  spans <- header_spans(groups)
  group_widths <- lengths(lapply(groups, "[[", "metrics"))
  ends <- cumsum(group_widths)
  starts <- ends - group_widths + 1L
  metric_labels <- unlist(lapply(groups, function(g) {
    ifelse(g$direction == "minimize", paste0(g$labels, " (min)"), g$labels)
  }), use.names = FALSE)
  theta <- th$label_angle * pi / 180
  label_w <- vapply(metric_labels, text_width, numeric(1), fontsize = th$fontsize * .9)
  line_h <- th$fontsize * .45 * lengths(strsplit(metric_labels, "\n", fixed = TRUE))
  metric_w <- pmax(th$cell_width, label_w * cos(theta) + line_h * sin(theta) + 4,
                   th$row_height * .8 + 4)
  label_h <- max(6, label_w * sin(theta) + line_h * cos(theta) + 4)
  for (i in seq_along(groups)) {
    g <- groups[[i]]
    idx <- starts[i]:ends[i]
    for (j in seq_along(idx)) {
      geom <- g$geoms[[j]]
      vals <- cells[cells$column == idx[j], ]
      txt <- if (geom$type == "rank") vals$rank else vals$raw
      tw <- text_width(c(format_value(txt, th$digits), th$na_label), th$fontsize)
      if (geom$labels) metric_w[idx[j]] <- max(metric_w[idx[j]], tw + th$cell_width + 6)
      if (geom$type %in% c("text", "rank")) metric_w[idx[j]] <- max(metric_w[idx[j]], tw + 4)
    }
    needed <- text_width(g$name, th$fontsize) + 7
    metric_w[idx] <- metric_w[idx] + max(0, needed - sum(metric_w[idx])) / length(idx)
  }
  for (span in rev(spans)) {
    idx <- starts[span$first]:ends[span$last]
    needed <- text_width(span$label, th$fontsize) + 7
    metric_w[idx] <- metric_w[idx] + max(0, needed - sum(metric_w[idx])) / length(idx)
  }
  widths <- c(meta_w, metric_w)
  table_w <- sum(widths)
  guides <- guide_layout(guide_list(scales, cfg), table_w, cfg$ncol, th)
  guide_w <- vapply(guides, function(row) {
    last <- row[[length(row)]]
    last$x + last$w
  }, numeric(1))
  pad <- 4
  width <- max(table_w, guide_w) + 2 * pad
  hh <- max(7, th$fontsize * .7)
  row_h <- max(th$row_height, th$fontsize * .52)
  guide_h <- max(15, row_h * .72 + th$fontsize * .95 + 3)
  depth <- max(lengths(lapply(groups, "[[", "parent")))
  body_top <- pad + (depth + 1) * hh + label_h
  body_end <- body_top + nrow(plot$data) * row_h
  height <- body_end + pad + if (length(guides)) 3 + length(guides) * guide_h else 0
  list(cells = cells, scales = scales, th = th, groups = groups, meta = meta,
       labels = metric_labels, widths = widths, left = pad + c(0, cumsum(widths)),
       starts = starts + length(meta), ends = ends + length(meta),
       spans = spans, depth = depth, hh = hh, row_h = row_h, guide_h = guide_h,
       pad = pad, label_h = label_h, top = body_top, bottom = body_end,
       guides = guides, table_w = table_w, w = width, h = height)
}
