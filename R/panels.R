dotgrid_group <- function(group) {
  bubbles <- vapply(group$geoms, function(geom) geom$type == "bubble", logical(1))
  bars <- vapply(group$geoms, function(geom) geom$type == "bar", logical(1))
  selected <- bubbles | bars
  if (!any(selected)) return(group)
  group$geoms[selected] <- lapply(group$geoms[selected], function(geom) {
    if (geom$type == "bubble") {
      geom$type <- "dot"
      geom$channels <- "fill"
    }
    geom$decimals <- geom$decimals %or% 3L
    geom
  })
  if (!isTRUE(group$palette_explicit) && identical(group$palette, "Blues")) {
    palette <- c("#8F639E", "#BFA0C8", "#EBE5EF", "#DEF0DA", "#94CE8C")
    group$palette <- if (group$fill == "rank") rev(palette) else palette
  }
  group
}

# Align marks on method rows and train horizontal axes only where needed.
build_panel_layout <- function(plot, type) {
  if (!is.null(plot$section)) abort("The ", type, " layout requires unsectioned data.")
  dotgrid <- type == "dotgrid"
  if (dotgrid) plot$groups <- lapply(plot$groups, dotgrid_group)
  l <- build_table_layout(plot)
  l$type <- type
  box <- type == "boxplot"
  th <- l$th
  th$stripe <- plot$theme$stripe %or% FALSE
  th$border <- plot$theme$border %or% (type == "ridgeline")
  th$label_angle <- plot$theme$label_angle %or% if (dotgrid) -45 else 0
  if (dotgrid) th$line <- plot$theme$line %or% "#3B3B3B"
  l$th <- th
  em <- th$fontsize * 25.4 / 72
  previous <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(device)
    if (previous %in% grDevices::dev.list()) grDevices::dev.set(previous)
  })
  family <- if (th$family %in% names(grDevices::pdfFonts())) th$family else "Helvetica"
  measure <- function(x, size = th$fontsize) text_width(x, size, family)

  nmeta <- length(l$meta)
  geoms <- unlist(lapply(l$groups, "[[", "geoms"), recursive = FALSE)
  nmetrics <- length(geoms)
  metric_idx <- nmeta + seq_len(nmetrics)
  dots <- vapply(geoms, function(geom) geom$type == "dot", logical(1))
  bars <- vapply(geoms, function(geom) geom$type == "bar", logical(1))
  if (any(dots)) {
    l$dot_diameter <- max(1.65 * em, .86 * max(l$value_w[metric_idx[dots]]) + 1.35)
    l$row_h <- max(l$row_h, l$dot_diameter * 1.42)
    guide_key_h <- max(l$row_h * .92, l$key_h)
    l$guide_h <- l$guide_h + guide_key_h - l$key_h
    l$key_h <- guide_key_h
  }
  title <- plot$layout$title %or% if (box) th$method_header
  l$axis_labels <- l$labels[metric_idx]
  l$group_header_levels <- rep(l$depth, length(l$groups))
  if (!box) {
    for (i in seq_along(l$groups)) {
      group <- l$groups[[i]]
      level <- length(group$parent)
      index <- l$starts[i] - nmeta
      # Let a named distribution panel carry its own heading under a parent.
      repeats_label <- level > 0L && length(group$metrics) == 1L &&
        group$geoms[[1L]]$type == "distribution" && is.null(group$header_fill) &&
        group$name == gsub("\n", " ", l$axis_labels[index], fixed = TRUE)
      l$group_header_levels[i] <- if (repeats_label) NA_integer_ else level
    }
  }
  if (dotgrid && is.null(th$group_header_fill)) {
    plain <- vapply(l$groups, function(group) !length(group$parent) && is.null(group$header_fill), logical(1))
    l$group_header_levels[plain] <- NA_integer_
  }
  ax <- if (box) label_axes(l$axis_labels, th$label_angle, em, measure) else
    top_axes(l$axis_labels, th$label_angle, em, measure)
  l$axis_angles <- rep(th$label_angle, nmetrics)
  if (dotgrid && any(bars)) {
    l$axis_angles[bars] <- 0
    flat <- top_axes(l$axis_labels[bars], 0, em, measure)
    for (field in setdiff(names(ax), c("sn", "cs"))) ax[[field]][bars] <- flat[[field]]
  }
  l$axis <- ax
  l$panels <- vector("list", nmetrics)
  widths <- pmax(ax$slot + 1.2, l$value_w[metric_idx] + 2, l$row_h + 1)
  if (any(dots)) widths[dots] <- pmax(widths[dots], l$dot_diameter * 1.6)
  tick_angle <- if (box) 0 else 90
  tick_depth <- 0
  for (j in seq_len(nmetrics)) {
    geom <- geoms[[j]]
    k <- metric_idx[j]
    values <- l$cells[l$cells$column == j, , drop = FALSE]
    scale <- l$scales[[values$group[1L]]]$length
    panel <- list()
    if (dotgrid && bars[j]) {
      label_space <- if (isTRUE(l$outside_values[k])) l$value_w[k] + .8 else 0
      widths[j] <- max(widths[j], th$cell_width + label_space)
    } else if (geom$type == "distribution") {
      bounds <- plot$groups[[values$group[1L]]]$bounds[[values$metric[1L]]]
      panel <- distribution_panel(values$samples, bounds, geom$breaks, type, values$metric[1L])
      widths[j] <- max(widths[j], th$cell_width, em * if (box) 10 else 5.5)
    } else if (geom$type == "bar" && length(scale$breaks)) {
      panel <- list(ticks = scale$breaks, positions = vapply(scale$breaks, function(value) {
        parts <- bar_parts(scale, value)
        parts$left + (parts$gap %or% 0) + (parts$right %or% 0)
      }, numeric(1)))
    }
    panel$tick_labels <- format_value(panel$ticks, 5L)
    inset <- if (geom$type == "distribution" && box) l$row_h * .16 + .25 else .25
    if (length(panel$ticks)) {
      tick_widths <- vapply(panel$tick_labels, measure, numeric(1), size = th$fontsize * .82)
      tick_space <- if (box) tick_widths else rep(.9 * em, length(tick_widths))
      distance <- diff(panel$positions)
      separation <- (utils::head(tick_space, -1L) + utils::tail(tick_space, -1L)) / 2 + .6
      # Authors can request an arbitrary tick list. Avoid unbounded widths for
      # near-duplicate ticks and omit labels that cannot fit at draw time.
      needed <- min(42 * em, max(separation[distance > 0] / distance[distance > 0], 0))
      label_space <- if (isTRUE(l$outside_values[k])) l$value_w[k] + .8 else 0
      inset <- max(inset, max(tick_space) / 2 + .2)
      widths[j] <- max(widths[j], needed + 2 * inset + label_space,
                       th$cell_width + label_space)
      tick_depth <- max(tick_depth, if (box) em else max(tick_widths))
      panel$tick_space <- tick_space
    } else if (!geom$type %in% c("rank", "badge")) {
      widths[j] <- max(widths[j], th$cell_width)
    } else if (!is.null(plot$theme$cell_width)) {
      widths[j] <- max(widths[j], th$cell_width)
    }
    panel$inset <- inset
    panel$geom <- geom
    l$panels[[j]] <- panel
  }
  widths <- if (box) space_rotated_labels(widths, ax) else space_top_labels(widths, ax)
  if (dotgrid && nmetrics > 1L) {
    changes <- which(diff(l$axis_angles) != 0)
    widths[changes] <- pmax(widths[changes], 2 * ax$xmax[changes] + .8)
    widths[changes + 1L] <- pmax(widths[changes + 1L], -2 * ax$xmin[changes + 1L] + .8)
  }
  if (!dotgrid) widths <- pmax(widths, -2 * ax$xmin + .8, 2 * ax$xmax + .8)
  for (i in which(!is.na(l$group_header_levels))) {
    idx <- seq.int(l$starts[i], l$ends[i]) - nmeta
    widths[idx] <- widths[idx] + max(0, measure(l$groups[[i]]$name) + 1.8 - sum(widths[idx])) / length(idx)
  }
  for (span in rev(l$spans)) {
    idx <- seq.int(l$starts[span$first], l$ends[span$last]) - nmeta
    widths[idx] <- widths[idx] + max(0, measure(span$label) + 1.8 - sum(widths[idx])) / length(idx)
  }

  meta_headers <- c(title %or% "", l$meta[-1L])
  meta_w <- vapply(seq_len(nmeta), function(j) {
    col <- l$metadata[[j]]
    icons <- !vapply(col$icons, is.null, logical(1))
    max(measure(c(col$label[!icons], meta_headers[j])) + 2, if (any(icons)) l$row_h else 0)
  }, numeric(1))
  gap <- rep(if (box) 2.1 else 1, nmetrics)
  if (th$separators) {
    group_starts <- which(!is.na(l$group_header_levels))
    parent_starts <- vapply(l$spans, "[[", integer(1), "first")
    index <- l$starts[unique(c(group_starts, parent_starts))] - nmeta
    gap[index] <- gap[index] + 1.2
  }
  l$body_left <- l$pad
  left <- l$pad + sum(meta_w) + cumsum(gap) + c(0, utils::head(cumsum(widths), -1L))
  if (dotgrid) left <- left + max(0, l$pad - min(left + widths / 2 + ax$xmin))
  right_edge <- max(left + widths)
  l$table_w <- right_edge - l$body_left
  l$axis_x <- left + widths / 2
  if (dotgrid) right_edge <- max(right_edge, l$axis_x + ax$xmax)
  header_rows <- max(l$depth, l$group_header_levels + 1L, na.rm = TRUE)
  l$top <- l$pad + header_rows * l$hh + .65
  if (!box) l$top <- l$top + max(ax$bottom - ax$top) + .75
  l$row_y <- l$top + (seq_along(plot$rows) - .5) * l$row_h
  l$bottom <- l$top + length(plot$rows) * l$row_h
  l$axis_y <- if (box) l$bottom + tick_depth + 2.25 - ax$top else l$top - .65 - ax$bottom
  l$meta_header_y <- if (box) l$bottom + tick_depth + 2.25 + em * .575 else l$top - l$hh / 2
  l$stripe_number <- seq_along(plot$rows)
  l$row_labels <- character()
  l$meta_headers <- meta_headers
  l$meta_x <- l$pad + cumsum(meta_w) - meta_w / 2
  l$meta_w <- meta_w
  l$tick_angle <- tick_angle
  l$metadata_positions <- lapply(seq_len(nmeta), function(j) data.frame(j = j,
    r = seq_along(plot$rows), x = l$meta_x[j], y = l$row_y, w = meta_w[j]))
  l$entries <- unlist(lapply(seq_len(nmetrics), function(j) {
    panel <- l$panels[[j]]
    lapply(seq_along(plot$rows), function(r) list(column = j, row = r,
      x = left[j] + panel$inset, y = l$row_y[r], w = widths[j] - 2 * panel$inset,
      cache_column = metric_idx[j]))
  }), recursive = FALSE)
  for (j in seq_len(nmetrics)) {
    entry <- l$entries[[(j - 1L) * length(plot$rows) + 1L]]
    panel <- l$panels[[j]]
    panel$left <- left[j]
    panel$width <- widths[j]
    panel$x <- entry$x
    panel$track <- entry$w
    if (geoms[[j]]$type == "bar") {
      k <- metric_idx[j]
      panel$x <- panel$x + .12
      panel$track <- panel$track - .24 - if (isTRUE(l$outside_values[k])) l$value_w[k] + .8 else 0
    }
    l$panels[[j]] <- panel
  }
  if (dotgrid && any(!bars) && utils::tail(bars, 1L)) {
    l$summary_left <- l$panels[[max(which(!bars)) + 1L]]$x
  }
  cfg <- utils::modifyList(unclass(bench_legend()), plot$legend)
  l$guide_top <- l$bottom + tick_depth + 1.3
  if (box) l$guide_top <- l$guide_top + max(ax$bottom - ax$top) + 1.2
  l$guides <- guide_layout(guide_list(l$scales, cfg),
    if (cfg$position == "right") Inf else l$table_w,
    if (cfg$position == "right") 1L else cfg$ncol, th$fontsize, measure, l$row_h)
  guide_w <- vapply(l$guides, function(row) {
    last <- row[[length(row)]]
    last$x + last$w
  }, numeric(1))
  l$header_shift <- 0
  l$guide_left <- l$pad
  l$w <- max(right_edge, l$pad + guide_w) + l$pad
  l$h <- l$guide_top + length(l$guides) * l$guide_h + l$pad
  if (length(l$guides) && cfg$position == "right") {
    l$guide_left <- right_edge + 2.3
    l$h <- max(l$guide_top, l$top + length(l$guides) * l$guide_h) + l$pad
    l$guide_top <- l$top
    l$w <- l$guide_left + max(guide_w) + l$pad
  }
  if (length(l$guides) && cfg$position == "top") {
    shift <- length(l$guides) * l$guide_h + .8
    for (key in c("top", "bottom", "axis_y", "row_y", "meta_header_y")) l[[key]] <- l[[key]] + shift
    l$entries <- lapply(l$entries, function(e) { e$y <- e$y + shift; e })
    l$metadata_positions <- lapply(l$metadata_positions, function(e) { e$y <- e$y + shift; e })
    l$header_shift <- shift
    l$guide_top <- l$pad
  }
  l
}
