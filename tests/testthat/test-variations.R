variation_plot <- function(geom = "bubble") {
  benchplot(data.frame(id = c("A", "B", "C"), x = c(.126, .785, NA),
                       y = c(.24, .91, .63)), "id") +
    bench_group("Quality", c("x", "y"), geom, bounds = list(x = c(0, 1), y = c(0, 1)))
}

test_that("neutral intensity and the four blue-grey backgrounds render without changing data", {
  p <- variation_plot()
  original <- build_layout(p)
  expect_identical(original$th$stripe_fill, "#D9D9D9")
  shades <- c(grey(0.65), grey(0.9), "#E5E5E9", "#C5CAD7", "#96A0B3", "#6E788D")
  for (shade in shades) {
    q <- p + theme_bench(stripe_fill = shade)
    l <- build_layout(q)
    expect_identical(l$th$stripe_fill, shade)
    expect_equal(l$cells, original$cells)
    backgrounds <- Filter(function(x) inherits(x, "rect") &&
      identical(x$gp$fill, shade) &&
      isTRUE(all.equal(as.numeric(x$width), l$table_w)), draw_table(q, l, 1))
    expect_length(backgrounds, 2L)
  }
  expect_s3_class(theme_bench(stripe_fill = "#c5cad7"), "bench_theme")
  expect_error(theme_bench(stripe_fill = "red"), "neutral grey or one of")
  expect_error(theme_bench(stripe_fill = "#C5CAD8"), "neutral grey or one of")
  q <- p + theme_bench(stripe_fill = "#C5CAD7") + theme_bench(fontsize = 8)
  expect_identical(build_layout(q)$th$stripe_fill, "#C5CAD7")
})

test_that("headers and missing cells have independent style controls", {
  p <- variation_plot() + theme_bench(header_style = "dark", header_radius = .8,
                                     na_label = "", na_colour = "#CB181D")
  l <- build_layout(p)
  shapes <- draw_table(p, l, 1)
  titles <- Filter(function(x) inherits(x, "text") && identical(x$label, "Quality"), shapes)
  expect_equal(titles[[1]]$gp$col, "white")
  expect_equal(l$th$header_radius, .8)
  for (label in c("NA", "-", "x", "")) {
    q <- p + theme_bench(na_label = label)
    text <- Filter(function(x) inherits(x, "text") && identical(x$label, label),
                   draw_table(q, build_layout(q), 1))
    expect_true(any(vapply(text, function(x) identical(x$gp$col, "#CB181D"), logical(1))))
  }
  expect_error(theme_bench(header_radius = -1), "non-negative")
})

test_that("per-metric formatting controls numeric cells and bar labels", {
  p <- variation_plot(bench_geom_bar(TRUE)) +
    bench_scale_length("Quality", limits = c(0, 1))
  p <- p + bench_group("Exact", "y", "text", decimals = 1)
  p$groups$Quality$geoms[[1]]$decimals <- 3
  l <- build_layout(p)
  expect_equal(cell_values(.126, l$groups[[1]]$geoms[[1]], l$th), "0.126")
  expect_equal(l$text_columns[[4]]$label, c("0.2", "0.9", "0.6"))
  q <- benchplot(data.frame(id = 1, a = .1234, b = .9876), "id") +
    bench_group("G", c("a", "b"), decimals = c(a = 1, b = 3))
  expect_equal(vapply(q$groups$G$geoms, "[[", numeric(1), "decimals"), c(1, 3))
  expect_error(bench_group("G", "x", decimals = c(y = 1)), "Unknown metric")
})

test_that("inside labels use readable ink and short bars fall back outside", {
  p <- variation_plot(bench_geom_bar(TRUE, label_position = "inside", radius = .6))
  l <- build_layout(p)
  shapes <- draw_table(p, l, 1)
  texts <- Filter(function(x) inherits(x, "text") && identical(x$label, "0.785"), shapes)
  expect_equal(texts[[1]]$just, "centre")
  expect_equal(texts[[1]]$gp$col, contrast_ink(mapped_colour(l$scales$Quality$fill, .785)))
  short <- Filter(function(x) inherits(x, "text") && identical(x$label, "0.126"), shapes)
  expect_equal(short[[1]]$just, "right")
  expect_equal(bench_data(p), bench_data(variation_plot("bar")))
})

test_that("guide placement moves whole sections without changing data", {
  p <- variation_plot()
  bottom <- build_layout(p)
  top <- build_layout(p + bench_legend(position = "top"))
  right <- build_layout(p + bench_legend(position = "right"))
  expect_equal(top$cells, bottom$cells)
  expect_equal(right$cells, bottom$cells)
  expect_lt(top$guide_top, top$top)
  expect_gt(top$top, bottom$top)
  expect_gt(right$guide_left, tail(right$left, 1))
  expect_equal(top$widths, bottom$widths)
  expect_equal(right$widths, bottom$widths)
})

test_that("palette selection, reversal and interpolation use the trained key", {
  p <- variation_plot() + bench_scale_fill("Quality", palette_range = c(3, 7),
                                           reverse = TRUE, mapping = "continuous")
  s <- train_scales(p, bench_data(p))$Quality$fill
  expect_equal(s$palette, RColorBrewer::brewer.pal(9, "Blues")[3:7])
  expect_equal(mapped_colour(s, c(0, 1)), c("#C6DBEFFF", "#2171B5FF"))
  expect_false(mapped_colour(s, .13) %in% s$palette)
  s$mapping <- "discrete"
  expect_true(all(mapped_colour(s, seq(0, 1, .1)) %in% s$palette))
  expect_error(build_layout(variation_plot() + bench_scale_fill("Quality", palette_range = c(1, 20))),
               "exceeds")
})

test_that("icons replace cells, retain aspect ratio and preserve raw inputs", {
  skip_if_not_installed("png")
  path <- tempfile(fileext = ".png")
  png::writePNG(array(1, c(8, 16, 4)), path)
  d <- data.frame(id = c("A", "B"), kind = c("CPU", NA), score = c(1, 2))
  p <- benchplot(d, "id") + bench_annotation("kind", icons = c(CPU = path)) +
    bench_group("Output", "kind", bench_geom_icon(c(CPU = path))) +
    bench_group("Score", "score")
  l <- build_layout(p)
  shapes <- draw_table(p, l, 1)
  icons <- Filter(function(x) inherits(x, "rastergrob"), shapes)
  expect_length(icons, 2)
  expect_equal(as.numeric(icons[[1]]$width) / as.numeric(icons[[1]]$height), 2)
  expect_equal(p$data, d)
  expect_equal(l$cells$raw_text[1:2], c("CPU", NA))
  expect_error(bench_geom_icon(c(CPU = "absent.png")), "does not exist")
  unlink(path)
  expect_error(build_layout(p), "does not exist")
})

test_that("discrete guide bins match nearest-swatch boundaries", {
  l <- build_layout(variation_plot() +
    bench_scale_fill("Quality", palette_range = c(3, 7), mapping = "discrete"))
  swatches <- l$scales$Quality$fill$palette
  widths <- numeric()
  capture <- function(x, y, w, h, fill, ...) {
    if (!is.na(fill) && is.character(fill) && fill %in% swatches) widths <<- c(widths, w)
  }
  draw_guides(l, capture, function(...) NULL, function(...) NULL, function(...) NULL)
  expect_equal(widths / sum(widths), c(.125, .25, .25, .25, .125))
})
