test_that("nested spans compare their complete ancestry", {
  group <- function(name, path) bench_group(name, "x", parent = path)
  gs <- list(group("A", c("I", "Same")), group("B", c("I", "Same")),
             group("C", c("II", "Same")), group("D", character()))
  spans <- header_spans(gs)
  expect_equal(vapply(spans, "[[", integer(1), "first"), c(1L, 3L, 1L, 3L))
  expect_equal(vapply(spans, "[[", integer(1), "last"), c(2L, 3L, 2L, 3L))
})

test_that("all glyphs render and custom cells receive aligned values", {
  d <- data.frame(id = c("b", "a"), x = c(2, NA), y = c(3, 4), note = c(NA, "ok"))
  received <- list()
  custom <- bench_geom_custom(function(cell) {
    received[[length(received) + 1L]] <<- cell
    grid::textGrob("x")
  }, channels = "size")
  p <- benchplot(d, "id", "id") + bench_annotation("note") +
    bench_group("One", c("x", "y"), list(custom, bench_geom_bar(TRUE)), parent = "Main") +
    bench_group("Two", c("x", "y"), list(bench_geom_bubble(TRUE), "heatmap"), parent = "Main") +
    bench_group("Three", c("x", "y"), c("rank", "text")) + theme_bench(border = TRUE)
  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  tryCatch(print(p), finally = grDevices::dev.off())
  expect_gt(file.size(path), 0)
  expect_length(received, 1)
  expect_equal(received[[1]]$raw, 2)
  expect_equal(received[[1]]$method, "b")
  expect_equal(received[[1]]$area, .5)
  expect_equal(received[[1]]$row, 2)
})

test_that("all-missing group still draws", {
  p <- benchplot(data.frame(id = 1, x = NA_real_), "id") +
    bench_group("Missing", "x", size = "raw", fill = "raw")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(print(p))
})

test_that("the reference layout puts every column label and legend below the body", {
  d <- data.frame(id = c("First configuration", "Second configuration"), kind = c("X", "Y"),
                  x = 0:1, y = 1:0)
  p <- benchplot(d, "id") + bench_annotation("kind") +
    bench_group("G", c("x", "y"), c("bar", "bubble"))
  l <- build_layout(p)
  expect_equal(l$labels, c("id", "kind", "x", "y"))
  expect_equal(l$th$label_angle, 90)
  expect_equal(l$th$stripe_fill, RColorBrewer::brewer.pal(9, "Greys")[3])
  expect_error(theme_bench(stripe_fill = "blue"), "neutral grey")
  expect_lt(l$top, 2 * l$row_h)
  expect_gt(l$label_y, l$bottom)
  expect_gt(l$guide_top, l$label_y)
  expect_length(l$guides, 1)
  expect_equal(vapply(l$guides[[1]], function(x) x$scale$aesthetic, character(1)), c("fill", "size"))
  expect_equal(l$guides[[1]][[1]]$scale$breaks, seq(0, 1, .2))
  expect_true(all(mapped_colour(l$scales$G$fill, seq(0, 1, .025)) %in%
                    RColorBrewer::brewer.pal(9, "Blues")))
  explicit <- p + bench_scale_length("G", show = TRUE)
  expect_length(guide_list(train_scales(explicit, bench_data(explicit)), bench_legend()), 3)
})
