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
