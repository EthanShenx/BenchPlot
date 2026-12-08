test_that("binary labels and colour mappings follow original values and sorted rows", {
  d <- data.frame(id = c("B", "A", "C"), stage = factor(c("One Stage", "Other", NA)),
                  gpu = c("YES", "no", NA), flag = c(1L, 0L, NA), x = 1:3)
  p <- benchplot(d, "id", "id") +
    bench_annotation("gpu", binary = TRUE) +
    bench_group("Setup", c("stage", "flag", "x"),
                list(bench_geom_text(colours = c("One Stage" = "#238B45")),
                     bench_geom_text(binary = TRUE), bench_geom_bubble(FALSE)))
  l <- build_layout(p)
  expect_identical(l$metadata[[2]]$label, c("-", "+", "NA"))
  expect_identical(l$text_columns[[3]]$label, c("Other", "One Stage", "NA"))
  expect_identical(l$text_columns[[3]]$ink, c("black", "#238B45", "black"))
  expect_identical(l$text_columns[[4]]$label, c("-", "+", "NA"))
  cells <- bench_data(p)
  expect_identical(cells$raw_text[1:3], c("Other", "One Stage", NA_character_))
  expect_true(all(is.na(cells$rank[1:3])))
  expect_true(is.numeric(cells$raw))
  expect_equal(cells$raw[cells$metric == "x"], c(2, 1, 3))
  expect_identical(p$data, d)
  q <- benchplot(d, "id") + bench_annotation("stage", colours = c("One Stage" = "green")) +
    bench_group("Quality", "x")
  expect_identical(build_layout(q)$metadata[[2]]$ink, c("green", "black", "black"))
  expect_error(build_layout(p + bench_annotation("stage", binary = TRUE)), "binary value")
  expect_error(bench_geom_text(colours = "red"), "Names")
})

test_that("the omitted interval is shared, labelled and leaves raw scores intact", {
  d <- data.frame(id = letters[1:5], x = c(0, 10, 90, 100, NA))
  p <- benchplot(d, "id") + bench_group("G", "x", bench_geom_bar(TRUE), length_by = "raw")
  broken <- p + bench_scale_length("G", omit = c(10, 90))
  l <- build_layout(broken)
  s <- l$scales$G$length
  expect_identical(bench_data(broken), bench_data(p))
  expect_match(l$labels[2], "// 10-90", fixed = TRUE)
  expect_equal(bar_parts(s, 0), list(left = 0))
  expect_equal(bar_parts(s, 10), list(left = .44))
  expect_equal(bar_parts(s, 90), list(left = .44, gap = .12, right = 0))
  expect_equal(bar_parts(s, 100), list(left = .44, gap = .12, right = .44))
  expect_equal(s$breaks, c(0, 100))
  expect_error(build_layout(p + bench_scale_length("G", omit = c(5, 50))), "endpoint")
  expect_error(build_layout(p + bench_scale_length("G", omit = c(5, 110))), "inside")
  expect_error(build_layout(p + bench_scale_length("G", omit = c(10, 90), breaks = 50)), "guide break")
})

test_that("arbitrary rotations fit inside the canvas and labels claim space only when drawn", {
  d <- data.frame(id = c("A", "B"), x = c(123456789, 999999999))
  p <- benchplot(d, "id") + bench_group("G", "x", labels = "Long measurement\n(seconds)")
  for (angle in c(-90, -32.5, 0, .5, 37, 90, 157, 270)) {
    l <- build_layout(p + theme_bench(label_angle = angle))
    expect_true(all(is.finite(c(l$w, l$h, l$label_y))))
    expect_gt(l$guide_top, l$label_y)
  }
  expect_equal(build_layout(p + theme_bench(label_angle = 37))$w,
               build_layout(p + theme_bench(label_angle = 397))$w)
  expect_error(theme_bench(label_angle = "30"), "numeric")
  expect_error(theme_bench(label_angle = Inf), "finite")
  expect_false(bench_geom_bar()$labels)
  expect_true(bench_geom_bubble()$labels)
  for (geom in list(bench_geom_bar, bench_geom_bubble)) {
    table_width <- function(labels) {
      q <- benchplot(d, "id") + bench_group("G", "x", geom(labels))
      build_layout(q)$table_w
    }
    expect_lt(table_width(FALSE), table_width(TRUE))
  }
})

test_that("drawn cells honour original labels and show only requested numbers", {
  d <- data.frame(id = c("A", "B"), stage = c("One Stage", "Other"),
                  gpu = c(TRUE, FALSE), a = c(.17, .28), b = c(.42, .53),
                  t = c(7, 999), count = c(31, 65))
  p <- benchplot(d, "id") + bench_annotation("gpu", binary = TRUE) +
    bench_group("Stage", "stage", bench_geom_text(c("One Stage" = "#238B45"))) +
    bench_group("Quality", c("a", "b"), list(bench_geom_bubble(), bench_geom_bubble(FALSE))) +
    bench_group("Time", "t", bench_geom_bar(TRUE), length_by = "raw") +
    bench_scale_length("Time", omit = c(10, 950)) +
    bench_group("Count", "count", bench_geom_bar()) + bench_legend(show = FALSE) +
    theme_bench(label_angle = -23.5)
  grobs <- draw_table(p, build_layout(p), 1)
  texts <- Filter(function(g) inherits(g, "text"), grobs)
  labels <- vapply(texts, "[[", character(1), "label")
  expect_true(all(c("+", "-", "0.17", "0.28", "7", "999") %in% labels))
  expect_false(any(c("0.42", "0.53", "31", "65") %in% labels))
  expect_equal(texts[[match("One Stage", labels)]]$gp$col, "#238B45")
  expect_equal(texts[[match("Other", labels)]]$gp$col, "black")
  expect_equal(texts[[match("gpu", labels)]]$rot, 336.5)
})
