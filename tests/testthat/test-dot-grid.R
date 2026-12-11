test_that("dot grids render raw labels centred in equal-size marks", {
  d <- data.frame(Method = c("Linear", "Tree", "Ensemble"), Accuracy = c(0, .237, NA),
                  Precision = c(.1, .25, .57))
  p <- benchplot(d, "Method") + bench_group("Quality", c("Accuracy", "Precision"),
    decimals = c(Precision = 2))
  q <- p + bench_layout("dotgrid") + theme_bench(na_label = "missing")
  l <- bench_grob(q)$layout_spec
  shapes <- draw_style(q, l, 1)
  dots <- Filter(function(g) inherits(g, "circle"), shapes)
  labels <- Filter(function(g) inherits(g, "text"), shapes)
  expected <- c("0.000", "0.237", "0.10", "0.25", "0.57")
  values <- Filter(function(g) g$label %in% expected, labels)

  expect_identical(bench_data(q), bench_data(p))
  expect_identical(l$th$label_angle, -45)
  expect_null(l$scales$Quality$size)
  expect_length(dots, 5L)
  expect_equal(vapply(dots, function(g) as.numeric(g$r), numeric(1)), rep(l$dot_diameter / 2, 5L))
  expect_identical(vapply(values, `[[`, character(1), "label"), expected)
  expect_identical(lapply(values, `[[`, "x"), lapply(dots, `[[`, "x"))
  expect_identical(lapply(values, `[[`, "y"), lapply(dots, `[[`, "y"))
  expect_true(any(vapply(labels, function(g) g$label == "missing", logical(1))))
  dashed <- Filter(function(g) identical(g$gp$lty, "dashed"), shapes)
  expect_length(dashed, 1L)
  expect_equal(as.numeric(dashed[[1L]]$y0), l$row_y[-1L] - l$row_h / 2)
  expect_false(is.null(bench_grob(p)$layout_spec$scales$Quality$size))
})

test_that("dot grids respect palette, label and separator settings", {
  d <- data.frame(Method = "Tree", MetricWithALongName = .74)
  p <- benchplot(d, "Method") + bench_layout("dotgrid") +
    bench_group("Quality", "MetricWithALongName", bench_geom_bubble(labels = FALSE), palette = "Blues") +
    theme_bench(separators = FALSE, label_angle = -60)
  l <- bench_grob(p)$layout_spec
  shapes <- draw_style(p, l, 1)
  expect_identical(l$scales$Quality$fill$palette, palette_for("Blues"))
  expect_true(all(l$axis_x + l$axis$xmin >= l$pad - 1e-8))
  expect_true(all(l$axis_x + l$axis$xmax <= l$w))
  expect_false(any(vapply(shapes, function(g) identical(g$gp$lty, "dashed"), logical(1))))
  expect_false(any(vapply(shapes, function(g) identical(g$label, "0.740"), logical(1))))
})

test_that("trailing raw summary bars align to the divider and keep flat headings", {
  d <- data.frame(Method = c("A", "B"), Precision = c(.42, .6), Total = c(2.75, 3.5))
  p <- benchplot(d, "Method") + bench_layout("dotgrid") +
    bench_group("Quality", "Precision") +
    bench_group("Summary", "Total", bench_geom_bar(labels = TRUE, label_position = "inside"),
      length_by = "raw", labels = "Overall\nscore") +
    bench_legend(show = FALSE)
  l <- bench_grob(p)$layout_spec
  shapes <- draw_style(p, l, 1)
  bars <- Filter(function(g) inherits(g, "rect"), shapes)[-1L] # first rectangle is the background
  dashed <- Filter(function(g) identical(g$gp$lty, "dashed"), shapes)[[1L]]
  scores <- Filter(function(g) inherits(g, "text") && g$label %in% c("2.750", "3.500"), shapes)

  expect_identical(l$axis_angles, c(-45, 0))
  expect_equal(l$summary_left, l$panels[[2L]]$x)
  expect_equal(as.numeric(dashed$x1), l$summary_left)
  expect_length(bars, 2L)
  widths <- vapply(bars, function(g) as.numeric(g$width), numeric(1))
  expect_equal(widths / max(widths), d$Total / max(d$Total))
  expect_length(scores, 2L)
  expect_equal(vapply(scores, function(g) as.numeric(g$x), numeric(1)), l$summary_left + widths - .6)
})
