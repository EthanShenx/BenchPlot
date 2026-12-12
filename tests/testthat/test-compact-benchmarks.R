test_that("compact section layouts place labels, headers and rules around the same rows", {
  d <- data.frame(Dataset = rep(c("Batch A", "Batch B"), each = 3),
                  Method = rep(LETTERS[1:3], 2), Mode = rep(c("On", "Off"), 3),
                  Score = c(0, .9, .3, .6, .9, NA), Cost = c(.1, .8, .4, .5, .3, .7))
  p <- benchplot(d, "Method", section = "Dataset") + bench_annotation("Mode") +
    bench_group("Model\nquality", "Score") +
    bench_group("Cost", "Cost", bench_geom_bar(height = .5))
  q <- p + bench_layout(section_labels = "left", metric_labels = "bottom", group_headers = "fill",
    group_rules = "dashed", metadata_headers = TRUE, section_colours = c("Batch A" = "blue")) +
    theme_bench(label_angle = 47) + bench_legend(position = "top")
  l <- bench_grob(q)$layout_spec
  expect_identical(l$axis_labels, c("Mode", "Score", "Cost"))
  expect_true(all(l$axis_y + l$axis$top > l$bottom))
  expect_true(all(l$axis_y + l$axis$bottom < l$h))
  expect_equal(l$section_rules, l$top + 3 * l$row_h)
  expect_equal(vapply(l$side_labels, `[[`, numeric(1), "y"), c(mean(l$row_y[1:3]), mean(l$row_y[4:6])))
  expect_identical(vapply(l$side_labels, `[[`, character(1), "col"), c("blue", "black"))
  expect_length(l$bands, 0L)
  expect_length(l$group_headers, 2L)
  expect_length(Filter(function(g) identical(g$gp$lty, "dashed"), draw_style(q, l, 1)), 2L)
  expect_identical(bench_data(p), bench_data(q))

  single <- benchplot(d[1:3, ], "Method") + bench_annotation("Mode") +
    bench_group("Score", "Score")
  expect_error(bench_grob(single + bench_layout("sectioned")), "section_labels")
  single <- single + bench_layout("sectioned", section_labels = "none", metadata_headers = TRUE)
  l <- bench_grob(single)$layout_spec
  expect_length(l$side_labels, 0L)
  expect_length(l$bands, 0L)
  expect_true(all(l$axis_y + l$axis$bottom < l$top))
})

test_that("bubble ranges, rank labels and square badges reflect the trained scores", {
  d <- data.frame(Method = LETTERS[1:4], Loss = c(.9, .1, .1, NA))
  p <- benchplot(d, "Method") +
    bench_group("Loss", "Loss", bench_geom_bubble(labels = FALSE, rank_labels = 1),
                bounds = list(Loss = c(.1, .9)), direction = "minimize", fill = "rank") +
    bench_group("Badge", "Loss", bench_geom_rank(boxed = TRUE),
                direction = "minimize", fill = "rank") +
    bench_scale_size("Loss", area_range = c(.25, .81)) + bench_legend(show = FALSE) +
    theme_bench(stripe = FALSE)

  for (plot in list(p, p + bench_layout("sectioned", section_labels = "none"))) {
    l <- bench_grob(plot)$layout_spec
    shapes <- draw_table(plot, l, 1)
    circles <- Filter(function(g) inherits(g, "circle"), shapes)
    labels <- Filter(function(g) inherits(g, "text") && identical(g$label, "1"), shapes)
    expect_length(circles, 3L)
    radii <- vapply(circles, function(g) as.numeric(g$r), numeric(1))
    expect_equal(radii / (l$row_h * .46), c(.5, .9, .9))
    expect_length(labels, 4L)
    expect_equal(sum(vapply(labels, function(g) identical(g$x, circles[[2L]]$x), logical(1))), 2L)
    boxes <- Filter(function(g) inherits(g, "rect") &&
      isTRUE(all.equal(as.numeric(g$height), l$row_h * .78)), shapes)
    expect_length(boxes, 3L)
    expect_true(all(vapply(boxes, function(g) identical(g$height, g$width), logical(1))))
    expect_equal(guide_glyph_widths(l$scales$Loss$size, l$row_h)[c(1, 5)], l$row_h * .92 * c(.5, .9))
  }

  expect_error(bench_geom_bubble(rank_labels = 2.5), "positive integer")
  expect_error(bench_scale_size("Loss", area_range = c(.9, .3)), "nondecreasing")
  expect_error(bench_geom_bar(height = 1.3), "at most 1")
})
