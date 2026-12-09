section_fixture <- function() {
  data.frame(id = c("A", "B", "A", "B", "C"), dataset = c("X", "X", "Y", "Y", "Y"),
             score = c(2, 4, 100, 50, NA), time = c(4, 1, 30, 60, 45))
}

test_that("dataset identity, sorting and scoring are section-specific", {
  d <- section_fixture()
  p <- benchplot(d, "id", order_by = "time", section = "dataset") +
    bench_group("Q", "score", "symbol") +
    bench_group("T", "time", "symbol", direction = "minimize")
  expect_equal(p$rows, c(2, 1, 3, 5, 4))
  x <- bench_data(p)
  expect_identical(p$data, d)
  expect_equal(x$method[1:5], c("B", "A", "A", "C", "B"))
  expect_equal(x$normalized[1:5], c(1, 0, 1, NA, 0))
  expect_equal(x$rank[1:5], c(1, 2, 1, NA, 2))
  expect_equal(x$normalized[6:10], c(1, 0, 1, .5, 0))
  expect_equal(x$section, rep(c("X", "X", "Y", "Y", "Y"), 2))
  q <- p + bench_group("Ranks", "score", fill = "rank")
  expect_equal(train_scales(q, bench_data(q))$Ranks$fill$domain, c(1, 3))
  expect_error(benchplot(rbind(d, d[1, ]), "id", section = "dataset"), "unique")
  d$dataset[1] <- NA
  expect_error(benchplot(d, "id", section = "dataset"), "non-missing")
  expect_error(bench_grob(p + bench_layout("matrix")), "unsectioned")
  expect_error(bench_grob(p + bench_layout("table")), "sectioned")
})

test_that("matrix positions transpose cells without changing scoring", {
  d <- data.frame(id = c("A", "B"), x = c(.2, .8), y = c(.5, NA), meta = c("yes", "no"))
  p <- benchplot(d, "id") + bench_annotation("meta", binary = TRUE) +
    bench_group("Criteria", c("x", "y"), "square", parent = "Assessment")
  q <- p + bench_layout("matrix", title = "Usability", strip_colours = c(Criteria = "red"))
  l <- bench_grob(q)$layout_spec
  expect_identical(bench_data(q), bench_data(p))
  expect_equal(l$axis_labels, c("A", "B"))
  expect_equal(l$row_labels, c("meta", "x", "y"))
  expect_equal(length(l$entries), 4)
  expect_equal(l$entries[[1]]$y, l$entries[[2]]$y)
  expect_gt(l$entries[[2]]$x, l$entries[[1]]$x)
  expect_gt(l$entries[[3]]$y, l$entries[[1]]$y)
  expect_equal(l$strips[[1]]$fill, "red")
  expect_length(l$strips, 2)
  expect_error(bench_grob(p + bench_layout("sectioned")), "section")
  expect_error(bench_grob(p + bench_layout("matrix", strip_colours = c(Other = "red"))), "Unknown group")
  expect_error(bench_layout(strip_colours = "red"), "names")
})

test_that("dataset bands and stripe numbering restart for each section", {
  p <- benchplot(section_fixture(), "id", section = "dataset") + bench_group("Q", "score", "symbol")
  l <- bench_grob(p)$layout_spec
  expect_equal(l$type, "sectioned")
  expect_equal(vapply(l$bands, "[[", character(1), "label"), c("X", "Y"))
  expect_equal(l$stripe_number, c(1, 2, 1, 2, 3))
  expect_gt(l$row_y[3] - l$row_y[2], 2 * l$row_h)
  expect_null(l[["title"]])
})

test_that("only compatible symbol channels form a combined desirability key", {
  p <- benchplot(data.frame(id = 1:3, x = c(0, .5, 1)), "id") + bench_group("Q", "x", "symbol")
  s <- train_scales(p, bench_data(p))
  expect_equal(s$Q$fill$aesthetic, "symbol")
  expect_equal(guide_labels(s$Q$fill), c("Worse", "", "", "", "", "Better"))
  expect_length(guide_list(s, bench_legend()), 1)
  q <- p + bench_scale_size("Q", breaks = c(0, .5, 1))
  expect_length(guide_list(train_scales(q, bench_data(q)), bench_legend()), 2)
  q <- benchplot(p$data, "id") + bench_group("Q", "x", "symbol", fill = "rank")
  expect_equal(train_scales(q, bench_data(q))$Q$fill$aesthetic, "fill")
  q <- p + bench_scale_fill("Q", title = "Explicit colour")
  expect_equal(train_scales(q, bench_data(q))$Q$fill$title, "Explicit colour")
  expect_error(bench_geom_symbol(threshold = 1.1), "at most 1")
  expect_error(bench_geom_symbol(threshold = 0), "positive")
})

test_that("symbol roundness and area vary continuously with score", {
  emitted <- list()
  rect <- function(x, y, w, h, fill, col, radius) {
    emitted[[length(emitted) + 1L]] <<- list(w = w, h = h, radius = radius, col = col)
  }
  circle <- function(x, y, area, fill) {
    emitted[[length(emitted) + 1L]] <<- list(circle_area = area)
  }
  values <- c(0, .2, .4, .6, .8, 1)
  for (score in values) draw_symbol(0, 0, score, "red", 1, 5, rect, circle, "blue")
  expect_gt(emitted[[1]]$circle_area, 0)
  glyphs <- emitted[-1L]
  roundness <- vapply(glyphs, function(g) g$radius / g$w, numeric(1))
  expect_true(all(diff(roundness) < 0))
  expect_gt(roundness[1], roundness[4])
  expect_equal(tail(roundness, 1), 0)
  area <- c(pi * (5 * .46)^2 * emitted[[1]]$circle_area,
    vapply(glyphs, function(g) g$w * g$h - (4 - pi) * g$radius^2, numeric(1)))
  expect_equal(area / (5 * .92)^2, .025 + .975 * values)
  expect_true(all(diff(area) > 0))
  expect_true(all(vapply(glyphs, function(g) g$w <= 5 * .92, logical(1))))
  expect_true(all(vapply(glyphs, function(g) g$col == "blue", logical(1))))
  # A custom threshold finishes the same continuous progression earlier.
  emitted <- list()
  for (score in c(.6 - 1e-8, .6, .6 + 1e-8)) {
    draw_symbol(0, 0, score, "red", .6, 5, rect, circle)
  }
  expect_equal(emitted[[2]]$radius, 0)
  expect_equal(emitted[[3]]$radius, 0)
  expect_lt(abs(emitted[[1]]$w - emitted[[2]]$w), 1e-6)
  expect_lt(emitted[[1]]$radius, 1e-6)
})

test_that("top axes remain inside the page for arbitrary angles and guide positions", {
  p <- benchplot(data.frame(id = c("A long method", "B"), x = c(1, 2)), "id") + bench_group("Q", "x", "square")
  for (angle in c(-120, -40, 0, 15, 40, 90, 180, 275)) {
    for (position in c("bottom", "top", "right")) {
      l <- bench_grob(p + bench_layout("matrix") + theme_bench(label_angle = angle) +
                       bench_legend(position = position))$layout_spec
      expect_gte(min(l$axis_x + l$axis$xmin), 0)
      expect_lte(max(l$axis_x + l$axis$xmax), l$w)
      expect_gte(min(l$axis_y + l$axis$top), 0)
      expect_lte(max(l$axis_y + l$axis$bottom), l$top)
    }
  }
})

test_that("alternate layouts render and export every existing geometry", {
  d <- data.frame(id = c("A", "B"), x = c(.2, NA), y = c(.9, .5), note = c("one", "two"))
  # Declare repeated input metrics in separate groups, as required by validation.
  p <- benchplot(d, "id") + bench_annotation("note")
  geoms <- list(bench_geom_bar(TRUE, label_position = "inside"), bench_geom_bubble(),
    bench_geom_square(TRUE), bench_geom_symbol(TRUE), bench_geom_heatmap(), bench_geom_text(),
    bench_geom_rank(), bench_geom_custom(function(cell) grid::rectGrob()))
  for (i in seq_along(geoms)) p <- p + bench_group(paste0("Q", i), "x", geoms[[i]])
  p <- p + bench_group("Icons", "note", bench_geom_icon(bench_icon(c(one = "Python", two = "R"))))
  for (type in c("matrix", "sectioned")) {
    q <- p
    if (type == "sectioned") {
      q$data$dataset <- c("X", "Y")
      q$section <- "dataset"
    }
    q <- q + bench_layout(type)
    for (ext in c("png", "pdf", "svg")) {
      skip_if(ext == "svg" && !requireNamespace("svglite", quietly = TRUE))
      path <- tempfile(fileext = paste0(".", ext))
      expect_no_error(bench_save(q, path))
      expect_gt(file.info(path)$size, 100)
      unlink(path)
    }
  }
})
