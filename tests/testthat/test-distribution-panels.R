test_that("distribution panels keep runs, method order, and raw axes", {
  d <- data.frame(Method = c("A", "B", "C", "D"), Rank = c(2, 1, 3, NA),
                  Seconds = c(0, 5, 8, NA))
  d$Score <- list(c(0, .1, .1, .2, .9, NA), c(.4, .6, .8), .5, NULL)
  p <- benchplot(d, "Method", order_by = "Rank") +
    bench_group("Quality", "Score", bench_geom_distribution(breaks = c(0, .5, 1)),
                bounds = list(Score = c(0, 1))) +
    bench_group("Speed", "Seconds", "bar", length_by = "raw") +
    bench_group("Summary", "Rank", "badge")
  cells <- bench_data(p)
  scores <- cells[cells$metric == "Score", ]
  expect_identical(p$data, d)
  expect_identical(scores$method, c("B", "A", "C", "D"))
  expect_equal(scores$raw, c(.6, .1, .5, NA))
  expect_identical(scores$samples[[2]], d$Score[[1]])
  expect_error(bench_grob(p), "Distribution geometry requires")

  box <- bench_grob(p + bench_layout("boxplot"))$layout_spec
  ridge <- bench_grob(p + bench_layout("ridgeline"))$layout_spec
  expect_equal(box$panels[[1]]$positions, c(0, .5, 1))
  expect_equal(ridge$panels[[1]]$positions, box$panels[[1]]$positions)
  expect_equal(box$panels[[1]]$marks[[2]]$whiskers, c(0, .2))
  expect_equal(length(box$panels[[1]]$marks[[2]]$x), 5L)
  expect_equal(ridge$panels[[1]]$marks[[2]]$median, .1)
  expect_null(ridge$panels[[1]]$marks[[3]]$height)
  expect_null(ridge$panels[[1]]$marks[[4]])
  expect_equal(max(ridge$panels[[1]]$marks[[2]]$height,
                   ridge$panels[[1]]$marks[[1]]$height), 1)
  expect_equal(box$panels[[2]]$ticks, c(0, 4, 8))
  expect_length(box$panels[[3]]$ticks, 0L)
  expect_equal(vapply(box$entries[1:4], `[[`, numeric(1), "y"), box$row_y)
})

test_that("invalid run vectors and axis bounds identify their metric", {
  d <- data.frame(Method = c("A", "B"), Score = c(0, 1))
  add_runs <- function(runs) {
    d$Score <- runs
    benchplot(d, "Method") + bench_layout("ridgeline")
  }
  p <- benchplot(d, "Method")
  expect_error(p + bench_group("Quality", "Score", "distribution"), "list column")
  expect_error(add_runs(list(c(.3, Inf), NULL)) + bench_group("Quality", "Score", "distribution"),
               "Score.*input row 1")
  expect_error(add_runs(list(.3, 2)) + bench_group("Quality", "Score", "distribution",
    bounds = list(Score = c(0, 1))), "Score.*input row 2.*outside bounds")
  q <- add_runs(list(.3, .9)) + bench_group("Quality", "Score", bench_geom_distribution(breaks = c(0, 1)))
  expect_error(bench_grob(q), "Distribution breaks outside axis bounds for 'Score'")
  missing <- add_runs(list(c(NA, NA), numeric())) + bench_group("Quality", "Score", "distribution")
  expect_true(all(is.na(bench_data(missing)$raw)))
  expect_null(bench_grob(missing)$layout_spec$panels[[1]]$ticks)
})

test_that("summary squares use an independent and reversible area scale", {
  d <- data.frame(Method = c("A", "B", "C"), Rank = c(2, 1, 3), Spread = c(0, 2, NA))
  p <- benchplot(d, "Method") + bench_layout("ridgeline") +
    bench_group("Summary", "Rank", bench_geom_square(size_column = "Spread"), fill = "raw", size = "raw") +
    bench_scale_size("Summary", reverse = TRUE) + bench_scale_size("Summary", limits = c(0, 4))
  cells <- bench_data(p)
  scales <- bench_grob(p)$layout_spec$scales$Summary
  expect_equal(cells$raw, d$Rank)
  expect_equal(cells$size_value, d$Spread)
  expect_equal(scales$fill$domain, c(1, 3))
  expect_equal(scales$size$domain, c(0, 4))
  expect_equal(mapped_fraction(scales$size, cells$size_value), c(1, .5, NA))
  for (type in c("table", "matrix", "boxplot", "ridgeline")) {
    pdf <- tempfile(fileext = ".pdf")
    expect_identical(bench_save(p + bench_layout(type), pdf), pdf)
    unlink(pdf)
  }
})

test_that("both new templates export their example with vector marks", {
  e <- new.env()
  sys.source(system.file("examples", "distribution-panels.R", package = "BenchPlot", mustWork = TRUE), e)
  ridge <- bench_grob(e$benchmark_ridgelines)$layout_spec
  expect_true(all(is.na(ridge$group_header_levels[1:4])))
  scales <- lapply(ridge$scales[1:4], `[[`, "fill")
  darkest <- character(length(scales))
  for (i in seq_along(scales)) {
    scale <- scales[[i]]
    expect_identical(scale$variable, "raw")
    expect_equal(scale$domain, c(0, 1))
    medians <- sort(ridge$cells$raw[ridge$cells$column == i])
    colours <- mapped_colour(scale, c(0, medians, 1))
    expect_true(all(diff(colSums(grDevices::col2rgb(colours))) <= 0))
    darkest[i] <- utils::tail(colours, 1)
  }
  expect_length(unique(darkest), 4L)
  for (p in e$panel_examples) {
    for (ext in c("pdf", "svg", "png")) {
      file <- tempfile(fileext = paste0(".", ext))
      expect_identical(bench_save(p, file, dpi = 90), file)
      expect_gt(file.size(file), 0)
      unlink(file)
    }
  }
})
