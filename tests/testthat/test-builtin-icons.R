test_that("bundled logo paths support aliases and preserve data labels", {
  catalogue <- bench_icons()
  expect_equal(nrow(catalogue), 14L)
  expect_false(anyDuplicated(catalogue$name) > 0L)
  expect_false(anyNA(catalogue))
  expect_true(all(file.exists(catalogue$png)))
  expect_true(all(file.exists(catalogue$svg)))
  expect_true(all(grepl("^[0-9a-f]{64}$", catalogue$sha256)))
  labels <- c("Python", "Bash", "R", "C++", "JS", "TS", "golang", "F90")
  paths <- bench_icon(labels)
  expect_identical(names(paths), labels)
  expect_identical(unname(basename(paths)),
                   c("python.png", "bash.png", "r.png", "cpp.png", "javascript.png",
                     "typescript.png", "go.png", "fortran.png"))
  expect_identical(names(bench_icon(c("Python 3" = "py", "GNU Bash" = "bash"))),
                   c("Python 3", "GNU Bash"))
  expect_identical(unname(bench_icon(" PYTHON ", "svg")), catalogue$svg[catalogue$name == "python"])
  expect_error(bench_icon("not-a-language"), "bench_icons")
  expect_error(bench_icon(NA_character_), "non-empty strings")
  expect_error(bench_icon(character()), "non-empty strings")
  expect_error(bench_icon("R", "jpeg"), "arg")
  expect_true(file.exists(system.file("icons", "NOTICE", package = "BenchPlot")))
  expect_true(all(file.exists(system.file("icons", "licenses", package = "BenchPlot"),
                              system.file("COPYRIGHT", package = "BenchPlot"))))
})

test_that("all high-resolution logos retain transparent padding and visible artwork", {
  skip_if_not_installed("png")
  for (path in bench_icons()$png) {
    pixels <- png::readPNG(path)
    expect_equal(dim(pixels), c(1024L, 1024L, 4L))
    expect_true(all(pixels[1, , 4] == 0) && all(pixels[1024, , 4] == 0) &&
                  all(pixels[, 1, 4] == 0) && all(pixels[, 1024, 4] == 0))
    expect_gt(sum(pixels[, , 4] > .5), 1000)
  }
})

test_that("built-in logos render in annotations and metric cells without changing inputs", {
  skip_if_not_installed("png")
  d <- data.frame(Method = c("A", "B", "C", "D"),
                  Language = c("Python", "Bash", "R", NA), score = c(.7, .5, .8, .6))
  mapping <- bench_icon(c("Python", "Bash", "R"))
  p <- benchplot(d, "Method") + bench_annotation("Language", icons = mapping) +
    bench_group("Implementation", "Language", bench_geom_icon(mapping)) +
    bench_group("Score", "score")
  expect_identical(p$data, d)
  expect_equal(bench_data(p)$raw_text[1:4], d$Language)
  l <- build_layout(p)
  shapes <- draw_table(p, l, 1)
  expect_equal(sum(vapply(shapes, inherits, logical(1), "rastergrob")), 6L)
  if (requireNamespace("rsvg", quietly = TRUE)) {
    q <- benchplot(d, "Method") +
      bench_group("Implementation", "Language", bench_geom_icon(bench_icon(c("Python", "Bash", "R"), "svg")))
    expect_no_error(draw_table(q, build_layout(q), 1))
  }
  for (ext in c("png", "pdf", "svg")) {
    path <- tempfile(fileext = paste0(".", ext))
    expect_no_error(bench_save(p, path, dpi = 72))
    expect_gt(file.size(path), 0)
    unlink(path)
  }
})
