test_that("export supports vector and raster devices and preserves the current device", {
  p <- benchplot(data.frame(id = 1:2, value = 1:2), "id") + bench_group("Metric", "value")
  current <- grDevices::dev.cur()
  for (ext in c("pdf", "png", "svg")) {
    path <- tempfile(fileext = paste0(".", ext))
    expect_identical(bench_save(p, path, width = 4, dpi = 100), path)
    expect_gt(file.size(path), 100)
    if (ext == "pdf") expect_identical(rawToChar(readBin(path, "raw", 4)), "%PDF")
    if (ext == "svg") expect_match(paste(readLines(path, warn = FALSE), collapse = ""), "<svg")
    if (ext == "png") expect_identical(readBin(path, "raw", 4), as.raw(c(137, 80, 78, 71)))
    expect_identical(grDevices::dev.cur(), current)
  }
  expect_error(bench_save(p, "plot.jpg"), "PDF, SVG or PNG")
})

test_that("failed drawing preserves the destination and releases the device", {
  p <- benchplot(data.frame(id = 1, value = 1), "id") +
    bench_group("Bad", "value", bench_geom_custom(function(x) stop("draw failed")))
  file <- tempfile(fileext = ".pdf")
  writeLines("previous", file)
  current <- grDevices::dev.cur()
  expect_error(bench_save(p, file), "draw failed")
  expect_identical(readLines(file), "previous")
  expect_identical(grDevices::dev.cur(), current)
})

test_that("unavailable Cairo falls back without closing an existing device", {
  p <- benchplot(data.frame(id = 1, value = 1), "id") + bench_group("G", "value")
  grDevices::pdf(NULL)
  first <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  second <- grDevices::dev.cur()
  on.exit({ grDevices::dev.off(second); grDevices::dev.off(first) })
  grDevices::dev.set(first)
  expect_false(try_device(warning("shared library unavailable")))
  expect_false(try_device(stop("failed to load")))
  local_mocked_bindings(try_device = function(open) FALSE)
  for (ext in c("pdf", "png")) {
    path <- tempfile(fileext = paste0(".", ext))
    expect_no_error(bench_save(p, path))
    expect_gt(file.size(path), 100)
    expect_identical(grDevices::dev.cur(), first)
  }
})
