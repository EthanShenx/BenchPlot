test_that("normalization is explicit, bounded and direction-aware", {
  x <- c(-1, 0, 3, NA)
  expect_equal(bench_normalize(x), c(0, .25, 1, NA))
  expect_equal(bench_normalize(x, "minimize"), c(1, .75, 0, NA))
  expect_equal(bench_normalize(c(4, 4, NA)), c(.5, .5, NA))
  expect_equal(bench_normalize(4, bounds = c(0, 10)), .4)
  expect_identical(bench_normalize(NA_real_), NA_real_)
  expect_equal(bench_normalize(c(-1e308, 0, 1e308)), c(0, .5, 1))
  expect_equal(bench_normalize(c(-2147483647L, 0L, 2147483647L)), c(0, .5, 1))
  expect_error(bench_normalize(4, bounds = c(0, 1)), "outside")
  expect_error(bench_normalize(Inf), "finite")
})

test_that("ties and missing observations retain their semantics", {
  expect_equal(bench_rank(c(1, 2, 2, NA)), c(3, 1, 1, NA))
  expect_equal(bench_rank(c(1, 2, 2, NA), "minimize", "average"), c(1, 2.5, 2.5, NA))
})

test_that("weighted scores preserve rows, align names and expose missing policy", {
  d <- data.frame(a = c(0, 2, NA, NA), b = c(1, 3, 2, NA))
  w <- c(b = 1, a = 3)
  dirs <- c(b = "minimize", a = "maximize")
  expect_equal(bench_aggregate(d, names(d), w, dirs), c(.25, .75, NA, NA))
  expect_equal(bench_aggregate(d, names(d), w, dirs, "available"), c(.25, .75, .5, NA))
  expect_equal(bench_aggregate(d, names(d), c(0, 1)), c(0, 1, .5, NA))
  expect_equal(bench_aggregate(d, names(d), c(1e300, 1e-300), missing = "available")[3], .5)
  expect_error(bench_aggregate(d, names(d), c(a = 1, c = 2)), "names")
  expect_error(bench_aggregate(d, names(d), 0), "weights")
})
