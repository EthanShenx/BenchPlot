test_that("only participating columns train a raw channel", {
  d <- data.frame(id = 1:2, a = c(.2, .8), b = c(10, 20))
  p <- benchplot(d, "id") + bench_group("G", c("a", "b"), c("bubble", "bar"),
    fill = "rank", size = "score", length_by = "raw")
  s <- train_scales(p, bench_data(p))$G
  expect_equal(s$size$domain, c(0, .8))
  expect_equal(s$length$domain, c(0, 20))
  expect_equal(s$fill$palette, rev(RColorBrewer::brewer.pal(9, "Blues")))
  expect_equal(mapped_fraction(s$size, c(.2, .8)), c(.25, 1))
  expect_equal(mapped_colour(s$fill, 1), "#08306B")
  q <- p + bench_scale_size("G", c(0, 1), breaks = c(.2, .4))
  expect_equal(train_scales(q, bench_data(q))$G$size$breaks, c(.2, .4))
  expect_error(train_scales(p + bench_scale_size("G", c(0, .2)), bench_data(p)), "outside")
})

test_that("empty, zero, and constant domains are distinct", {
  p <- benchplot(data.frame(id = 1:2, x = NA_real_), "id") +
    bench_group("G", "x", size = "raw", fill = "raw")
  scales <- train_scales(p, bench_data(p))
  expect_length(guide_list(scales, bench_legend()), 0)
  expect_equal(scale_domain(c(0, 0), "raw", "size", 2, NULL), c(0, 0))
  expect_equal(mapped_fraction(list(domain = c(0, 0), aesthetic = "size"), 0), 0)
  expect_equal(mapped_fraction(list(domain = c(4, 4), aesthetic = "fill"), 4), .5)
  expect_error(scale_domain(-2, "raw", "size", 2, NULL), "zero baseline")
})

test_that("themes compose and matching guides merge", {
  p <- benchplot(data.frame(id = 1:2, x = 1:2), "id") +
    bench_group("A", "x") + bench_group("B", "x") +
    theme_bench(stripe = FALSE) + theme_bench(fontsize = 8)
  expect_false(p$theme$stripe)
  expect_equal(p$theme$fontsize, 8)
  s <- train_scales(p, bench_data(p))
  expect_length(guide_list(s, bench_legend()), 3)
  expect_length(guide_list(s, bench_legend(merge = FALSE)), 4)
})
