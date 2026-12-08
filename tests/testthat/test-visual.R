test_that("mixed geometry table keeps its vector layout", {
  skip_if_not_installed("vdiffr")
  d <- data.frame(id = c("A", "B", "C"), backend = c("CPU", "GPU", NA),
                  score = c(.2, .8, NA), time = c(5, 2, 3))
  p <- benchplot(d, "id") + bench_annotation("backend") +
    bench_group("Quality", "score", bench_geom_bubble(TRUE), fill = "rank",
                parent = "Evaluation", bounds = list(score = c(0, 1))) +
    bench_group("Resources", "time", "bar", direction = "minimize",
                palette = "Greys", parent = "Evaluation") +
    bench_legend(ncol = 2)
  vdiffr::expect_doppelganger("mixed benchmark table", bench_grob(p))
})
