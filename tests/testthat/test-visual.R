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

test_that("criterion matrix keeps top labels, strips and summary tiles", {
  skip_if_not_installed("vdiffr")
  d <- data.frame(id = c("A", "B", "C"), x = c(0, .5, 1), y = c(.5, 1, NA), overall = c(1, 3, 2))
  p <- benchplot(d, "id") + bench_group("Criteria", c("x", "y"), "square", palette = "Greys") +
    bench_group("Overall", "overall", "heatmap", fill = "raw", palette = "Purples") +
    bench_layout("matrix", title = "Usability") + theme_bench(stripe = FALSE, cell_width = 5)
  vdiffr::expect_doppelganger("criterion matrix", bench_grob(p))
})

test_that("sectioned symbols keep dataset bands and combined guides", {
  skip_if_not_installed("vdiffr")
  d <- data.frame(id = rep(c("A", "B", "C"), 2), dataset = rep(c("X", "Y"), each = 3),
    x = c(0, .5, 1, .3, .9, NA), y = c(.2, 1, .8, .6, 0, 1))
  p <- benchplot(d, "id", section = "dataset") +
    bench_group("Quality", c("x", "y"), "symbol", bounds = list(x = c(0, 1), y = c(0, 1))) +
    theme_bench(label_angle = 40, cell_width = 5)
  vdiffr::expect_doppelganger("sectioned symbols", bench_grob(p))
})
