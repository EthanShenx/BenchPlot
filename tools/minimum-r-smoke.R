# Runtime contract on the declared minimum R, with only hard dependencies.
library(BenchPlot)
d <- data.frame(Method = c("A", "B", "C"), Score = c(.2, .7, NA),
                Time = c(8, 2, 5), Language = c("Python", "R", "Bash"))
p <- benchplot(d, "Method") +
  bench_annotation("Language", icons = bench_icon(d$Language)) +
  bench_group("Quality", "Score", bounds = list(Score = c(0, 1))) +
  bench_group("Resources", "Time", "bar", direction = "minimize")
stopifnot(identical(p$data, d), identical(bench_rank(c(8, 2, 5), "minimize"), c(3L, 1L, 2L)))
plots <- list(p,
  p + bench_layout("matrix"),
  benchplot(transform(d, Dataset = "Example"), "Method", section = "Dataset") +
    bench_group("Quality", "Score", "symbol", bounds = list(Score = c(0, 1))) +
    bench_legend(titles = c(Quality = "Quality utility")))
source(system.file("examples", "distribution-panels.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "dot-grid.R", package = "BenchPlot", mustWork = TRUE))
plots <- c(plots, panel_examples, list(benchmark_dotgrid))
for (plot in plots) {
  stopifnot(inherits(bench_grob(plot), "grob"))
  for (extension in c("pdf", "svg", "png")) {
    path <- tempfile(fileext = paste0(".", extension))
    bench_save(plot, path, dpi = 72)
    stopifnot(file.exists(path), file.size(path) > 0)
    unlink(path)
  }
}
stopifnot(isTRUE(all.equal(bench_normalize(c(8, 2, NA), "minimize"), c(0, 1, NA))))
cat("Core smoke checks: six plotting options, offline icons, scoring and all exports passed.\n")
