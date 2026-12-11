# Run from the repository root with BenchPlot installed.
library(BenchPlot)
source(system.file("examples", "paired-tasks.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "classifiers.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "solvers.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "cell-controls.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "styles.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "distribution-panels.R", package = "BenchPlot", mustWork = TRUE))
dir.create("man/figures", recursive = TRUE, showWarnings = FALSE)
for (ext in c("png", "svg", "pdf")) {
  bench_save(benchmark_boxplots, file.path("man/figures", paste0("benchmark-boxplots.", ext)), dpi = 300)
  bench_save(benchmark_ridgelines, file.path("man/figures", paste0("benchmark-ridgelines.", ext)), dpi = 300)
  bench_save(usability_matrix, file.path("man/figures", paste0("usability-matrix.", ext)), dpi = 300)
  bench_save(sectioned_symbols, file.path("man/figures", paste0("sectioned-symbols.", ext)), dpi = 300)
  bench_save(cell_controls, file.path("man/figures", paste0("cell-controls.", ext)), dpi = 300)
  bench_save(paired_tasks, file.path("man/figures", paste0("paired-tasks.", ext)), dpi = 300)
  bench_save(classifiers, file.path("man/figures", paste0("classifiers.", ext)), dpi = 200)
  bench_save(solvers, file.path("man/figures", paste0("solvers.", ext)), dpi = 200)
}
