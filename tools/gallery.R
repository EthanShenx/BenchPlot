# Run from the repository root with BenchPlot installed.
library(BenchPlot)
source(system.file("examples", "classifiers.R", package = "BenchPlot", mustWork = TRUE))
source(system.file("examples", "solvers.R", package = "BenchPlot", mustWork = TRUE))
dir.create("man/figures", recursive = TRUE, showWarnings = FALSE)
for (ext in c("png", "svg", "pdf")) {
  bench_save(classifiers, file.path("man/figures", paste0("classifiers.", ext)), dpi = 200)
  bench_save(solvers, file.path("man/figures", paste0("solvers.", ext)), dpi = 200)
}
