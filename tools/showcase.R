# Run from the repository root with BenchPlot installed.
library(BenchPlot)
source(system.file("examples", "showcase.R", package = "BenchPlot", mustWork = TRUE))

output <- file.path("man", "figures")
dir.create(output, recursive = TRUE, showWarnings = FALSE)
for (name in names(showcase_plots)) {
  plot <- showcase_plots[[name]]
  for (extension in c("png", "svg", "pdf")) {
    filename <- file.path(output, paste0("showcase-", name, ".", extension))
    bench_save(plot, filename, dpi = 240)
  }
}
