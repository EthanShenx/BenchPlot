library(BenchPlot)

# All measurements are synthetic. No paper results are reproduced.
methods <- c("Aster linear", "Birch ensemble", "Cedar iterative", "Dune", "Elm graph", "Fir kernel", "Grove fast", "Hazel robust")
criteria <- list(
  Availability = c("Open source", "Version control", "Packaging", "Dependencies"),
  Interface = c("Naming", "Style", "Functions", "Plotting"),
  Support = c("Support", "Development", "Tutorials", "Documentation"),
  Reproducibility = c("Parameters", "Format", "Evaluation", "Robustness", "Reproducibility")
)
metrics <- unlist(criteria, use.names = FALSE)
usability_data <- data.frame(Method = methods)
for (j in seq_along(metrics)) {
  # Deterministic fractional scores with visible differences in area and fill.
  usability_data[[metrics[j]]] <- c(.6, 1, .8, .4, .7, .9, .2, 1)[(seq_along(methods) + j - 2L) %% 8L + 1L]
}
usability_data$Overall <- rowSums(usability_data[metrics])
usability_matrix <- benchplot(usability_data, "Method")
strip <- stats::setNames(RColorBrewer::brewer.pal(4, "Set2"), names(criteria))
for (name in names(criteria)) {
  cols <- criteria[[name]]
  usability_matrix <- usability_matrix +
    bench_group(name, cols, "square", fill = "raw", size = "raw", palette = "Greys",
      bounds = stats::setNames(rep(list(c(0, 1)), length(cols)), cols)) +
    bench_scale_fill(name, limits = c(0, 1), title = "Score", reverse = TRUE,
      palette_range = c(3, 7), mapping = "continuous") +
    bench_scale_size(name, limits = c(0, 1), show = FALSE)
}
usability_matrix <- usability_matrix +
  bench_group("Overall score", "Overall", "heatmap", fill = "raw", palette = "Purples") +
  bench_scale_fill("Overall score", title = "Overall score", reverse = TRUE,
    palette_range = c(2, 7), mapping = "continuous") +
  bench_layout("matrix", title = "Usability", strip_colours = strip) +
  theme_bench(stripe = FALSE, separators = FALSE, cell_width = 4.5, row_height = 4.3,
    method_header_fill = RColorBrewer::brewer.pal(9, "Oranges")[2])

# Repeated method names are identified by their dataset and are scored within it.
dataset_data <- data.frame(Dataset = rep(c("Simulation datasets", "Experimental datasets"), each = 8),
  Method = rep(methods, 2))
quality <- c("PCC", "Cosine", "SSIM", "MI", "Quality overall")
agreement <- c("Accuracy", "ROI overlap", "Agreement overall")
resources <- c("Time", "Peak memory", "Resource overall")
for (j in seq_along(c(quality, agreement))) {
  dataset_data[[c(quality, agreement)[j]]] <- ((seq_len(16) * 3L + j * 5L) %% 17L) / 16
}
# Resource units are lower-is-better measurements, converted explicitly by bounds.
dataset_data$Time <- ((seq_len(16) * 7L) %% 17L) * 5
dataset_data[["Peak memory"]] <- ((seq_len(16) * 5L) %% 17L) * 20
dataset_data[["Resource overall"]] <- 1 - (dataset_data$Time / 80 + dataset_data[["Peak memory"]] / 320) / 2
dataset_data$Overall <- rowMeans(cbind(dataset_data[quality], dataset_data[agreement],
  dataset_data["Resource overall"]))
sectioned_symbols <- benchplot(dataset_data, "Method", section = "Dataset") +
  bench_group("Quality", quality, "symbol", palette = "Blues",
    bounds = stats::setNames(rep(list(c(0, 1)), length(quality)), quality)) +
  bench_group("Agreement", agreement, "symbol", palette = "Greens",
    bounds = stats::setNames(rep(list(c(0, 1)), length(agreement)), agreement)) +
  bench_group("Scalability", resources, "symbol", palette = "YlOrBr",
    direction = c("minimize", "minimize", "maximize"),
    bounds = list(Time = c(0, 80), "Peak memory" = c(0, 320), "Resource overall" = c(0, 1))) +
  bench_scale_fill("Scalability", palette_range = c(1, 6)) +
  bench_group("Overall", "Overall", "symbol", palette = "OrRd", bounds = list(Overall = c(0, 1))) +
  bench_layout("sectioned", section_fill = RColorBrewer::brewer.pal(9, "Greens")[2]) +
  theme_bench(label_angle = 40, cell_width = 4.9, row_height = 4.8, separators = FALSE)
