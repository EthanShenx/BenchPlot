library(BenchPlot)

# All documentation measurements are synthetic.
d <- data.frame(
  Method = c("Aster", "Birch", "Cedar", "Dune"),
  AUROC = c(.9127, .8594, .9127, NA), F1 = c(.871, .82, .891, .79),
  Precision = c(.91, .85, .93, .83), Recall = c(.84, .79, .88, .76),
  Time = c(5, 15, 40, 70), Memory = c(120, 180, 240, NA),
  Stage = c("One Stage", "Two Stage", "One Stage", "Two Stage"),
  GPU = c(TRUE, FALSE, TRUE, NA), Language = c("Python", "Bash", "R", NA)
)
quality_bounds <- list(AUROC = c(0, 1), F1 = c(0, 1),
                       Precision = c(0, 1), Recall = c(0, 1))
resource_bounds <- list(Time = c(0, 80), Memory = c(0, 400))
accuracy <- bench_group("Accuracy", c("AUROC", "F1", "Precision", "Recall"),
                        palette = "Blues", bounds = quality_bounds)
resources <- bench_group("Resources", c("Time", "Memory"), "bar",
                         direction = "minimize", bounds = resource_bounds,
                         labels = c("Time (s)", "Memory (MB)"), palette = "Oranges")
p <- benchplot(d, "Method") + accuracy + resources

# Compact fixtures for optional arrangements; the standard p remains unchanged.
matrix_base <- benchplot(d, "Method") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision"), "square", palette = "Blues",
    bounds = quality_bounds[c("AUROC", "F1", "Precision")]) +
  bench_group("Resources", "Time", "bar", direction = "minimize",
    bounds = resource_bounds["Time"], palette = "Oranges")
matrix_plot <- matrix_base + bench_layout("matrix") +
  theme_bench(stripe = FALSE, cell_width = 5, separators = FALSE)
section_data <- rbind(transform(d, Dataset = "Simulation"), transform(d, Dataset = "Experiment"))
section_data$F1[5:8] <- c(.8, .72, .83, .85)
section_plot <- benchplot(section_data, "Method", section = "Dataset") +
  bench_group("Accuracy", c("AUROC", "F1", "Precision"), "symbol", palette = "Blues",
    bounds = quality_bounds[c("AUROC", "F1", "Precision")]) +
  theme_bench(label_angle = 40, cell_width = 5)
