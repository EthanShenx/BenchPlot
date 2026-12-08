library(BenchPlot)

# Synthetic results on a single workload. Times have no observations between
# 20 and 925 seconds. Every method shares the same broken time axis.
runs <- data.frame(
  Method = c("Centroid", "Ridge", "Linear SVM", "Single tree", "Boosted trees", "Kernel SVM"),
  Training = c("One Stage", "One Stage", "One Stage", "Two Stage", "Two Stage", "One Stage"),
  GPU = c(FALSE, FALSE, TRUE, FALSE, TRUE, NA),
  Validation = c(.70, .82, .89, .79, .95, .91),
  Held_out = c(.68, .77, .85, .73, .91, .87),
  Seconds = c(2, 8, 14, 20, 932, 940)
)

cell_controls <- benchplot(runs, "Method") +
  bench_annotation("Training", colours = c("One Stage" = "#238B45")) +
  bench_annotation("GPU", binary = TRUE) +
  bench_group("Accuracy", c("Validation", "Held_out"),
              geom = list(bench_geom_bubble(), bench_geom_bubble(labels = FALSE)),
              labels = c("Validation", "Held-out"),
              bounds = list(Validation = c(0, 1), Held_out = c(0, 1))) +
  bench_group("Runtime", "Seconds", bench_geom_bar(labels = TRUE),
              direction = "minimize", length_by = "raw", palette = "Oranges", labels = "Time (s)") +
  bench_scale_length("Runtime", omit = c(20, 925), show = FALSE) +
  theme_bench(label_angle = 32.5)
