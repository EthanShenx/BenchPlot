library(BenchPlot)

# Synthetic held-out results. The scores illustrate encodings and have no
# empirical interpretation. Each method has a complete primary outcome.
results <- data.frame(
  Method = c("Linear SVM", "Histogram tree", "Ridge logistic", "Random forest",
             "Boosted trees", "Nearest centroid", "Kernel SVM", "Shallow MLP"),
  Family = c("Margin", "Tree", "Linear", "Ensemble", "Ensemble", "Distance", "Margin", "Network"),
  AUROC = c(.89, .81, .87, .92, .94, .76, .91, .90),
  F1 = c(.78, .69, .77, .83, .86, .61, .82, .79),
  Recall = c(.75, .62, .72, .84, .82, NA, .81, .86),
  Fit_s = c(14, 5, 3, 68, 44, 1, 105, 91),
  Peak_MB = c(220, 180, 110, 580, 410, 75, 730, 620)
)
results$Utility <- bench_aggregate(
  results, c("AUROC", "F1", "Fit_s"),
  weights = c(2, 2, 1), direction = c("maximize", "maximize", "minimize"),
  bounds = list(AUROC = c(.5, 1), F1 = c(0, 1), Fit_s = c(0, 120))
)

classifiers <- benchplot(results, "Method", order_by = "Utility", decreasing = TRUE) +
  bench_annotation("Family") +
  bench_group("Overall", "Utility", bench_geom_bar(TRUE), palette = "Purples",
              bounds = list(Utility = c(0, 1))) +
  bench_group("Discrimination", c("AUROC", "F1", "Recall"), bench_geom_bubble(TRUE),
              fill = "rank", size = "raw", palette = "Blues", parent = "Held-out evaluation") +
  bench_group("Resource use", c("Fit_s", "Peak_MB"), bench_geom_bar(TRUE),
              direction = "minimize", palette = "Teals", parent = "Held-out evaluation",
              labels = c("Fit (s)", "Peak (MB)")) +
  bench_scale_size("Discrimination", limits = c(0, 1), title = "Circle area / raw score") +
  bench_scale_fill("Discrimination", title = "Discrimination / rank (1 = best)") +
  bench_legend(ncol = 3)
